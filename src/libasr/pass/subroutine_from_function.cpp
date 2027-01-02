#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/create_subroutine_from_function.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/intent_out_deallocate.h>
#include <libasr/pass/access_paths.h>
#include <unordered_map>

namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;


/**
 * @class CreateFunctionFromSubroutine
 * @brief This pass transforms functions that return aggregate types (like arrays, structs, strings, etc.) into subroutines.
 * @see @ref doc/src/passes/subroutine_from_function.md
 */
class CreateFunctionFromSubroutine: public ASR::BaseWalkVisitor<CreateFunctionFromSubroutine> {

private :

        Allocator& al;
        // Mapping Modified Functions With What Used To Be Its Return Type -- It's Useful Later When Allocating a Temporary is Needed For FuncCall Return.
        std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__TO__ReturnType_MAP_;

public:

        /* Constructor */
        CreateFunctionFromSubroutine(
            Allocator &al_,
            std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__ReturnType_MAP)
            : al(al_), Function__TO__ReturnType_MAP_(Function__ReturnType_MAP){}

        void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
            ASR::symbol_t *target = ASRUtils::symbol_get_past_external(
                x.m_external);
            if (ASR::is_a<ASR::Function_t>(*target)) {
                this->visit_Function(*down_cast<ASR::Function_t>(target));
            } else if (ASR::is_a<ASR::Module_t>(*target)) {
                this->visit_Module(*down_cast<ASR::Module_t>(target));
            }
        }


        void visit_Function(const ASR::Function_t& x) {
            ASR::Function_t& fn = const_cast<ASR::Function_t&>(x);
            if (ASRUtils::is_bare_implicit_interface(x)) {
                // A procedure declared `external` with no interface. It has no
                // signature to lower and is never code-generated; every call
                // site references its own inferred interface instead.
                return;
            }
            ASR::ttype_t* const return_type = ASRUtils::get_FunctionType(fn)->m_return_var_type;
            
            /* Transform This Function Into Subroutine IF NEEDED */
            bool transform_success = PassUtils::handle_fn_return_var(al, &fn,
                PassUtils::is_result_returned_through_argument);
            if(transform_success) {
                Function__TO__ReturnType_MAP_[&fn] = return_type;
                handle_finalizable_result(fn);
            }

            visit_procedures_in_scope_and_constructs(x.m_symtab);
        }

        /* Visit the procedures and procedure variables declared in a
           procedure or program, including in its BLOCK constructs */
        void visit_procedures_in_scope_and_constructs(SymbolTable *scope) {
            ASRUtils::for_each_symbol_in_scope_and_constructs(scope, [&](ASR::symbol_t *sym) {
                if (ASR::is_a<ASR::Function_t>(*sym)) {
                    this->visit_Function(*down_cast<ASR::Function_t>(sym));
                } else if (ASR::is_a<ASR::Template_t>(*sym)) {
                    this->visit_Template(*down_cast<ASR::Template_t>(sym));
                }
            });
            ASRUtils::for_each_symbol_in_scope_and_constructs(scope, [&](ASR::symbol_t *sym) {
                if (ASR::is_a<ASR::Variable_t>(*sym) &&
                    ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(ASRUtils::symbol_type(sym)))) {
                    this->visit_Variable(*down_cast<ASR::Variable_t>(sym));
                }
            });
        }

        // The result became the last dummy argument, with intent(out). A
        // result that is finalized after the statement that references the
        // function (F2018 7.5.6.3 p5) must not be finalized on entry as well,
        // which intent(out) does, so it is given intent(inout) and the rest of
        // what intent(out) does on entry instead. Every call finalizes what it
        // passes for the result before the call when that is not a new
        // result variable (see finalize_result_argument).
        //
        // An array result of a finalizable type is not finalized on entry
        // either. The calls do not finalize what they pass for it yet.
        void handle_finalizable_result(ASR::Function_t &x) {
            LCOMPILERS_ASSERT(x.n_args > 0);
            ASR::expr_t* result = x.m_args[x.n_args - 1];
            ASR::Variable_t* result_var = ASRUtils::EXPR2VAR(result);
            if (result_var->m_intent != ASR::intentType::Out) {
                return;
            }
            ASR::ttype_t* const result_type = result_var->m_type;
            const bool finalizable_array = ASRUtils::is_array(result_type)
                && !ASRUtils::is_allocatable_or_pointer(result_type)
                && ASRUtils::is_finalizable_function_result(
                    ASRUtils::type_get_past_array(result_type),
                    result_var->m_type_declaration);
            if (!finalizable_array && !ASRUtils::is_finalizable_function_result(
                    result_type, result_var->m_type_declaration)) {
                // intent_out_deallocate has already run, so the new
                // intent(out) dummy gets what it does on entry here.
                // Skip procedures defined elsewhere (interfaces and
                // separately-compiled module procedures whose defining unit
                // initializes their body), so stripped bodies stay empty.
                if (!ASRUtils::is_defined_elsewhere(x)) {
                    apply_intent_out_on_entry(al, x, x.n_args - 1);
                }
                return;
            }
            result_var->m_intent = ASR::intentType::InOut;
            if (!ASRUtils::is_defined_elsewhere(x)) {
                initialize_function_result_on_entry(al, x, result);
            }
        }

        void visit_Program(const ASR::Program_t &x){ // Avoid visiting Body + Just Visit Functions
            visit_procedures_in_scope_and_constructs(x.m_symtab);
        }

        void visit_Module(const ASR::Module_t &x) {
            for (auto &a : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Function_t>(*a.second)) {
                    this->visit_Function(*down_cast<ASR::Function_t>(a.second));
                } else if (ASR::is_a<ASR::Template_t>(*a.second)) {
                    this->visit_Template(*down_cast<ASR::Template_t>(a.second));
                }
            }
            for (auto &a : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*a.second) && 
                    ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(ASRUtils::symbol_type(a.second)))) {
                    this->visit_Variable(*down_cast<ASR::Variable_t>(a.second));
                }
            }
        }

        // The procedures of a template are transformed like any others:
        // ReplaceFunctionCallWithSubroutineCallVisitor rewrites the calls in
        // their bodies too, so the callees must take the new signature.
        void visit_Template(const ASR::Template_t &x) {
            for (auto &a : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Function_t>(*a.second)) {
                    this->visit_Function(*down_cast<ASR::Function_t>(a.second));
                } else if (ASR::is_a<ASR::Template_t>(*a.second)) {
                    this->visit_Template(*down_cast<ASR::Template_t>(a.second));
                }
            }
            for (auto &a : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*a.second) &&
                    ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(ASRUtils::symbol_type(a.second)))) {
                    this->visit_Variable(*down_cast<ASR::Variable_t>(a.second));
                }
            }
        }

        void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
            // In interactive mode each cell is a TranslationUnit chained to
            // the previous one, so earlier cells' symbols live in ancestor
            // scopes. Their functions were turned into subroutines when their
            // own cell was compiled, and the JIT holds them in that form, so
            // transform them here too: this cell's calls to them are rewritten
            // below to match, and code generation declares the signature that
            // was emitted then.
            for (SymbolTable *s = x.m_symtab->parent; s != nullptr; s = s->parent) {
                if (!ASRUtils::is_tu_scope(s)) continue;
                for (auto &a : s->get_scope()) {
                    if (ASR::is_a<ASR::Module_t>(*a.second) ||
                        ASR::is_a<ASR::Function_t>(*a.second)) {
                        this->visit_symbol(*a.second);
                    }
                }
            }
            ASR::BaseWalkVisitor<CreateFunctionFromSubroutine>
                ::visit_TranslationUnit(x);
        }

        void visit_Variable(const ASR::Variable_t &x){
            ASR::Variable_t* x_ptr = &const_cast<ASR::Variable_t&>(x);
            if(ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(x.m_type))){
                if (x_ptr->m_type_declaration) {
                    ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(x_ptr->m_type_declaration);
                    if (decl_sym && ASR::is_a<ASR::Function_t>(*decl_sym)) {
                        ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(decl_sym);
                        ASR::ttype_t* new_type = ASRUtils::import_procedure_type(al,
                            func->m_function_signature, x.m_parent_symtab);
                        if (ASR::is_a<ASR::Pointer_t>(*x.m_type)) {
                            new_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, new_type));
                        }
                        x_ptr->m_type = new_type;
                    }
                }
            }
        }


};

/**
 * Every use of an interface that CreateFunctionFromSubroutine turned into a
 * subroutine takes the interface's new signature, in every symbol table
 * (procedures, BLOCK, ASSOCIATE and SELECT bodies, ...): a cast of a procedure
 * to the interface, and a procedure variable declared by it, so that the cast,
 * the procedure variable it is associated with and the calls through it
 * agree.
 */
class UpdateFunctionPointerCastTypes: public ASR::ASRPassBaseWalkVisitor<UpdateFunctionPointerCastTypes> {
    private:
        Allocator &al;
        std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__TO__ReturnType_MAP_;

        // The interface `sym` names, if it was turned into a subroutine.
        ASR::Function_t* transformed_interface(ASR::symbol_t* sym) {
            if (sym == nullptr) {
                return nullptr;
            }
            sym = ASRUtils::symbol_get_past_external(sym);
            if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) {
                return nullptr;
            }
            ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
            if (Function__TO__ReturnType_MAP_.find(fn) == Function__TO__ReturnType_MAP_.end()) {
                return nullptr;
            }
            return fn;
        }

    public:
        UpdateFunctionPointerCastTypes(Allocator &al_,
            std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__ReturnType_MAP)
            : al(al_), Function__TO__ReturnType_MAP_(Function__ReturnType_MAP) {}

        void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t &x) {
            ASR::ASRPassBaseWalkVisitor<UpdateFunctionPointerCastTypes>::visit_FunctionPointerCast(x);
            ASR::Function_t* to_fn = transformed_interface(x.m_to);
            if (to_fn == nullptr) {
                return;
            }
            const_cast<ASR::FunctionPointerCast_t&>(x).m_type = to_fn->m_function_signature;
        }

        void visit_PointerNullConstant(const ASR::PointerNullConstant_t &x) {
            ASR::ASRPassBaseWalkVisitor<UpdateFunctionPointerCastTypes>::visit_PointerNullConstant(x);
            if (x.m_var_expr == nullptr) {
                return;
            }
            ASR::ttype_t* type = ASRUtils::expr_type(x.m_var_expr);
            if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(type))) {
                // A modfile stores the null constant's signature separately
                // from its procedure variable, whose interface was lowered.
                // Its specification expressions must be visible here, not
                // just in the procedure variable's declaration scope.
                const_cast<ASR::PointerNullConstant_t&>(x).m_type =
                    ASRUtils::import_procedure_type(al, type, current_scope);
            }
        }

        // The type of the procedure variable `x` declared by a transformed
        // interface, or null. For a member of Reference type (of a host
        // frame, see nested_vars), the referenced type: that of the
        // procedure variable the member refers to.
        ASR::ttype_t* transformed_procedure_variable_type(const ASR::Variable_t &x) {
            ASR::ttype_t* type = x.m_type;
            if (ASRUtils::is_reference(type)) {
                type = ASR::down_cast<ASR::Reference_t>(type)->m_type;
            }
            if (!ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(type))) {
                return nullptr;
            }
            ASR::Function_t* decl = transformed_interface(x.m_type_declaration);
            if (decl == nullptr) {
                return nullptr;
            }
            ASR::ttype_t* new_type = decl->m_function_signature;
            if (ASR::is_a<ASR::Pointer_t>(*type)) {
                new_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, new_type));
            }
            return new_type;
        }

        void visit_Variable(const ASR::Variable_t &x) {
            ASR::ASRPassBaseWalkVisitor<UpdateFunctionPointerCastTypes>::visit_Variable(x);
            ASR::ttype_t* new_type = transformed_procedure_variable_type(x);
            if (new_type != nullptr) {
                new_type = ASRUtils::import_procedure_type(al, new_type,
                    x.m_parent_symtab);
                if (ASRUtils::is_reference(x.m_type)) {
                    new_type = ASRUtils::TYPE(ASR::make_Reference_t(al,
                        x.base.base.loc, new_type));
                }
                const_cast<ASR::Variable_t&>(x).m_type = new_type;
            }
        }

        // A reference to a procedure component (e.g. a procedure variable
        // copied into the data of an outlined region) has the component's
        // type.
        void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
            ASR::ASRPassBaseWalkVisitor<UpdateFunctionPointerCastTypes>::visit_StructInstanceMember(x);
            ASR::symbol_t* member = ASRUtils::symbol_get_past_external(x.m_m);
            if (member == nullptr || !ASR::is_a<ASR::Variable_t>(*member)) {
                return;
            }
            ASR::ttype_t* new_type = transformed_procedure_variable_type(
                *ASR::down_cast<ASR::Variable_t>(member));
            if (new_type != nullptr) {
                const_cast<ASR::StructInstanceMember_t&>(x).m_type =
                    ASRUtils::import_procedure_type(al, new_type, current_scope);
            }
        }
};

/**
 * @class AllocateVarBasedOnFuncCall
 * @brief This class is responsible for inserting an ALLOCATE statement for a variable based on the return type of a function call.
 *
 * @details
 * >>> Why This Class :
 *      Avoiding double function calls -- One inside allocation stmt, another in the original functionCall itself
 *
 * @see @ref doc/passes/subroutine_from_function.md
 */
class AllocateVarBasedOnFuncCall : public ASR::BaseExprReplacer<AllocateVarBasedOnFuncCall> {
        
private :

    Allocator            &al_;
    ASR::FunctionCall_t  *f_call_; // FunctionCall that we're allocating a var based on.
    SymbolTable          *current_scope_;
    Vec<ASR::stmt_t*>    &pass_result_;

    AllocateVarBasedOnFuncCall(
        Allocator           &al,
        ASR::FunctionCall_t *f_call,
        SymbolTable         *current_scope,
        Vec<ASR::stmt_t*>   &pass_result)
        :al_(al), f_call_(f_call), current_scope_(current_scope), pass_result_(pass_result) {}


    /// Inserts Allocate Statement for `var_to_allocate` based on the information from `funcCall_ret_type`
    void insert_allocate_stmt(ASR::Var_t* var_to_allocate, ASR::ttype_t* funcCall_ret_type){
        /* Assertions */
        LCOMPILERS_ASSERT_MSG(   ASRUtils::is_array(funcCall_ret_type) 
                                || ASRUtils::is_string_only(funcCall_ret_type),
                                "Cannot allocate type -- Only String and Array types are supported.")

        ASR::dimension_t* array_m_dims { };
        size_t            array_n_dims {0};
        ASR::expr_t* allocate_len_expr { };

        /* Set `m_dims` + `n_dims`` (if found) */
        if(ASRUtils::is_array(funcCall_ret_type)){
            ASR::Array_t* array_type = down_cast<ASR::Array_t>(ASRUtils::extract_type(funcCall_ret_type));
            array_n_dims = array_type->n_dims;
            array_m_dims = array_type->m_dims;
        }

        /* Set `len_expr` (if found)*/
        if(ASRUtils::is_character(*funcCall_ret_type)){
            allocate_len_expr = ASRUtils::get_string_type(funcCall_ret_type)->m_len;
            if (allocate_len_expr) {
                allocate_len_expr = ASRUtils::Max::create_extent(al_, allocate_len_expr);
            }
        }

        /* Create Statement + Push it*/
        ASR::stmt_t* allocate_stmt =  ASRUtils::ASRBuilder(al_, f_call_->base.base.loc).
                                        Allocate(&var_to_allocate->base, array_m_dims, array_n_dims, allocate_len_expr);
        pass_result_.push_back(al_, allocate_stmt);
    }

    /**
     * === Look Up Symbol In Current Scope -- If Not Found, Create An External Symbol ===
     *  We're Traversing Function Return Node. Symbols Like (Var, FunctionCall, ..) Might Need ExternalSymbol
     *  
     *  EXAMPLE ::: return_var_type ==> ` (String 1 (foo()) ExpressionLength DescriptorString) `
     *    
     *  An ExternalSymbol should be already in the current scope, but we might not be able 
     *  to get it by name due to name mangling -- So import the symbol's definition,
     *  reusing an existing import of it. A symbol use associated in an internal
     *  procedure is not in a module itself, but its definition is.
     */
    ASR::symbol_t* get_resolved_symbol(ASR::symbol_t* sym){
        auto const sym_deep = ASRUtils::symbol_get_past_external(sym);
        ASR::symbol_t *owner = ASRUtils::get_asr_owner(sym_deep);
        bool is_importable = owner != nullptr && (ASR::is_a<ASR::Module_t>(*owner)
            || ASR::is_a<ASR::Struct_t>(*owner));
        if(ASR::symbol_t* func = current_scope_->resolve_symbol(ASRUtils::symbol_name(sym))){
            auto const func_deep = ASRUtils::symbol_get_past_external(func);
            if(sym_deep == func_deep) return func; // Found In Current Scope -- Do Nothing
            if (!is_importable) {
                return func;
            }
        }
        if (!is_importable) {
            return sym;
        }

        /* Not Found In Current Scope -- Import Its Definition */
        return ASRUtils::import_symbol(al_, sym, current_scope_);
    }

public : 

    void replace_FunctionParam(ASR::FunctionParam_t* x){

        ASR::expr_t* fnCall_argument {};
        fnCall_argument = ASRUtils::get_past_array_physical_cast(f_call_->m_args[x->m_param_number].m_value); // Cleaned Up

        if(ASR::is_a<ASR::FunctionCall_t>(*fnCall_argument)){ // We have to resolve the issue of double evaluation
            /* Create Temporary Variable To Hold Call Return -- We'll Re-use The Temp Instead of Re-evaluating*/
            ASR::expr_t* temp_var {};
            {
                static int cnt = 0;
                ASR::ttype_t* temp_t  = ASRUtils::expr_type(fnCall_argument);
                // NOTE : We depend on the fact that the FuncCall is simple enough that its return doesn't need any special handling.
                temp_var = PassUtils::create_var(cnt++, "funcCall_temp_var", x->base.base.loc, temp_t, al_, current_scope_);
            }

            /* Create Assignment ---> `funcCall_temp_var = f()` --- Push Assignment Statement */
            ASR::stmt_t* assignment_stmt = ASRUtils::STMT(ASR::make_Assignment_t(al_, f_call_->base.base.loc,temp_var, fnCall_argument, nullptr, false, false, false, false));
            pass_result_.push_back(al_, assignment_stmt);                            

            /* Replace Current FuncParam With `temp_var` */
            *current_expr = temp_var;

            /* Replace the argument in the functionCall with `temp_var` */
            f_call_->m_args[x->m_param_number].m_value = temp_var;
        } else {
            /* Do Nothing -- Replace Current FuncParam With Argument */
            *current_expr = fnCall_argument;
        }

    }

    // A cast of a dummy argument converts from the representation the dummy
    // has. The actual argument that replaces the dummy may have another one
    // (a fixed-size array for an assumed-shape dummy), so the cast converts
    // from that.
    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x){
        ASR::BaseExprReplacer<AllocateVarBasedOnFuncCall>::replace_ArrayPhysicalCast(x);
        if (current_expr && ASRUtils::is_array(ASRUtils::expr_type(x->m_arg))) {
            ASR::array_physical_typeType actual_old =
                ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
            if (actual_old != x->m_old ||
                    ASR::is_a<ASR::ArrayPhysicalCast_t>(*x->m_arg)) {
                *current_expr = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al_, x->base.base.loc, x->m_arg, actual_old, x->m_new,
                    x->m_type, x->m_value));
            }
        }
    }

    void replace_FunctionCall(ASR::FunctionCall_t *x){
        x->m_name = get_resolved_symbol(x->m_name);
        if(x->m_original_name) x->m_original_name = get_resolved_symbol(x->m_original_name);
        ASR::BaseExprReplacer<AllocateVarBasedOnFuncCall>::replace_FunctionCall(x);
        ASR::Function_t* callee = ASRUtils::get_function(x->m_name);
        if (callee != nullptr) {
            ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(callee);
            for (size_t i = 0; i < x->n_args && i < ftype->n_arg_types; i++) {
                ASR::expr_t* arg = x->m_args[i].m_value;
                if (!arg) continue;
                ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
                ASR::ttype_t* param_type = ftype->m_arg_types[i];
                if (ASRUtils::is_array(arg_type) && ASRUtils::is_array(param_type)) {
                    ASR::array_physical_typeType arg_ptype =
                        ASRUtils::extract_physical_type(arg_type);
                    ASR::array_physical_typeType param_ptype =
                        ASRUtils::extract_physical_type(param_type);
                    if (arg_ptype != param_ptype) {
                        ASR::ttype_t* target_type = nullptr;
                        if (param_ptype == ASR::array_physical_typeType::DescriptorArray) {
                            target_type = ASRUtils::duplicate_type(
                                al_, arg_type, nullptr, param_ptype, true);
                        } else {
                            ASRUtils::ReplaceFunctionParamWithArg r(
                                al_, x->m_args, x->n_args);
                            target_type = r.replace_type(param_type);
                        }
                        x->m_args[i].m_value = ASRUtils::EXPR(
                            ASRUtils::make_ArrayPhysicalCast_t_util(
                                al_, arg->base.loc, arg, arg_ptype, param_ptype,
                                target_type, nullptr));
                    }
                }
            }
        }
    }
    void replace_Var(ASR::Var_t *x){
        if (ASR::is_a<ASR::Variable_t>(*x->m_v)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(x->m_v);
            ASR::Function_t *callee = ASRUtils::get_function(f_call_->m_name);
            if (callee != nullptr && v->m_parent_symtab == callee->m_symtab) {
                if (v->m_storage == ASR::storage_typeType::HostAssociated &&
                        v->m_symbolic_value != nullptr) {
                    ASRUtils::ExprStmtDuplicator duplicator(al_);
                    *current_expr = duplicator.duplicate_expr(v->m_symbolic_value);
                    replace_expr(*current_expr);
                    return;
                }
                for (size_t i = 0; i < callee->n_args && i < f_call_->n_args; i++) {
                    if (ASR::is_a<ASR::Var_t>(*callee->m_args[i]) &&
                            ASR::down_cast<ASR::Var_t>(callee->m_args[i])->m_v == x->m_v &&
                            f_call_->m_args[i].m_value != nullptr) {
                        ASRUtils::ExprStmtDuplicator duplicator(al_);
                        *current_expr = duplicator.duplicate_expr(
                            ASRUtils::get_past_array_physical_cast(
                                f_call_->m_args[i].m_value));
                        return;
                    }
                }
            }
        }
        x->m_v = get_resolved_symbol(x->m_v);
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t *x){
        ASR::BaseExprReplacer<AllocateVarBasedOnFuncCall>::replace_StructInstanceMember(x);
        x->m_m = get_resolved_symbol(x->m_m);
    }

    /**
     *
     * =================== Entry Point ===================
     *
     */
    static void 
    Allocate( Allocator& al, ASR::FunctionCall_t* f_call, 
    ASR::Var_t* var_to_allocate, SymbolTable* current_scope, Vec<ASR::stmt_t*> &pass_result,
    ASR::ttype_t* func_ret_type = nullptr /*Pass In case Function was modified to subroutine*/) {

        /* Assertions */
        LCOMPILERS_ASSERT(f_call && var_to_allocate && current_scope)
        LCOMPILERS_ASSERT(ASRUtils::is_allocatable(&var_to_allocate->base))

        /* Get Return Type -- Duplicate It -- Set `return_t` */
        ASR::ttype_t* return_t {};
        {
            ASR::ttype_t* return_t_ = ASRUtils::get_FunctionType(ASRUtils::get_function(f_call->m_name))->m_return_var_type;
            if(!return_t_){
                LCOMPILERS_ASSERT_MSG(func_ret_type,
                                        "Must pass Function Return Type manually -- "
                                        "You're now allocating against a functionCall that its"
                                        "function has no return var"
                                        " -- If it got modified into subroutine,"
                                        " You'll probably find type in the Function_returnType MAP.")
                return_t_ = func_ret_type;
            }
            // An assumed-length character result has the length the
            // reference declares.
            if (ASRUtils::is_string_only(return_t_) &&
                    ASRUtils::get_string_type(return_t_)->m_len_kind == ASR::AssumedLength) {
                return_t_ = f_call->m_type;
            }
            return_t = ASRUtils::duplicate_type(al, return_t_);
        }

        /* Create Instance */
        auto instance = AllocateVarBasedOnFuncCall(al, f_call, current_scope, pass_result);
          
        // Replacing Type Will Make us End Up Having Appropriate Type (No FunctionParam, No FuncCall Inplace of FunctionParam) 
        instance.replace_ttype(return_t);

        /* Insert ALLOCATE Statment */
        instance.insert_allocate_stmt(var_to_allocate, return_t);
    }
};



// `result` is passed for the result of a function whose result is finalized
// after the statement that references the function (see
// handle_finalizable_result), and it is not a new variable made for that
// result: an element of a temporary that a pass made for the statement (an
// array constructor, an elemental reference), a variable of the procedure,
// or the target of an assignment made by a pass. Append to `out` what the
// intent(out) result dummy used to do to it when the function was invoked:
// its finalization (F2018 7.5.6.3 p7), unless it is an unallocated
// allocatable.
static void finalize_result_argument(Allocator &al, ASR::expr_t* result,
        SymbolTable* scope, Vec<ASR::stmt_t*> &out) {
    Vec<ASR::stmt_t*> finalization;
    finalization.reserve(al, 1);
    finalize_entity(al, result, scope, finalization);
    if (finalization.empty()) {
        return;
    }
    if (!ASRUtils::is_allocatable(ASRUtils::expr_type(result))) {
        for (size_t i = 0; i < finalization.size(); i++) {
            out.push_back(al, finalization[i]);
        }
        return;
    }
    const Location &loc = result->base.loc;
    Vec<ASR::expr_t*> allocated_args;
    allocated_args.reserve(al, 1);
    allocated_args.push_back(al, result);
    ASR::expr_t* is_allocated = ASRUtils::EXPR(
        ASR::make_IntrinsicImpureFunction_t(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
            allocated_args.p, allocated_args.n, 0,
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
    out.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
        is_allocated, finalization.p, finalization.n, nullptr, 0)));
}

static void prepare_allocatable_character_result(Allocator& al,
        ASR::expr_t* result, ASR::expr_t* value, Vec<ASR::stmt_t*>& body) {
    ASR::ttype_t* type = ASRUtils::expr_type(value);
    ASR::ttype_t* result_type = ASRUtils::expr_type(result);
    if (!ASRUtils::is_allocatable(type) || !ASRUtils::is_character(*type) ||
            !ASRUtils::is_allocatable(result_type) ||
            ASRUtils::get_string_type(result_type)->m_len_kind != ASR::DeferredLength) {
        return;
    }
    ASR::String_t* string = ASRUtils::get_string_type(type);
    if (string->m_len_kind != ASR::ExpressionLength || !string->m_len) {
        return;
    }
    // The explicit result length is an entry-time value; an array result's
    // shape is owned by the callee. Establish the length here, not in a declaration
    // evaluated before the call's metadata assignments. INTENT(OUT) releases
    // the allocation before the original function body executes.
    const Location& loc = value->base.loc;
    ASRUtils::ASRBuilder b(al, loc);
    Vec<ASR::dimension_t> dims;
    size_t rank = ASRUtils::extract_n_dims_from_ttype(type);
    dims.reserve(al, rank);
    for (size_t i = 0; i < rank; i++) {
        ASR::dimension_t dim;
        dim.loc = loc;
        dim.m_start = b.i32(1);
        dim.m_length = b.i32(0);
        dims.push_back(al, dim);
    }
    body.push_back(al, b.Deallocate(result));
    body.push_back(al, b.Allocate(result, dims.p, dims.size(),
        ASRUtils::Max::create_extent(al, string->m_len)));
}

class ReplaceFunctionCallWithSubroutineCall : public ASR::BaseExprReplacer<ReplaceFunctionCallWithSubroutineCall> {


private :

    Allocator & al;
    int result_counter = 0;
    SymbolTable* &current_scope;
    Vec<ASR::stmt_t*> &pass_result;
    // Mapping Modified Functions With What Used To Be Its Return Type -- It's Useful Later When Allocate Stmt Needed For FuncCall Return
    std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__TO__ReturnType_MAP_;

public:

    ReplaceFunctionCallWithSubroutineCall(
        Allocator                                           &al_,
        SymbolTable*                                        &current_scope,
        Vec<ASR::stmt_t*>                                   &pass_result_,
        std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__TO__ReturnType_MAP) 
        :al(al_),
         current_scope(current_scope),
         pass_result(pass_result_),
         Function__TO__ReturnType_MAP_(Function__TO__ReturnType_MAP) {}

private :

    void insert_implicit_deallocate(ASR::expr_t* result_var) {
        pass_result.push_back(al, ASRUtils::ASRBuilder(al, result_var->base.loc).Deallocate(result_var));
    }


    
    void traverse_functionCall_args(ASR::call_arg_t* call_args, size_t call_args_n){
        for(size_t i = 0; i < call_args_n; i++){
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &call_args[i].m_value;
            replace_expr(call_args[i].m_value);
            current_expr = current_expr_copy;
        }
    }

    /// Check if return slot must be allocated before passed to functionCall.
    bool allocate_stmt_needed_for_return_slot(ASR::ttype_t* function_return_t, ASR::ttype_t* return_slot_t){
        LCOMPILERS_ASSERT(
            ASRUtils::type_get_past_allocatable_pointer(function_return_t)->type ==
            ASRUtils::type_get_past_allocatable_pointer(return_slot_t)->type)
            
        if(ASRUtils::is_string_only(function_return_t)){
            LCOMPILERS_ASSERT(ASRUtils::is_string_only(return_slot_t))
            /*
                TRUE WHEN :
                * return slot is     --> `character(:), allocatable :: str`
                * function return is --> `character(len=expr) :: ret`

            */
            return  ASRUtils::is_allocatable(return_slot_t)
                &&  ASRUtils::get_string_type(return_slot_t)->m_len_kind == ASR::DeferredLength
                && !ASRUtils::is_allocatable(function_return_t) 
                &&  ASRUtils::get_string_type(function_return_t)->m_len_kind == ASR::ExpressionLength;

        } else if (ASRUtils::is_array(function_return_t)) {
            return ASRUtils::is_allocatable(return_slot_t)
                && !ASRUtils::is_pointer(return_slot_t);
        } else if (   ASR::is_a<ASR::List_t> (*function_return_t)
                   || ASR::is_a<ASR::Dict_t> (*function_return_t)
                   || ASR::is_a<ASR::Set_t>  (*function_return_t)
                   || ASR::is_a<ASR::Tuple_t>(*function_return_t)) {
            return false;
        } else {
             throw LCompilersException("Unhandled Type : " + ASRUtils::type_to_str_fortran_expr(function_return_t, nullptr));
        }
    }

    /// This function is creating the proper type for return slot variable
    /// WHY? Some return slot variables can't be of the exact type as their function return type.
    ASR::ttype_t* create_type_for_return_slot_var(ASR::ttype_t* function_return_t){
        return normalize_string_temporary_type(al, function_return_t->base.loc,
            ASRUtils::duplicate_type(al, function_return_t), true);
    }

public :

    // Whether `fc` calls a function turned into a subroutine whose result is
    // an allocatable scalar derived/polymorphic type finalized after the
    // statement that references it (F2018 7.5.6.3 p5).
    bool is_call_with_finalizable_allocatable_result(ASR::FunctionCall_t* fc) {
        ASR::Function_t* func = ASRUtils::get_function(fc->m_name);
        if (func == nullptr ||
                Function__TO__ReturnType_MAP_.find(func) ==
                    Function__TO__ReturnType_MAP_.end()) {
            return false;
        }
        LCOMPILERS_ASSERT(func->n_args > 0);
        ASR::Variable_t* result = ASRUtils::EXPR2VAR(
            func->m_args[func->n_args - 1]);
        return ASRUtils::is_finalizable_allocatable_function_result(fc->m_type,
            result->m_type_declaration);
    }

    // Whether `fc` calls a function turned into a subroutine whose result is
    // finalized after the statement that references it (F2018 7.5.6.3 p5).
    bool is_call_with_finalizable_result(ASR::FunctionCall_t* fc) {
        ASR::Function_t* func = ASRUtils::get_function(fc->m_name);
        if (func == nullptr ||
                Function__TO__ReturnType_MAP_.find(func) ==
                    Function__TO__ReturnType_MAP_.end()) {
            return false;
        }
        LCOMPILERS_ASSERT(func->n_args > 0);
        ASR::Variable_t* result = ASRUtils::EXPR2VAR(
            func->m_args[func->n_args - 1]);
        return ASRUtils::is_finalizable_function_result(fc->m_type,
            result->m_type_declaration);
    }

    // Whether the statement being transformed contains no other statement
    // and does not transfer control (ASRUtils::is_single_statement), and the
    // variables created for the results that it references in expressions.
    // They are declared by a BLOCK made of the statement, so that they are
    // finalized when it is done (see scope_statement_results).
    bool statement_can_be_block = false;
    std::vector<ASR::symbol_t*> statement_results;

    // A new variable of the current scope for the result of `x`. It is
    // the result, and it is finalized when its scope ends: the scope of the
    // pointer that the function_result_scope pass associated with the
    // result, or the BLOCK made of the statement.
    ASR::expr_t* create_finalizable_result_var(ASR::FunctionCall_t* x) {
        ASR::Function_t* func = ASRUtils::get_function(x->m_name);
        ASR::Variable_t* result = ASRUtils::EXPR2VAR(
            func->m_args[func->n_args - 1]);
        std::string name = current_scope->get_unique_name(
            "__libasr__created__var__" + std::to_string(result_counter++)
            + "_return_slot");
        ASR::symbol_t* result_sym = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(al, x->base.base.loc,
                current_scope, s2c(al, name), nullptr, 0,
                ASR::intentType::Local, nullptr, nullptr,
                ASR::storage_typeType::Default,
                ASRUtils::duplicate_type(al, x->m_type),
                result->m_type_declaration, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required,
                false));
        current_scope->add_symbol(name, result_sym);
        return ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc,
            result_sym));
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x){
        std::vector<ASR::expr_t*> original_args;
        for (size_t i = 0; i < x->n_args; i++) {
            original_args.push_back(x->m_args[i].m_value);
        }
        traverse_functionCall_args(x->m_args, x->n_args);
        ASR::expr_t* dt = x->m_dt;
        for (size_t i = 0; i < x->n_args; i++) {
            x->m_dt = passed_object_dispatch(x->m_dt, original_args[i],
                x->m_args[i].m_value);
        }
        if (x->m_dt && x->m_dt == dt) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &(x->m_dt);
            replace_expr(x->m_dt);
            current_expr = current_expr_copy;
        }

        ASR::Function_t* func = ASRUtils::get_function(x->m_name);
        bool was_converted = func && Function__TO__ReturnType_MAP_.count(func) > 0;
        // Elemental functions returning primitive scalars are not converted
        // to subroutines, but the call expression type is an array (due to
        // elemental expansion with array args). Extract the call into a
        // temporary assignment so that the later array_op pass can expand
        // it element-wise.
        if (func && ASRUtils::is_elemental(x->m_name) && !was_converted
                && PassUtils::is_aggregate_or_array_type(x->m_type)) {
            ASR::expr_t* result_var = PassUtils::create_var(
                result_counter++, "return_slot", x->base.base.loc,
                create_type_for_return_slot_var(x->m_type), al,
                current_scope, nullptr);
            ASR::stmt_t* assign = ASRUtils::STMT(ASR::make_Assignment_t(
                al, x->base.base.loc, result_var,
                ASRUtils::EXPR((ASR::asr_t*)x), nullptr, false, false, false, false));
            *current_expr = result_var;
            pass_result.push_back(al, assign);
            return;
        }
        if (func && ASRUtils::is_bindc_struct_return_function(func)) {
            // Hoist expression-position bind(c) struct calls into a local
            // temporary assignment so downstream passes (e.g. print_struct_type)
            // evaluate the call once and operate on a variable.
            ASR::expr_t* result_var = PassUtils::create_var(
                result_counter++, "return_slot", x->base.base.loc,
                create_type_for_return_slot_var(x->m_type), al,
                current_scope, func->m_return_var);
            ASR::stmt_t* assign = ASRUtils::STMT(ASR::make_Assignment_t(
                al, x->base.base.loc, result_var,
                ASRUtils::EXPR((ASR::asr_t*)x), nullptr, false, false, false, false));
            *current_expr = result_var;
            pass_result.push_back(al, assign);
            return;
        }
        if (PassUtils::is_result_returned_through_argument(x->m_type)) {

            // Create variable in current_scope to be holding the return.
            // For converted functions (structs/arrays), pass the last arg as
            // the sibling so create_var can extract the type_decl symbol.
            // A result that is finalized after the statement gets a new
            // variable of its own if the statement can be made a BLOCK.
            // Otherwise it reuses the variable, whose previous value is
            // finalized before the call (see finalize_result_argument).
            bool finalizable_result = is_call_with_finalizable_result(x);
            bool finalizable_allocatable_result = !finalizable_result &&
                is_call_with_finalizable_allocatable_result(x);
            ASR::expr_t* result_var = nullptr;
            if ((finalizable_result || finalizable_allocatable_result) &&
                    statement_can_be_block) {
                result_var = create_finalizable_result_var(x);
                statement_results.push_back(
                    ASR::down_cast<ASR::Var_t>(result_var)->m_v);
            } else {
                ASR::expr_t* sibling_var = (was_converted && func->n_args > 0)
                    ? func->m_args[func->n_args - 1] : nullptr;
                result_var = PassUtils::create_var(
                                            result_counter++,
                                            "return_slot", x->base.base.loc,
                                            create_type_for_return_slot_var(x->m_type) , al, current_scope, sibling_var);
            }

            /* Make Sure To Deallocate -- To Avoid Douple Allocation With Loops */
            if(ASRUtils::is_allocatable(ASRUtils::expr_type(result_var))) { insert_implicit_deallocate(result_var); }

            bool alloc_needed = false;
            if (ASRUtils::is_array(x->m_type) || PassUtils::is_non_primitive_return_type(x->m_type)) {
                alloc_needed = allocate_stmt_needed_for_return_slot(
                    x->m_type, ASRUtils::expr_type(result_var));
            }
            if(ASRUtils::is_array(x->m_type) && alloc_needed) {
                insert_allocate_stmt_for_array(al, result_var, ASRUtils::EXPR((ASR::asr_t*)x), &pass_result);
            } else if(PassUtils::is_non_primitive_return_type(x->m_type)
                && alloc_needed){

                // FunctionCall to modified function (currently subroutine)
                ASR::ttype_t* alloc_type = was_converted ? Function__TO__ReturnType_MAP_[func] : nullptr;

                AllocateVarBasedOnFuncCall::Allocate(
                    al, x, ASR::down_cast<ASR::Var_t>(result_var),current_scope, pass_result, alloc_type);
            }
            prepare_allocatable_character_result(al, result_var,
                ASRUtils::EXPR((ASR::asr_t*)x), pass_result);
            // Create new call args with `result_var` as last argument capturing return + Create a `subroutineCall`.
            Vec<ASR::call_arg_t> new_call_args;
            new_call_args.reserve(al,1);
            new_call_args.from_pointer_n_copy(al, x->m_args, x->n_args);
            new_call_args.push_back(al, {result_var->base.loc, result_var});
            ASR::stmt_t* subrout_call = ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(al, x->base.base.loc,
                                                x->m_name, nullptr, new_call_args.p, new_call_args.size(), x->m_dt,
                                                nullptr, false, current_scope, std::nullopt, true));
            if (finalizable_result && !statement_can_be_block) {
                finalize_result_argument(al, result_var, current_scope,
                    pass_result);
            }
            // replace functionCall with `result_var` + push subroutineCall into the body.
            *current_expr = result_var;
            pass_result.push_back(al, subrout_call);
        }
    }
};

// A local result destination can still be read through a captured callback.
// Follow known procedure actuals through calls, but not unknown procedure
// pointers or data objects that can carry them.
class CallbackAccess : public ASR::BaseWalkVisitor<CallbackAccess> {
    SymbolTable *routine;
    std::set<ASR::symbol_t*> &active;
    std::map<ASR::symbol_t*, ASR::symbol_t*> bindings;
    std::set<ASR::symbol_t*> blocks;

    static bool carries_callback(ASR::ttype_t *type, ASR::symbol_t *declaration,
            std::set<ASR::symbol_t*> &seen) {
        type = ASRUtils::extract_type(type);
        if (ASR::is_a<ASR::FunctionType_t>(*type)) return true;
        if (ASR::is_a<ASR::StructType_t>(*type)) {
            ASR::StructType_t *t = ASR::down_cast<ASR::StructType_t>(type);
            // A dynamic extension may add procedure-pointer components.
            if (!t->m_is_cstruct || t->m_is_unlimited_polymorphic) return true;
            declaration = ASRUtils::symbol_get_past_external(declaration);
            if (declaration == nullptr || !ASR::is_a<ASR::Struct_t>(*declaration)) {
                return true;
            }
            if (!seen.insert(declaration).second) return false;
            ASR::Struct_t *s = ASR::down_cast<ASR::Struct_t>(declaration);
            if (s->m_parent) {
                ASR::Struct_t *parent = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(s->m_parent));
                if (carries_callback(parent->m_struct_signature,
                        s->m_parent, seen)) return true;
            }
            for (size_t i = 0; i < s->n_members; i++) {
                ASR::symbol_t *member = ASRUtils::symbol_get_past_external(
                    s->m_symtab->get_symbol(s->m_members[i]));
                if (!ASR::is_a<ASR::Variable_t>(*member)) continue;
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(member);
                if (carries_callback(v->m_type, v->m_type_declaration, seen)) {
                    return true;
                }
            }
        } else if (ASR::is_a<ASR::UnionType_t>(*type)) {
            ASR::UnionType_t *t = ASR::down_cast<ASR::UnionType_t>(type);
            for (size_t i = 0; i < t->n_data_member_types; i++) {
                if (carries_callback(t->m_data_member_types[i], nullptr, seen)) {
                    return true;
                }
            }
        }
        return false;
    }

    ASR::symbol_t *procedure_symbol(ASR::expr_t *arg) {
        while (ASR::is_a<ASR::FunctionPointerCast_t>(*arg)) {
            arg = ASR::down_cast<ASR::FunctionPointerCast_t>(arg)->m_arg;
        }
        if (!ASR::is_a<ASR::Var_t>(*arg)) return nullptr;
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(arg)->m_v);
        auto it = bindings.find(sym);
        return it == bindings.end() ? sym : it->second;
    }

    bool argument(ASR::expr_t *arg) {
        if (arg == nullptr) return false;
        ASR::ttype_t *type = ASRUtils::extract_type(ASRUtils::expr_type(arg));
        if (ASR::is_a<ASR::FunctionType_t>(*type)) {
            return call(procedure_symbol(arg), nullptr, 0, nullptr);
        }
        ASR::symbol_t *declaration = ASR::is_a<ASR::StructType_t>(*type)
            ? ASRUtils::get_struct_sym_from_struct_expr(arg) : nullptr;
        std::set<ASR::symbol_t*> seen;
        return carries_callback(type, declaration, seen);
    }

    void declarations(SymbolTable *scope) {
        for (auto &item : scope->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            visit_ttype(*v->m_type);
            if (v->m_symbolic_value) visit_expr(*v->m_symbolic_value);
            if (captures) return;
        }
    }

public:
    bool captures = false;

    CallbackAccess(SymbolTable *routine_, std::set<ASR::symbol_t*> &active_)
        : routine(routine_), active(active_) {}

    bool call(ASR::symbol_t *name, ASR::call_arg_t *args, size_t n_args,
            ASR::expr_t *dt) {
        if (argument(dt)) return true;
        for (size_t i = 0; i < n_args; i++) {
            if (argument(args[i].m_value)) return true;
        }
        name = ASRUtils::symbol_get_past_external(name);
        auto binding = bindings.find(name);
        if (binding != bindings.end()) name = binding->second;
        if (name && ASR::is_a<ASR::StructMethodDeclaration_t>(*name)) {
            name = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructMethodDeclaration_t>(name)->m_proc);
        }
        if (name == nullptr || !ASR::is_a<ASR::Function_t>(*name)) return true;
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(name);
        if (ASRUtils::get_FunctionType(fn)->m_deftype !=
                ASR::deftypeType::Implementation ||
                AccessPaths::contained_in(fn, routine)) return true;
        // Recursive calls with changing procedure actuals are not a proof of
        // noncapture. Do not lose their context in a symbol-only cache.
        if (!active.insert(name).second) return true;
        CallbackAccess body(routine, active);
        for (size_t i = 0; i < n_args && i < fn->n_args; i++) {
            ASR::expr_t *arg = args[i].m_value;
            if (arg && ASR::is_a<ASR::FunctionType_t>(
                    *ASRUtils::extract_type(ASRUtils::expr_type(arg))) &&
                    ASR::is_a<ASR::Var_t>(*fn->m_args[i])) {
                body.bindings[ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v)] =
                        procedure_symbol(arg);
            }
        }
        body.declarations(fn->m_symtab);
        for (size_t i = 0; i < fn->n_body && !body.captures; i++) {
            body.visit_stmt(*fn->m_body[i]);
        }
        active.erase(name);
        return body.captures;
    }

    void visit_stmt(const ASR::stmt_t &x) {
        if (!captures) BaseWalkVisitor::visit_stmt(x);
    }
    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        captures |= call(x.m_name, x.m_args, x.n_args, x.m_dt);
        if (!captures) BaseWalkVisitor::visit_FunctionCall(x);
    }
    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        captures |= call(x.m_name, x.m_args, x.n_args, x.m_dt);
        if (!captures) BaseWalkVisitor::visit_SubroutineCall(x);
    }
    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(x.m_m);
        if (!blocks.insert(sym).second) return;
        ASR::Block_t *b = ASR::down_cast<ASR::Block_t>(sym);
        declarations(b->m_symtab);
        for (size_t i = 0; i < b->n_body && !captures; i++) {
            visit_stmt(*b->m_body[i]);
        }
    }
    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(x.m_m);
        if (!blocks.insert(sym).second) return;
        ASR::AssociateBlock_t *b = ASR::down_cast<ASR::AssociateBlock_t>(sym);
        declarations(b->m_symtab);
        for (size_t i = 0; i < b->n_body && !captures; i++) {
            visit_stmt(*b->m_body[i]);
        }
    }
};

class ReplaceFunctionCallWithSubroutineCallVisitor:
    public ASR::CallReplacerOnExpressionsVisitor<ReplaceFunctionCallWithSubroutineCallVisitor> {

    private:

        Allocator& al;
        Vec<ASR::stmt_t*> pass_result;
        ReplaceFunctionCallWithSubroutineCall replacer;
        bool remove_original_statement = false;
        Vec<ASR::stmt_t*>* parent_body = nullptr;
        // Pointer variable -> the variable the pointer was last associated
        // with, for the pointer temporaries earlier passes introduce.
        std::unordered_map<ASR::symbol_t*, ASR::symbol_t*> pointer_base_;

        // Peel array elements, array sections, structure/union components and
        // physical casts off a designator and return the variable it is
        // ultimately rooted at, or nullptr if `e` is not a designator (a
        // literal, a function call, an arithmetic expression, ...).
        static ASR::symbol_t* designator_base_symbol(ASR::expr_t *e) {
            while (e != nullptr) {
                switch (e->type) {
                    case ASR::exprType::Var: {
                        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(e)->m_v);
                        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
                            // e.g. a procedure passed as an actual argument
                            return nullptr;
                        }
                        return sym;
                    }
                    case ASR::exprType::ArrayItem:
                        e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                        break;
                    case ASR::exprType::ArraySection:
                        e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
                        break;
                    case ASR::exprType::StructInstanceMember:
                        e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                        break;
                    case ASR::exprType::UnionInstanceMember:
                        e = ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
                        break;
                    case ASR::exprType::StringItem:
                        e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
                        break;
                    case ASR::exprType::StringSection:
                        e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
                        break;
                    case ASR::exprType::ArrayPhysicalCast:
                        e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
                        break;
                    case ASR::exprType::BufferCast:
                        e = ASR::down_cast<ASR::BufferCast_t>(e)->m_arg;
                        break;
                    case ASR::exprType::Cast: {
                        ASR::Cast_t *c = ASR::down_cast<ASR::Cast_t>(e);
                        if (c->m_kind == ASR::cast_kindType::ClassToStruct ||
                            c->m_kind == ASR::cast_kindType::ClassToClass ||
                            c->m_kind == ASR::cast_kindType::ClassToIntrinsic) {
                            e = c->m_arg;
                            break;
                        }
                        return nullptr;
                    }
                    default:
                        return nullptr;
                }
            }
            return nullptr;
        }

        // The variable `sym` ultimately designates.  An array section actual
        // argument reaches this pass as a pointer temporary associated with
        // the section, so without this the aliasing is no longer visible.
        // One probe, never a walk: record_pointer_association resolves before
        // it stores.  The map is not transitively closed for all that — a
        // symbol that was stored as a value can become a key later — so a
        // stale chain may survive, and is deliberately left unresolved.
        ASR::symbol_t* resolve_pointer_base(ASR::symbol_t *sym) const {
            auto it = pointer_base_.find(sym);
            return it == pointer_base_.end() ? sym : it->second;
        }

        // True when `e` is a pointer, or is rooted at a variable with the
        // TARGET attribute, i.e. storage that some pointer may designate.
        // Array elements and sections, structure and union components,
        // string elements and sections and physical casts are looked through.
        static bool expr_has_pointer_or_target(ASR::expr_t *e) {
            while (e != nullptr) {
                if (ASRUtils::is_pointer(ASRUtils::expr_type(e))) {
                    return true;
                }
                switch (e->type) {
                    case ASR::exprType::Var: {
                        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(e)->m_v);
                        return sym != nullptr && ASR::is_a<ASR::Variable_t>(*sym)
                            && ASR::down_cast<ASR::Variable_t>(sym)->m_target_attr;
                    }
                    case ASR::exprType::ArrayItem:
                        e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                        break;
                    case ASR::exprType::ArraySection:
                        e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
                        break;
                    case ASR::exprType::StructInstanceMember:
                        e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                        break;
                    case ASR::exprType::UnionInstanceMember:
                        e = ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
                        break;
                    case ASR::exprType::StringItem:
                        e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
                        break;
                    case ASR::exprType::StringSection:
                        e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
                        break;
                    case ASR::exprType::ArrayPhysicalCast:
                        e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
                        break;
                    case ASR::exprType::BufferCast:
                        e = ASR::down_cast<ASR::BufferCast_t>(e)->m_arg;
                        break;
                    case ASR::exprType::Cast: {
                        ASR::Cast_t *c = ASR::down_cast<ASR::Cast_t>(e);
                        if (c->m_kind == ASR::cast_kindType::ClassToStruct ||
                            c->m_kind == ASR::cast_kindType::ClassToClass ||
                            c->m_kind == ASR::cast_kindType::ClassToIntrinsic) {
                            e = c->m_arg;
                            break;
                        }
                        return false;
                    }
                    default:
                        return false;
                }
            }
            return false;
        }

        // True when `e` is, or is reached through, a pointer: `p`, `q%ptr`,
        // `q%ptr%v`. Where such a pointer points is not visible to this pass.
        static bool expr_has_pointer_component(ASR::expr_t *e) {
            while (e != nullptr) {
                if (ASRUtils::is_pointer(ASRUtils::expr_type(e))) {
                    return true;
                }
                switch (e->type) {
                    case ASR::exprType::ArrayItem:
                        e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                        break;
                    case ASR::exprType::StructInstanceMember:
                        e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                        break;
                    case ASR::exprType::BufferCast:
                        e = ASR::down_cast<ASR::BufferCast_t>(e)->m_arg;
                        break;
                    case ASR::exprType::Cast: {
                        ASR::Cast_t *c = ASR::down_cast<ASR::Cast_t>(e);
                        if (c->m_kind == ASR::cast_kindType::ClassToStruct ||
                            c->m_kind == ASR::cast_kindType::ClassToClass ||
                            c->m_kind == ASR::cast_kindType::ClassToIntrinsic) {
                            e = c->m_arg;
                            break;
                        }
                        return false;
                    }
                    default:
                        return false;
                }
            }
            return false;
        }

        // True when `a` and `b` may designate overlapping storage, i.e. they
        // are rooted at the same variable.  A whole object and one of its
        // components or elements alias each other, so the two designators do
        // not have to have the same shape (`t` aliases `t%v` and `t%v(1:2)`).
        // Pointers whose association the map cannot see are treated
        // conservatively, see the fallback below.
        bool expr_may_alias(ASR::expr_t *a, ASR::expr_t *b) {
            ASR::symbol_t *a_sym = designator_base_symbol(a);
            if (a_sym == nullptr) {
                return false;
            }
            ASR::symbol_t *b_sym = designator_base_symbol(b);
            if (b_sym == nullptr) {
                return false;
            }
            // Associations recorded from the Associate statements walked so far.
            if (resolve_pointer_base(a_sym) == resolve_pointer_base(b_sym)) {
                return true;
            }
            // Fallback (#13300). The map is built by one source-order walk, so
            // it misses an association made in a branch, across a loop back
            // edge or in a callee. When `a` and `b` can both be reached
            // through a pointer, and at least one of them really is, assume
            // they may overlap: a temporary costs a copy, a missed alias
            // corrupts memory. Two plain TARGET variables cannot alias
            // without a pointer, so they are left alone.
            //
            // The temporary has the type of the target `a`. For a target that
            // is itself a pointer (an ASSOCIATE name, a pointer variable) it
            // would be a pointer that is never associated, so such targets
            // keep the behaviour of the map above.
            if (ASRUtils::is_pointer(ASRUtils::expr_type(a))) {
                return false;
            }
            if (expr_has_pointer_or_target(a) && expr_has_pointer_or_target(b)) {
                return expr_has_pointer_component(a) || expr_has_pointer_component(b);
            }
            return false;
        }

        // True when the function `fc` calls may access the storage of the
        // assignment target `target` other than through its arguments, by use
        // or host association: the target is rooted at a module variable, a
        // variable of a host, a variable in a common block or what a pointer
        // may point to, or the function, or a procedure passed to it, may be
        // contained in the procedure of the assignment and so may access
        // its locals and dummy arguments. The result must then not be
        // returned into the target: the function would see the target
        // defined before the whole value is evaluated (F2018 10.2.1.3).
        // A target that is itself a pointer keeps the behaviour of
        // expr_may_alias, see there.
        bool callee_may_access_target(ASR::FunctionCall_t *fc,
                ASR::expr_t *target) {
            if (ASRUtils::is_pointer(ASRUtils::expr_type(target))) {
                return false;
            }
            if (expr_has_pointer_or_target(target)) {
                return true;
            }
            ASR::symbol_t *root = designator_base_symbol(target);
            if (root == nullptr) {
                return false;
            }
            SymbolTable *routine = AccessPaths::enclosing_routine(current_scope);
            if (ASR::down_cast<ASR::Variable_t>(root)->m_common_block != nullptr ||
                    AccessPaths::reachable_elsewhere(root, routine)) {
                return true;
            }
            ASR::Variable_t *variable = ASR::down_cast<ASR::Variable_t>(root);
            ASR::ttype_t *element_type = ASRUtils::extract_type(variable->m_type);
            if (variable->m_intent == ASR::intentType::Local &&
                    variable->m_storage == ASR::storage_typeType::Default &&
                    ASRUtils::is_array(variable->m_type) &&
                    (ASR::is_a<ASR::Integer_t>(*element_type) ||
                     ASR::is_a<ASR::UnsignedInteger_t>(*element_type) ||
                     ASR::is_a<ASR::Real_t>(*element_type) ||
                     ASR::is_a<ASR::Complex_t>(*element_type)) &&
                    !may_be_storage_associated(variable) &&
                    variable->n_codims == 0 &&
                    !variable->m_is_volatile && !variable->m_is_asynchronous &&
                    !ASRUtils::has_scoped_variable_attribute(*variable, routine)) {
                bool has_contained_procedure = false;
                ASRUtils::for_each_symbol_in_scope_and_constructs(routine,
                    [&](ASR::symbol_t *symbol) {
                        has_contained_procedure |= ASR::is_a<ASR::Function_t>(*symbol) ||
                            ASR::is_a<ASR::Template_t>(*symbol);
                    });
                // Without a contained procedure, a callback cannot capture
                // a nonescaping automatic local, including a fresh result slot.
                if (!has_contained_procedure) return false;
            }
            std::set<ASR::symbol_t*> active;
            CallbackAccess callbacks(routine, active);
            return callbacks.call(fc->m_name, fc->m_args, fc->n_args, fc->m_dt);
        }

        // Remember what a pointer was associated with, so that a later call
        // argument that reaches this pass as a pointer temporary can still be
        // recognised as designating part of the assignment target.
        void record_pointer_association(ASR::expr_t *target, ASR::expr_t *value) {
            if (target == nullptr || !ASR::is_a<ASR::Var_t>(*target)) {
                return;
            }
            ASR::symbol_t *ptr_sym = designator_base_symbol(target);
            if (ptr_sym == nullptr) {
                return;
            }
            ASR::symbol_t *base_sym = value == nullptr
                ? nullptr : designator_base_symbol(value);
            // Resolve now, not at lookup time: `p => q` records the variable
            // `q` designates *at this point*, which is what `p` designates
            // for the rest of the procedure even if `q` is re-associated
            // later.
            if (base_sym != nullptr) {
                base_sym = resolve_pointer_base(base_sym);
            }
            if (base_sym == nullptr || base_sym == ptr_sym) {
                pointer_base_.erase(ptr_sym);
            } else {
                pointer_base_[ptr_sym] = base_sym;
            }
        }

    public:

        ReplaceFunctionCallWithSubroutineCallVisitor(
            Allocator& al_,
            std::unordered_map<ASR::Function_t*, ASR::ttype_t*> &Function__TO__ReturnType_MAP)
            :al(al_), replacer(al, current_scope, pass_result, Function__TO__ReturnType_MAP)
        {
            pass_result.n = 0;
            pass_result.reserve(al, 1);
            visit_expr_after_replacement = false;
        }

        void call_replacer(){
            replacer.current_expr = current_expr;
            replacer.replace_expr(*current_expr);
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            if(!pass_result.empty()){  // Flush `pass_result`.
                if (parent_body != nullptr) {
                    for(size_t i = 0; i < pass_result.size(); i++){
                        parent_body->push_back(al, pass_result[i]);
                    }
                } else {
                    for(size_t i = 0; i < pass_result.size(); i++){
                        body.push_back(al, pass_result[i]);
                    }
                }
                pass_result.n = 0;
            }
            bool remove_original_statement_copy = remove_original_statement;
            bool statement_can_be_block_copy = replacer.statement_can_be_block;
            std::vector<ASR::symbol_t*> statement_results_copy;
            statement_results_copy.swap(replacer.statement_results);
            for (size_t i = 0; i < n_body; i++) {
                parent_body = &body;
                remove_original_statement = false;
                replacer.statement_can_be_block =
                    ASRUtils::is_single_statement(*m_body[i]);
                replacer.statement_results.clear();
                visit_stmt(*m_body[i]);
                if (!replacer.statement_results.empty()) {
                    Vec<ASR::stmt_t*> statement;
                    statement.reserve(al, pass_result.size() + 1);
                    for (size_t j = 0; j < pass_result.size(); j++) {
                        statement.push_back(al, pass_result[j]);
                    }
                    pass_result.n = 0;
                    if (!remove_original_statement) {
                        statement.push_back(al, m_body[i]);
                    }
                    body.push_back(al, scope_statement_results(
                        m_body[i]->base.loc, statement));
                    continue;
                }
                if( pass_result.size() > 0 ) {
                    for (size_t j=0; j < pass_result.size(); j++) {
                        body.push_back(al, pass_result[j]);
                    }
                    pass_result.n = 0;
                }
                if (!remove_original_statement){
                    body.push_back(al, m_body[i]);
                }
            }
            replacer.statement_can_be_block = statement_can_be_block_copy;
            replacer.statement_results.swap(statement_results_copy);
            remove_original_statement = remove_original_statement_copy;
            m_body = body.p;
            n_body = body.size();
            parent_body = nullptr; // Avoid dangling pointer bugs
        }

        // The BLOCK made of `statement`, a statement and the calls that
        // return the results it references (F2018 7.5.6.3 p5) into
        // replacer.statement_results, which become variables of the BLOCK:
        // they are finalized when the statement is done, like any variable
        // of a BLOCK, and not again when the procedure returns.
        ASR::stmt_t* scope_statement_results(const Location &loc,
                Vec<ASR::stmt_t*> &statement) {
            SymbolTable* block_scope = al.make_new<SymbolTable>(current_scope);
            for (ASR::symbol_t* result : replacer.statement_results) {
                std::string name = ASRUtils::symbol_name(result);
                LCOMPILERS_ASSERT(current_scope->get_symbol(name) == result);
                current_scope->erase_symbol(name);
                ASR::down_cast<ASR::Variable_t>(result)->m_parent_symtab =
                    block_scope;
                block_scope->add_symbol(name, result);
            }
            replacer.statement_results.clear();
            std::string block_name = current_scope->get_unique_name(
                "__libasr_function_result_block");
            ASR::asr_t* block = ASR::make_Block_t(al, loc, block_scope,
                s2c(al, block_name), statement.p, statement.n);
            block_scope->asr_owner = block;
            ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(block);
            current_scope->add_symbol(block_name, block_sym);
            return ASRUtils::STMT(ASR::make_BlockCall_t(al, loc, -1, block_sym));
        }

        bool is_function_call_returning_aggregate_type(ASR::expr_t* m_value) {
            bool is_function_call = ASR::is_a<ASR::FunctionCall_t>(*m_value);
            if (!is_function_call)
                return false;

            ASR::FunctionCall_t *fc = ASR::down_cast<ASR::FunctionCall_t>(m_value);
            if (ASRUtils::is_elemental(fc->m_name) && ASRUtils::is_array(fc->m_type)) {
                ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(fc->m_type);

                // Check if the type of elements in the array is aggregate or not
                return ASRUtils::is_aggregate_type(array_t->m_type) ||
                    PassUtils::is_aggregate_or_array_type(array_t->m_type);
            }

            return PassUtils::is_aggregate_or_array_type(m_value);
        }

        // `p => f(...)`, where the result of `f` is finalized after the
        // statement that references it (F2018 7.5.6.3 p5). Such an
        // association is made by semantics for the associate name of an
        // ASSOCIATE construct whose selector is a reference to `f`, and by
        // the function_result_scope pass for every other reference, in the
        // BLOCK it makes of the statement. The result is returned into a new
        // variable of the scope of the association, the construct or that
        // BLOCK, which is finalized when that scope ends, and only then.
        void associate_finalizable_result(const Location &loc,
                ASR::Associate_t &associate, ASR::FunctionCall_t* fc) {
            ASR::expr_t* result_var = replacer.create_finalizable_result_var(fc);
            Vec<ASR::call_arg_t> s_args;
            s_args.reserve(al, fc->n_args + 1);
            for (size_t i = 0; i < fc->n_args; i++) {
                s_args.push_back(al, fc->m_args[i]);
            }
            ASR::call_arg_t result_arg;
            result_arg.loc = result_var->base.loc;
            result_arg.m_value = result_var;
            s_args.push_back(al, result_arg);
            pass_result.push_back(al, ASRUtils::STMT(
                ASRUtils::make_SubroutineCall_t_util(al, loc, fc->m_name,
                    fc->m_original_name, s_args.p, s_args.size(), fc->m_dt,
                    nullptr, false, current_scope, std::nullopt, true)));
            associate.m_value = result_var;
            remove_original_statement = false;
        }

        static bool is_allocatable_scalar_result_to_non_allocatable(
                ASR::expr_t* value, ASR::expr_t* target) {
            ASR::ttype_t* value_type = ASRUtils::expr_type(value);
            ASR::ttype_t* target_type = ASRUtils::expr_type(target);
            return ASRUtils::is_allocatable(value_type) &&
                !ASRUtils::is_array(value_type) &&
                !ASRUtils::is_allocatable(target_type) &&
                !ASRUtils::is_array(target_type);
        }

        // Whether `value` is an allocatable scalar structure result that may
        // be finalized, assigned to an allocatable scalar `target`. A
        // polymorphic result may have a dynamic type with a final
        // subroutine that its declared type does not have.
        static bool is_finalizable_allocatable_scalar_result_to_allocatable(
                ASR::expr_t* value, ASR::expr_t* target) {
            ASR::ttype_t* value_type = ASRUtils::expr_type(value);
            ASR::ttype_t* target_type = ASRUtils::expr_type(target);
            if (!ASRUtils::is_allocatable(value_type) ||
                    ASRUtils::is_array(value_type) ||
                    !ASRUtils::is_allocatable(target_type) ||
                    ASRUtils::is_array(target_type)) {
                return false;
            }
            ASR::ttype_t* value_elem = ASRUtils::extract_type(value_type);
            if (!ASR::is_a<ASR::StructType_t>(*value_elem)) {
                return false;
            }
            return ASRUtils::is_class_type(value_elem) ||
                ASRUtils::struct_needs_finalization(result_struct_sym(value));
        }

        // The derived type of the result of the call `value`. The result
        // variable of a function made a subroutine is its last argument.
        static ASR::symbol_t* result_struct_sym(ASR::expr_t* value) {
            ASR::symbol_t* struct_sym =
                ASRUtils::get_struct_sym_from_struct_expr(value);
            if (struct_sym == nullptr && ASR::is_a<ASR::FunctionCall_t>(*value)) {
                ASR::Function_t* func = ASRUtils::get_function(
                    ASR::down_cast<ASR::FunctionCall_t>(value)->m_name);
                if (func != nullptr && func->n_args > 0) {
                    struct_sym = ASRUtils::get_struct_sym_from_struct_expr(
                        func->m_args[func->n_args - 1]);
                }
            }
            return struct_sym;
        }

        bool subroutine_call_from_function(const Location &loc, ASR::stmt_t &xx) {
            ASR::expr_t* value = nullptr;
            ASR::expr_t* target = nullptr;
            bool is_pointer_return = false;
            bool use_temp_var_for_return = false;
            bool allocatable_result_to_non_allocatable = false;
            bool finalizable_allocatable_result = false;
            if (ASR::is_a<ASR::Assignment_t>(xx)) {
                ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(&xx);
                value = assignment->m_value;
                target = assignment->m_target;
                // The value of what a pointer result points to is copied to
                // the target, also when the target is a pointer: that keeps
                // its association, so the result is not returned into it.
                use_temp_var_for_return = ASRUtils::is_pointer(
                    ASRUtils::expr_type(assignment->m_value));
                is_pointer_return = use_temp_var_for_return;
                // An allocatable scalar result is returned through an
                // allocatable dummy, which a target that is not allocatable
                // cannot be associated with: return it into an allocatable
                // temporary, assign that to the target and deallocate it,
                // which finalizes the result (F2018 7.5.6.3 p5). An array
                // result gets its temporary in the array_struct_temporary
                // pass.
                allocatable_result_to_non_allocatable =
                    is_allocatable_scalar_result_to_non_allocatable(value, target);
                use_temp_var_for_return = use_temp_var_for_return ||
                    allocatable_result_to_non_allocatable;
                // The result of a nonpointer function is finalized after the
                // statement (F2018 7.5.6.3 p5): it is an object of its own,
                // and not the variable. Return it into a temporary, assign
                // that to the variable and deallocate it, which finalizes it.
                // A new target is not finalized: the result is returned into
                // it and becomes it (see below).
                finalizable_allocatable_result = !assignment->m_new_target &&
                    is_finalizable_allocatable_scalar_result_to_allocatable(
                        value, target);
                use_temp_var_for_return = use_temp_var_for_return ||
                    finalizable_allocatable_result;
                {
                    ASR::ttype_t* target_type_ = ASRUtils::extract_type(
                        ASRUtils::expr_type(target));
                    ASR::ttype_t* value_type_ = ASRUtils::extract_type(
                        ASRUtils::expr_type(value));
                    // A polymorphic result cannot be returned through a
                    // nonpolymorphic variable either.
                    if (ASRUtils::is_class_type(target_type_) !=
                            ASRUtils::is_class_type(value_type_)) {
                        use_temp_var_for_return = true;
                    }
                }
            } else if (ASR::is_a<ASR::Associate_t>(xx)) {
                ASR::Associate_t* associate = ASR::down_cast<ASR::Associate_t>(&xx);
                value = associate->m_value;
                target = associate->m_target;
                // The target is associated with what the result points to, so
                // a temporary for the result is a pointer as well: an
                // allocatable one would be deallocated, with that object,
                // when the procedure returns.
                is_pointer_return = ASRUtils::is_pointer(ASRUtils::expr_type(value));
                // When the target and function result differ in polymorphism
                // (class -> type or type -> class), return the result into a
                // temporary of the function's return type and keep the
                // Associate statement so the polymorphic descriptor (vtable
                // and data pointer) is updated properly.
                ASR::ttype_t* target_type = ASRUtils::extract_type(
                    ASRUtils::expr_type(target));
                ASR::ttype_t* value_type = ASRUtils::extract_type(
                    ASRUtils::expr_type(value));
                if (ASRUtils::is_class_type(target_type) !=
                    ASRUtils::is_class_type(value_type)) {
                    use_temp_var_for_return = true;
                }
            } else {
                LCOMPILERS_ASSERT("Only Assignment_t and Associate_t allowed.");
            }
            ASR::FunctionCall_t* fc = ASR::down_cast<ASR::FunctionCall_t>(value);

            // We skip the generic expression visitor on this statement, so
            // ensure nested calls inside the function call arguments are still replaced.
            std::vector<ASR::expr_t*> original_args;
            for (size_t i = 0; i < fc->n_args; i++) {
                original_args.push_back(fc->m_args[i].m_value);
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = &fc->m_args[i].m_value;
                call_replacer();
                current_expr = current_expr_copy;
            }
            ASR::expr_t* dt = fc->m_dt;
            for (size_t i = 0; i < fc->n_args; i++) {
                fc->m_dt = passed_object_dispatch(fc->m_dt, original_args[i],
                    fc->m_args[i].m_value);
            }
            if (fc->m_dt && fc->m_dt == dt) {
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = &fc->m_dt;
                call_replacer();
                current_expr = current_expr_copy;
            }

            ASR::Function_t* func = ASRUtils::get_function(fc->m_name);
            if (func != nullptr) {
                if (ASRUtils::is_bindc_struct_return_function(func)) {
                    // Keep direct Assignment/Associate statements intact without
                    // converting the call to a subroutine or adding a redundant
                    // temporary, while still replacing nested calls in target.
                    ASR::expr_t** current_expr_copy = current_expr;
                    if (ASR::is_a<ASR::Assignment_t>(xx)) {
                        current_expr = &ASR::down_cast<ASR::Assignment_t>(&xx)->m_target;
                    } else {
                        current_expr = &ASR::down_cast<ASR::Associate_t>(&xx)->m_target;
                    }
                    call_replacer();
                    current_expr = current_expr_copy;
                    return true;
                }
                ASR::FunctionType_t* func_type_type = ASRUtils::get_FunctionType(func);
                if (func_type_type->m_abi == ASR::abiType::BindC) {
                    return false; // Skip transformation for bind(C) functions
                }
            }

            if (ASR::is_a<ASR::Associate_t>(xx) &&
                    replacer.is_call_with_finalizable_result(fc)) {
                associate_finalizable_result(loc,
                    *ASR::down_cast<ASR::Associate_t>(&xx), fc);
                return true;
            }

            Vec<ASR::call_arg_t> s_args;
            s_args.reserve(al, fc->n_args + 1);
            for( size_t i = 0; i < fc->n_args; i++ ) {
                s_args.push_back(al, fc->m_args[i]);

                if (fc->m_args[i].m_value && this->expr_may_alias(target, fc->m_args[i].m_value)) {
                    use_temp_var_for_return = true;
                }
            }

            if (fc->m_dt && this->expr_may_alias(target, fc->m_dt)) {
                use_temp_var_for_return = true;
            }

            if (ASR::is_a<ASR::Assignment_t>(xx) &&
                    !ASR::down_cast<ASR::Assignment_t>(&xx)->m_new_target &&
                    callee_may_access_target(fc, target)) {
                use_temp_var_for_return = true;
            }

            // Use a temp var for storing result if target is passed as input to the function, then assign the temp var to the target.
            if (use_temp_var_for_return) {
                ASR::expr_t *result_var = nullptr;
                // When the function returns a class pointer but the target is a concrete
                // type pointer (Associate case), the temp must match the function's return
                // type so it can hold the class descriptor.  Use the FunctionCall's type
                // for the temp, but get the struct symbol from the target (both share the
                // same underlying struct, the function's m_return_var was already cleared
                // by the CreateFunctionFromSubroutine pass).
                ASR::ttype_t* target_unwrapped = ASRUtils::extract_type(
                    ASRUtils::expr_type(target));
                ASR::ttype_t* value_unwrapped = ASRUtils::extract_type(
                    ASRUtils::expr_type(value));
                bool class_to_type_mismatch = !ASRUtils::is_class_type(target_unwrapped) &&
                    ASRUtils::is_class_type(value_unwrapped);
                bool type_to_class_mismatch = ASRUtils::is_class_type(target_unwrapped) &&
                    !ASRUtils::is_class_type(value_unwrapped);
                // The scalar temporary of an assignment receives the result,
                // so it is allocatable or a pointer only when the result is.
                // With the attributes of the target instead, the result of
                // `p = f(p)` for a pointer `p` would be stored through a
                // pointer that is never associated.
                ASR::ttype_t* target_type = ASRUtils::expr_type(target);
                ASR::ttype_t* value_type = ASRUtils::expr_type(value);
                bool attribute_mismatch = ASR::is_a<ASR::Assignment_t>(xx) &&
                    !ASRUtils::is_array(target_type) &&
                    (ASRUtils::is_pointer(target_type) != ASRUtils::is_pointer(value_type) ||
                     ASRUtils::is_allocatable(target_type) != ASRUtils::is_allocatable(value_type));

                if (class_to_type_mismatch || type_to_class_mismatch ||
                        allocatable_result_to_non_allocatable || attribute_mismatch ||
                        finalizable_allocatable_result) {
                    ASR::ttype_t* var_type = normalize_string_temporary_type(al,
                        value->base.loc, ASRUtils::duplicate_type(al,
                            ASRUtils::expr_type(value)), true);
                    std::string var_name = current_scope->get_unique_name(
                        "__libasr_created__subroutine_from_function_");
                    ASR::symbol_t* struct_sym = nullptr;
                    if (type_to_class_mismatch || finalizable_allocatable_result) {
                        struct_sym = result_struct_sym(value);
                    } else {
                        struct_sym = ASRUtils::get_struct_sym_from_struct_expr(target);
                    }
                    ASR::symbol_t* temp_sym = ASR::down_cast<ASR::symbol_t>(
                        ASRUtils::make_Variable_t_util(
                            al, target->base.loc, current_scope, s2c(al, var_name),
                            nullptr, 0, ASR::intentType::Local,
                            nullptr, nullptr, ASR::storage_typeType::Default,
                            var_type, struct_sym, ASR::abiType::Source,
                            ASR::accessType::Public, ASR::presenceType::Required, false));
                    current_scope->add_symbol(var_name, temp_sym);
                    result_var = ASRUtils::EXPR(ASR::make_Var_t(
                        al, temp_sym->base.loc, temp_sym));
                } else if (ASRUtils::is_array(ASRUtils::expr_type(target))) {
                    result_var = create_temporary_variable_for_array(al, target, current_scope, "_subroutine_from_function_", is_pointer_return);      //TODO: move this function impl & definition from array_struct_temporary.cpp file to pass_utils
                } else {
                    result_var = create_temporary_variable_for_scalar(al, target, current_scope, "_subroutine_from_function_", is_pointer_return);     //TODO: move this function impl & definition from array_struct_temporary.cpp file to pass_utils
                }

                // It doesn't (and shouldn't) insert anything if result_var isn't array or allocatable
                insert_allocate_stmt_for_array(al, result_var, value, &pass_result);
                target = result_var;
            }

            bool value_and_target_allocatable_array = false;
            // A new target has no shape for the result to conform to, so an
            // allocatable array result is returned straight into it rather
            // than into a temporary that is then moved into it: an assignment
            // that defines a new target copies its value (asr_verify.cpp).
            bool new_target = ASR::is_a<ASR::Assignment_t>(xx) &&
                ASR::down_cast<ASR::Assignment_t>(&xx)->m_new_target;
            if (ASRUtils::is_allocatable(value) && ASRUtils::is_allocatable(target)) {
                // Pass in a temporary instead of the target, this is done for bounds checking in assignment to an array from a FunctionCall
                if (ASRUtils::is_array(ASRUtils::expr_type(target)) &&
                    ASRUtils::is_array(ASRUtils::expr_type(value)) &&
                    ASR::is_a<ASR::Assignment_t>(xx) && !new_target) {
                    // If we already used a temp var for return don't use it here
                    if (!use_temp_var_for_return) {
                        target = create_temporary_variable_for_array(al, target, current_scope, "_subroutine_from_function_");
                    }
                    value_and_target_allocatable_array = true;
                }
                // Make sure to deallocate the temporary that will hold the return of function.
                Vec<ASR::expr_t*> to_be_deallocated;
                to_be_deallocated.reserve(al, 1);
                to_be_deallocated.push_back(al, target);
                pass_result.push_back(al, ASRUtils::STMT(
                    ASR::make_ImplicitDeallocate_t(al, target->base.loc,
                    to_be_deallocated.p, to_be_deallocated.size())));
            }
            if (!use_temp_var_for_return &&
                    ASR::is_a<ASR::Assignment_t>(xx) &&
                    ASR::down_cast<ASR::Assignment_t>(&xx)->m_realloc_lhs &&
                    ASRUtils::is_allocatable(target) &&
                    ASRUtils::is_array(ASRUtils::expr_type(target)) &&
                    !ASRUtils::is_allocatable(value)) {
                insert_allocate_stmt_for_array(al, target, value, &pass_result,
                    nullptr, true);
            }
            ASR::call_arg_t result_arg;
            prepare_allocatable_character_result(al, target, value, pass_result);
            result_arg.loc = target->base.loc;
            result_arg.m_value = target;
            s_args.push_back(al, result_arg);
            // A new target, which the assignment only defines, is not
            // finalized (F2018 7.5.6.3). Returned into it, the result is the
            // new object, such as the result of a thunk (nested_vars.cpp),
            // which its caller finalizes.
            if (replacer.is_call_with_finalizable_result(fc) &&
                    !(new_target && target == ASR::down_cast<ASR::Assignment_t>(
                        &xx)->m_target)) {
                finalize_result_argument(al, target, current_scope,
                    pass_result);
            }
            ASR::stmt_t* subrout_call = ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(al, loc,
                fc->m_name, fc->m_original_name, s_args.p, s_args.size(), fc->m_dt, nullptr, false, current_scope, std::nullopt, true));
            pass_result.push_back(al, subrout_call);

            if (value_and_target_allocatable_array || use_temp_var_for_return) {
                if (ASR::is_a<ASR::Assignment_t>(xx)) {
                    ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(&xx);
                    assignment->m_value = target;

                    if (value_and_target_allocatable_array) {
                        // We are using a temporary so make this assignment a move assignment.
                        // We also set m_realloc_lhs to signal the LLVM backend that the
                        // destination's lower bounds must be reset to 1 (intrinsic-assignment
                        // semantics for an allocatable LHS receiving a function result).
                        assignment->m_move_allocation = true;
                        assignment->m_realloc_lhs = true;
                    }
                } else {
                    ASR::Associate_t* associate = ASR::down_cast<ASR::Associate_t>(&xx);
                    associate->m_value = target;
                }

                remove_original_statement = false;
                // An allocatable scalar structure temporary holds the result
                // only for the assignment: it is deallocated after it, which
                // finalizes the result (F2018 7.5.6.3 p5).
                ASR::ttype_t* temp_type = ASRUtils::expr_type(target);
                bool deallocate_result_temporary =
                    allocatable_result_to_non_allocatable ||
                    (ASR::is_a<ASR::Assignment_t>(xx) &&
                     ASRUtils::is_allocatable(temp_type) &&
                     !ASRUtils::is_array(temp_type) &&
                     ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(temp_type)));
                if (deallocate_result_temporary) {
                    ASR::expr_t* variable = ASR::is_a<ASR::Assignment_t>(xx)
                        ? ASR::down_cast<ASR::Assignment_t>(&xx)->m_target : nullptr;
                    if (!allocatable_result_to_non_allocatable && variable != nullptr &&
                            ASRUtils::is_allocatable(ASRUtils::expr_type(variable))) {
                        // A result that the function left unallocated leaves
                        // the variable unallocated, as it does when it is
                        // returned into the variable itself.
                        Vec<ASR::expr_t*> allocated_args;
                        allocated_args.reserve(al, 1);
                        allocated_args.push_back(al, target);
                        ASR::expr_t* is_allocated = ASRUtils::EXPR(
                            ASR::make_IntrinsicImpureFunction_t(al, target->base.loc,
                            static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                            allocated_args.p, allocated_args.n, 0,
                            ASRUtils::TYPE(ASR::make_Logical_t(al, target->base.loc, 4)),
                            nullptr));
                        Vec<ASR::expr_t*> variable_args;
                        variable_args.reserve(al, 1);
                        variable_args.push_back(al, variable);
                        ASRUtils::ASRBuilder b(al, loc);
                        std::vector<ASR::stmt_t*> copy_stmts;
                        ASR::ttype_t* variable_type = ASRUtils::expr_type(variable);
                        if (new_target && !ASRUtils::is_array(variable_type) &&
                                !ASRUtils::is_class_type(
                                    ASRUtils::extract_type(variable_type))) {
                            // The assignment of a new target does not
                            // allocate it, and array_struct_temporary leaves
                            // it to be allocated for the copy.
                            Vec<ASR::expr_t*> target_args;
                            target_args.reserve(al, 1);
                            target_args.push_back(al, variable);
                            ASR::expr_t* is_target_allocated = ASRUtils::EXPR(
                                ASR::make_IntrinsicImpureFunction_t(al, variable->base.loc,
                                static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                                target_args.p, target_args.n, 0,
                                ASRUtils::TYPE(ASR::make_Logical_t(al, variable->base.loc, 4)),
                                nullptr));
                            copy_stmts.push_back(b.If(b.Not(is_target_allocated),
                                {allocate_struct_expr(al, variable)}, {}));
                        }
                        copy_stmts.push_back(&xx);
                        pass_result.push_back(al, b.If(is_allocated, copy_stmts,
                            {ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(al,
                                variable->base.loc, variable_args.p, variable_args.n))}));
                    } else {
                        pass_result.push_back(al, &xx);
                    }
                    Vec<ASR::expr_t*> to_be_deallocated;
                    to_be_deallocated.reserve(al, 1);
                    to_be_deallocated.push_back(al, target);
                    pass_result.push_back(al, ASRUtils::STMT(
                        ASR::make_ImplicitDeallocate_t(al, target->base.loc,
                        to_be_deallocated.p, to_be_deallocated.size())));
                    remove_original_statement = true;
                }
            } else {
                remove_original_statement = true;
            }
            return true;
        }

        // A BLOCK construct's body is transformed while the enclosing
        // procedure's symbol table is walked, which is before any statement of
        // the enclosing body. Without this an association written inside the
        // block would be visible to the statements above it.
        void visit_Block(const ASR::Block_t &x) {
            std::unordered_map<ASR::symbol_t*, ASR::symbol_t*> saved =
                pointer_base_;
            ASR::CallReplacerOnExpressionsVisitor \
            <ReplaceFunctionCallWithSubroutineCallVisitor>::visit_Block(x);
            pointer_base_ = saved;
        }

        void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
            std::unordered_map<ASR::symbol_t*, ASR::symbol_t*> saved =
                pointer_base_;
            ASR::CallReplacerOnExpressionsVisitor \
            <ReplaceFunctionCallWithSubroutineCallVisitor>::visit_AssociateBlock(x);
            pointer_base_ = saved;
        }

        // Pointer associations do not carry from one procedure to the next,
        // and a module variable is the same symbol in every procedure that
        // uses it, so the map starts empty for each of them. This drops the
        // associations a callee makes, which the pass cannot see anyway: it
        // trades a detection that depended on the order the symbol table
        // happened to be walked in for one that is the same every time.
        void visit_Function(const ASR::Function_t &x) {
            pointer_base_.clear();
            ASR::CallReplacerOnExpressionsVisitor \
            <ReplaceFunctionCallWithSubroutineCallVisitor>::visit_Function(x);
            pointer_base_.clear();
        }

        void visit_Program(const ASR::Program_t &x) {
            pointer_base_.clear();
            ASR::CallReplacerOnExpressionsVisitor \
            <ReplaceFunctionCallWithSubroutineCallVisitor>::visit_Program(x);
            pointer_base_.clear();
        }

        void visit_Assignment(const ASR::Assignment_t &x) {
            if (x.m_overloaded) {
                // User-defined assignment(=): both target and value are
                // already arguments of x.m_overloaded.  Visit only
                // x.m_overloaded so that any FunctionCall nodes in its
                // arguments (e.g. returning an allocatable string, struct,
                // or array) are converted to SubroutineCall + temp var once,
                // rather than being duplicated by also visiting x.m_value
                // and x.m_target.  Then emit the overloaded call and drop
                // the Assignment.
                this->visit_stmt(*x.m_overloaded);
                if (!remove_original_statement) {
                    pass_result.push_back(al, x.m_overloaded);
                }
                remove_original_statement = true;
                return;
            }
            if(is_function_call_returning_aggregate_type(x.m_value)) {
                ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
                if (subroutine_call_from_function(x.base.base.loc, (ASR::stmt_t &)xx)) {
                    return;
                }
            }
            ASR::CallReplacerOnExpressionsVisitor \
            <ReplaceFunctionCallWithSubroutineCallVisitor>::visit_Assignment(x);
        }

        void visit_Associate(const ASR::Associate_t &x) {
            record_pointer_association(x.m_target, x.m_value);
            ASR::ttype_t* t = ASRUtils::extract_type(ASRUtils::expr_type(x.m_target));
            if(is_function_call_returning_aggregate_type(x.m_value) && ASR::is_a<ASR::StructType_t>(*t)) {
                ASR::Associate_t& xx = const_cast<ASR::Associate_t&>(x);
                if (subroutine_call_from_function(x.base.base.loc, (ASR::stmt_t &)xx)) {
                    return;
                }
            }
            ASR::CallReplacerOnExpressionsVisitor \
            <ReplaceFunctionCallWithSubroutineCallVisitor>::visit_Associate(x);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            ASR::SubroutineCall_t& xx = const_cast<ASR::SubroutineCall_t&>(x);
            std::vector<ASR::expr_t*> original_args;
            original_args.reserve(xx.n_args);
            for (size_t i = 0; i < xx.n_args; i++) {
                original_args.push_back(xx.m_args[i].m_value);
                this->visit_call_arg(xx.m_args[i]);
            }
            ASR::expr_t* dt = xx.m_dt;
            for (size_t i = 0; i < xx.n_args; i++) {
                xx.m_dt = passed_object_dispatch(xx.m_dt, original_args[i],
                    xx.m_args[i].m_value);
            }
            if (xx.m_dt && xx.m_dt == dt) {
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = &(xx.m_dt);
                this->call_replacer();
                current_expr = current_expr_copy;
                if (xx.m_dt && visit_expr_after_replacement) {
                    this->visit_expr(*xx.m_dt);
                }
            }
        }

    /**
     * In case `x.test` expression needs temporaries
     *
     * FROM :
     *      do while(ff(flag) == "Hello")
     *       ...
     *      END DO
     * TO :
     *     DO while (.true.)
     *      temp1 = ff(flag)
     *      if (.not. (temp1 == "Hello")) exit
     *      ...
     *     END DO
     */
    void visit_WhileLoop(const ASR::WhileLoop_t &x){
        Vec<ASR::stmt_t*> pass_result_TMP; // Move pass_result
        pass_result_TMP.p   = pass_result.p;
        pass_result_TMP.n   = pass_result.n;
        pass_result_TMP.max = pass_result.max;

        pass_result.reserve(al, 0); // Reset
        visit_expr(*x.m_test);
        if (!pass_result.empty()){ // Temps Created!
            ASRUtils::ASRBuilder builder(al, x.base.base.loc);
            pass_result.push_back(al, builder.If(builder.Not(x.m_test), {builder.Exit()}, {}));
            for(size_t i = 0; i< x.n_body; i++){
                pass_result.push_back(al, x.m_body[i]);
            }
            const_cast<ASR::WhileLoop_t&>(x).m_body = pass_result.p; 
            const_cast<ASR::WhileLoop_t&>(x).n_body = pass_result.n;
            const_cast<ASR::WhileLoop_t&>(x).m_test = builder.logical_true();
        }
        // Move back
        pass_result.p   = pass_result_TMP.p;
        pass_result.n   = pass_result_TMP.n;
        pass_result.max = pass_result_TMP.max;
        CallReplacerOnExpressionsVisitor::visit_WhileLoop(x);      
    }
};

void pass_create_subroutine_from_function(Allocator &al, ASR::TranslationUnit_t &unit,
                                          const LCompilers::PassOptions& /*pass_options*/) {
    std::unordered_map<ASR::Function_t*, ASR::ttype_t*> Function__TO__ReturnType_MAP;
    CreateFunctionFromSubroutine v(al,Function__TO__ReturnType_MAP);
    v.visit_TranslationUnit(unit);
    UpdateFunctionPointerCastTypes c(al, Function__TO__ReturnType_MAP);
    c.visit_TranslationUnit(unit);
    ReplaceFunctionCallWithSubroutineCallVisitor u(al, Function__TO__ReturnType_MAP);
    u.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor w(al);
    w.visit_TranslationUnit(unit);
}


} // namespace LCompilers
