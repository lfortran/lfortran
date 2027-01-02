#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_builder.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/replace_function_call_in_declaration.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/update_array_dim_intrinsic_calls.h>
#include <libasr/pickle.h>

namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

/*

This ASR pass replaces function calls in declarations with a new function call.
The function `pass_replace_function_call_in_declaration` transforms the ASR tree inplace.

Converts:

pure function diag_rsp_mat(A) result(res)
real, intent(in) :: A(:,:)
real :: res(minval(shape(A)))

res = 123.71_4
end function diag_rsp_mat

To:

pure integer function __lcompilers_created_helper_function_(A) result(r)
real, intent(in) :: A(:,:)
r = minval(shape(A))
end function __lcompilers_created_helper_function_

pure function diag_rsp_mat(A) result(res)
real, intent(in) :: A(:,:)
real :: res(__lcompilers_created_helper_function_(A))

res = 123.71_4
end function diag_rsp_mat

*/

/*
    The pass is necessary for passes:
        array_struct_temporary + subroutine_from_function
*/

static bool is_interface_scope(SymbolTable* scope) {
    if (!scope || !scope->asr_owner || !ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
        return false;
    }
    ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
    return ASR::is_a<ASR::Function_t>(*sym) &&
        ASRUtils::get_FunctionType(*ASR::down_cast<ASR::Function_t>(sym))->m_deftype !=
            ASR::deftypeType::Implementation;
}

class ReplaceFunctionCall : public ASR::BaseExprReplacer<ReplaceFunctionCall>
{
private :
    /*
        *Used to iterate over the functionCall node (function call in declaration)
        to get the externalSymbols, so we can duplicate them again in the new helper function

        * e.g. : `character(foo_ret_int(foo_ret_char())) :: str`
        assume `foo_ret_char` is an externalSymbol in the current function, moving the call into
        the helper function requires creating an externalSymbol node tailored for the new helper function scope.
    */ 
    class getFunctionCalls : public ASR::BaseWalkVisitor<getFunctionCalls>{
        std::vector<ASR::FunctionCall_t*> &collected_calls;
        std::vector<ASR::StructInstanceMember_t*> &collected_struct_members;
        public :

        getFunctionCalls(
            std::vector<ASR::FunctionCall_t*> &v,
            std::vector<ASR::StructInstanceMember_t*> &sm)
            : collected_calls(v), collected_struct_members(sm) {}

        void visit_expr(const ASR::expr_t &x){
            if(x.type == ASR::FunctionCall){
                collected_calls.push_back(ASR::down_cast<ASR::FunctionCall_t>(&x));
            } else if(x.type == ASR::StructInstanceMember){
                collected_struct_members.push_back(ASR::down_cast<ASR::StructInstanceMember_t>(&x));
            }
            ASR::BaseVisitor<getFunctionCalls>::visit_expr(x);
        }
    };

    static bool symbol_in_scope(SymbolTable* scope, ASR::symbol_t* sym) {
        SymbolTable* sym_parent = ASRUtils::symbol_parent_symtab(sym);
        for (SymbolTable* s = scope; s != nullptr; s = s->parent) {
            if (s == sym_parent) {
                return true;
            }
        }
        return false;
    }

    ASR::symbol_t* import_symbol_into_helper(ASR::symbol_t* sym) {
        if (sym == nullptr) return nullptr;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
            ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
            ASR::symbol_t* existing = new_function_scope->get_symbol(ext->m_name);
            if (existing &&
                    ASRUtils::symbol_get_past_external(existing) ==
                    ASRUtils::symbol_get_past_external(sym)) {
                return existing;
            }
            std::string local_name = existing
                ? new_function_scope->get_unique_name(ext->m_name, false)
                : std::string(ext->m_name);
            ASRUtils::SymbolDuplicator sym_duplicator_instance(al);
            ASR::symbol_t* ext_sym =
                sym_duplicator_instance.duplicate_ExternalSymbol(ext, new_function_scope);
            ASR::down_cast<ASR::ExternalSymbol_t>(ext_sym)->m_name = s2c(al, local_name);
            new_function_scope->add_symbol(local_name, ext_sym);
            return ext_sym;
        }
        if (!symbol_in_scope(new_function_scope, sym)) {
            ASR::symbol_t* owner = ASRUtils::get_asr_owner(sym);
            if (owner != nullptr && ASR::is_a<ASR::Module_t>(*owner)) {
                ASR::Module_t* mod = ASR::down_cast<ASR::Module_t>(owner);
                char* orig_name = ASRUtils::symbol_name(sym);
                ASR::symbol_t* existing = new_function_scope->get_symbol(orig_name);
                if (existing &&
                        ASRUtils::symbol_get_past_external(existing) == sym) {
                    return existing;
                }
                std::string local_name = existing
                    ? new_function_scope->get_unique_name(orig_name, false)
                    : std::string(orig_name);
                ASR::symbol_t* ext_sym = ASR::down_cast<ASR::symbol_t>(
                    ASR::make_ExternalSymbol_t(al, sym->base.loc,
                        new_function_scope, s2c(al, local_name),
                        sym, mod->m_name, nullptr, 0,
                        orig_name, ASR::accessType::Private));
                new_function_scope->add_symbol(local_name, ext_sym);
                return ext_sym;
            }
        }
        return sym;
    }

    void collect_and_create_new_externalSymbols(ASR::expr_t* expr){
        LCOMPILERS_ASSERT(new_function_scope && expr);
        std::vector<ASR::FunctionCall_t*> calls;
        std::vector<ASR::StructInstanceMember_t*> struct_members;
        getFunctionCalls collector(calls, struct_members);
        collector.visit_expr(*expr);
        for(ASR::FunctionCall_t* func_call : calls){
            ASR::symbol_t* old_name = func_call->m_name;
            ASR::symbol_t* new_name = import_symbol_into_helper(old_name);
            func_call->m_name = new_name;
            if (func_call->m_original_name == old_name) {
                func_call->m_original_name = new_name;
            } else if (func_call->m_original_name != nullptr) {
                func_call->m_original_name =
                    import_symbol_into_helper(func_call->m_original_name);
            }
        }
        for (ASR::StructInstanceMember_t* member : struct_members) {
            if (member->m_m != nullptr && ASR::is_a<ASR::ExternalSymbol_t>(*member->m_m) &&
                    !symbol_in_scope(new_function_scope, member->m_m)) {
                member->m_m = import_symbol_into_helper(member->m_m);
            }
        }
    }
    
public:
    Allocator& al;
    SymbolTable* new_function_scope = nullptr;
    std::map<ASR::symbol_t*, ASR::symbol_t*> helper_arguments;
    std::map<uint32_t, ASR::expr_t*> helper_param_arguments;
    bool use_function_type_params = false;
    SymbolTable* &current_scope; // Dependency -- Passed by visitor -- Avoids maintaining 2 separate variables
    ASR::expr_t* assignment_value = nullptr;
    ASR::expr_t* call_for_return_var = nullptr;
    Vec<ASR::expr_t*>* newargsp = nullptr;
    ASR::TranslationUnit_t &tt;
    // Where the helper functions are created when the procedure whose type
    // is rewritten is not in this translation unit, see
    // rewrite_enclosing_unit_signatures. Null: in the global scope of the
    // procedure.
    SymbolTable* helper_scope = nullptr;
    // Fallback scope when a hoisted expression references a locally-visible
    // symbol. For a procedure's FunctionType this must be the enclosing scope
    // (`current_scope->parent`) so callers can see the helper; for local
    // declarations it defaults to `current_scope`.
    SymbolTable* local_helper_scope = nullptr;

    struct ArgInfo {
        int arg_number;
        ASR::ttype_t* arg_type;
        ASR::expr_t* arg_expr;
        ASR::expr_t* arg_param;
    };

    ReplaceFunctionCall(Allocator &al_, ASR::TranslationUnit_t& tt, SymbolTable* &current_scope_visitor_ref) 
    : al(al_),  current_scope(current_scope_visitor_ref), tt(tt) {}

    void replace_FunctionType(ASR::FunctionType_t* x) {
        if (newargsp != nullptr) {
            return;
        }
        BaseExprReplacer<ReplaceFunctionCall>::replace_FunctionType(x);
    }

    void replace_Var(ASR::Var_t* x) {
        if ( newargsp == nullptr) {
            return ;
        }
        if ( new_function_scope == nullptr ) {
            return ;
        }
        if (ASRUtils::symbol_parent_symtab(x->m_v) == new_function_scope) {
            return;
        }
        auto helper_argument = helper_arguments.find(x->m_v);
        ASR::symbol_t* new_sym = helper_argument != helper_arguments.end()
            ? helper_argument->second
            : new_function_scope->get_symbol(ASRUtils::symbol_name(x->m_v));
        if (new_sym) {
            *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc, new_sym));
        }
    }

    /*
        Adds the argument of a helper function through which the helper reads
        the variable `sym` of the helped scope. Different variables, e.g. two
        host- or use-associated ones whose names clash in the helper, always
        get different arguments; `helper_arguments` maps each variable to its
        argument for replace_Var.
    */
    ASR::symbol_t* add_helper_argument(ASR::symbol_t* sym, SymbolTable* new_scope,
            ASRUtils::SymbolDuplicator &sd, ASR::ttype_t* override_type = nullptr) {
        ASR::symbol_t* original = ASRUtils::symbol_get_past_external(sym);
        ASR::symbol_t* new_sym = nullptr;
        if (ASR::is_a<ASR::Variable_t>(*original)) {
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(original);
            new_sym = sd.duplicate_Variable(v, new_scope);
            LCOMPILERS_ASSERT(new_sym)
            ASR::Variable_t* temp_var = ASR::down_cast<ASR::Variable_t>(new_sym);
            if (temp_var->m_type_declaration != nullptr) {
                temp_var->m_type_declaration = import_symbol_into_helper(
                    temp_var->m_type_declaration);
            }
            ASR::ttype_t* arg_type = ASRUtils::duplicate_type(al,
                override_type ? override_type : v->m_type);
            std::string name = new_scope->get_symbol(v->m_name)
                ? new_scope->get_unique_name(std::string(v->m_name), false)
                : std::string(v->m_name);
            if (temp_var->m_intent == ASR::intentType::Local) {
                new_sym = ASR::down_cast<ASR::symbol_t>(
                    ASRUtils::make_Variable_t_util(al, new_sym->base.loc, temp_var->m_parent_symtab,
                    s2c(al, name), temp_var->m_dependencies, temp_var->n_dependencies, ASR::intentType::In,
                    nullptr, nullptr, ASR::storage_typeType::Default, arg_type,
                    temp_var->m_type_declaration, temp_var->m_abi, temp_var->m_access,
                    ASR::presenceType::Required, temp_var->m_value_attr, temp_var->m_target_attr));
            } else {
                temp_var->m_name = s2c(al, name);
                temp_var->m_type = arg_type;
            }
            new_scope->add_symbol(name, new_sym);
        } else {
            sd.duplicate_symbol(original, new_scope);
            new_sym = new_scope->get_symbol(ASRUtils::symbol_name(original));
        }
        helper_arguments[sym] = new_sym;
        return new_sym;
    }

    void remap_type_exprs(ASR::ttype_t* type, Vec<ASR::expr_t*>& new_args) {
        if (!type) return;
        type = ASRUtils::type_get_past_allocatable_pointer(type);
        if (ASR::is_a<ASR::Array_t>(*type)) {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(type);
            if (arr->m_physical_type != ASR::array_physical_typeType::AssumedRankArray) {
                for (size_t i = 0; i < arr->n_dims; i++) {
                    if (arr->m_dims[i].m_start) {
                        collect_and_create_new_externalSymbols(arr->m_dims[i].m_start);
                        replace_FunctionParam_with_FunctionArgs(arr->m_dims[i].m_start, new_args);
                    }
                    if (arr->m_dims[i].m_length) {
                        collect_and_create_new_externalSymbols(arr->m_dims[i].m_length);
                        replace_FunctionParam_with_FunctionArgs(arr->m_dims[i].m_length, new_args);
                    }
                }
            }
            remap_type_exprs(arr->m_type, new_args);
        } else if (ASR::is_a<ASR::String_t>(*type)) {
            ASR::String_t* str = ASR::down_cast<ASR::String_t>(type);
            if (str->m_len) {
                collect_and_create_new_externalSymbols(str->m_len);
                replace_FunctionParam_with_FunctionArgs(str->m_len, new_args);
            }
        }
    }

    void remap_helper_argument_types(Vec<ASR::expr_t*>& new_args) {
        for (size_t i = 0; i < new_args.size(); i++) {
            if (!ASR::is_a<ASR::Var_t>(*new_args[i])) continue;
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(new_args[i])->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            remap_type_exprs(v->m_type, new_args);
            SetChar dependencies; dependencies.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, dependencies, v->m_type,
                v->m_symbolic_value, v->m_value, v->m_name);
            v->m_dependencies = dependencies.p;
            v->n_dependencies = dependencies.size();
        }
    }

    // TODO : This replacer should be in a dedicated replacer class, rather than implementing it in the same current replacer. 
    void replace_FunctionParam(ASR::FunctionParam_t* x) {
        if( newargsp == nullptr ) return ; // If not preparing the helper function -- RETURN.

        auto param_it = helper_param_arguments.find(x->m_param_number);
        if (param_it != helper_param_arguments.end()) {
            *current_expr = param_it->second;
            return;
        }

        // FunctionParam in new helper function could be pointing to the wrong arguments.
        // It'll be pointing to arguments indices in helped-function scope while the helper function has new-different indices arrangement. 
        // We'll depend on the fact that variables' names in both HELPER function and the HELPED function are the exact same
        // So we can pick the correct argument.
        LCOMPILERS_ASSERT(current_scope && current_scope->asr_owner)
        ASR::Function_t* func = ASR::down_cast2<ASR::Function_t>(current_scope->asr_owner);
        ASR::Variable_t* v = ASRUtils::EXPR2VAR(func->m_args[x->m_param_number]);
        char* const name_in_helped_func = v->m_name;

        // Match on Symbol name -- Use argument from `newargsp` -- replace current
        for(size_t i = 0; i < newargsp->n; i++) {
            char* const name_in_helper_func = ASRUtils::symbol_name(down_cast<ASR::Var_t>((*newargsp)[i])->m_v);
            if( std::strcmp(name_in_helper_func, name_in_helped_func) == 0 ){
                *current_expr = newargsp->p[i];
                return;
            }
        }
        // If everthing was fine, Function would've returned earlier -- Now it's not so raise ERROR.
        throw LCompilersException("Argument Not Found -- FuncParam Points to an argument that is likely not in the current scope");
    }

    void replace_ImpliedDoLoop(ASR::ImpliedDoLoop_t* x) {
        if (newargsp == nullptr || new_function_scope == nullptr) {
            return BaseExprReplacer<ReplaceFunctionCall>::replace_ImpliedDoLoop(x);
        }
        // The implied-do bounds are outside the scope of the ac-do-variable.
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = &(x->m_start);
        replace_expr(x->m_start);
        current_expr = &(x->m_end);
        replace_expr(x->m_end);
        if (x->m_increment) {
            current_expr = &(x->m_increment);
            replace_expr(x->m_increment);
        }

        // The ac-do-variable has scope local to the implied-do loop, so create
        // a fresh local variable in the helper function and shadow any outer
        // mapping while rewriting the loop's values.
        ASR::symbol_t* old_var_sym = ASR::is_a<ASR::Var_t>(*x->m_var)
            ? ASR::down_cast<ASR::Var_t>(x->m_var)->m_v : nullptr;
        bool is_param_var = ASR::is_a<ASR::FunctionParam_t>(*x->m_var);
        uint32_t old_param_num = is_param_var
            ? ASR::down_cast<ASR::FunctionParam_t>(x->m_var)->m_param_number : 0;

        bool had_prev_sym = false;
        ASR::symbol_t* prev_sym = nullptr;
        bool had_prev_param = false;
        ASR::expr_t* prev_param = nullptr;

        if (old_var_sym != nullptr || is_param_var) {
            ASR::ttype_t* var_type = ASRUtils::duplicate_type(al,
                ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(x->m_var)));
            std::string base_name = old_var_sym
                ? std::string(ASRUtils::symbol_name(old_var_sym))
                : "param_" + std::to_string(old_param_num);
            std::string local_name = new_function_scope->get_unique_name(
                "__libasr_implied_do_" + base_name, false);
            ASRUtils::ASRBuilder b(al, x->m_var->base.loc);
            ASR::expr_t* new_var = b.Variable(new_function_scope, local_name,
                var_type, ASR::intentType::Local);
            ASR::symbol_t* new_var_sym = ASR::down_cast<ASR::Var_t>(new_var)->m_v;
            x->m_var = new_var;
            if (old_var_sym != nullptr) {
                auto it = helper_arguments.find(old_var_sym);
                if (it != helper_arguments.end()) {
                    had_prev_sym = true;
                    prev_sym = it->second;
                }
                helper_arguments[old_var_sym] = new_var_sym;
            } else {
                auto it = helper_param_arguments.find(old_param_num);
                if (it != helper_param_arguments.end()) {
                    had_prev_param = true;
                    prev_param = it->second;
                }
                helper_param_arguments[old_param_num] = new_var;
            }
        }

        for (size_t i = 0; i < x->n_values; i++) {
            current_expr = &(x->m_values[i]);
            replace_expr(x->m_values[i]);
        }
        if (x->m_value) {
            current_expr = &(x->m_value);
            replace_expr(x->m_value);
        }

        if (old_var_sym != nullptr) {
            if (had_prev_sym) {
                helper_arguments[old_var_sym] = prev_sym;
            } else {
                helper_arguments.erase(old_var_sym);
            }
        } else if (is_param_var) {
            if (had_prev_param) {
                helper_param_arguments[old_param_num] = prev_param;
            } else {
                helper_param_arguments.erase(old_param_num);
            }
        }
        current_expr = current_expr_copy;
    }

    void replace_FunctionParam_with_FunctionArgs(ASR::expr_t*& value, Vec<ASR::expr_t*>& new_args) {
        if( !value ) {
            return ;
        }
        newargsp = &new_args;
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = &value;
        replace_expr(value);
        current_expr = current_expr_copy;
        newargsp = nullptr;
    }

    class get_arg_indices_used 
    : public ASR::BaseWalkVisitor<get_arg_indices_used>{
    private:
        get_arg_indices_used() = default;

        bool exists_in_arginfo(int arg_number, std::vector<ArgInfo>& indices) {
            for (auto info: indices) {
                if (ASR::is_a<ASR::FunctionParam_t>(*info.arg_param) &&
                        info.arg_number == arg_number) return true;
            }
            return false;
        }
        std::vector<ArgInfo> indices {};
        std::set<ASR::symbol_t*> visited_vars {};
        std::set<uint32_t> visited_params {};
        std::vector<ASR::symbol_t*> ac_do_variables {};
        std::vector<uint32_t> ac_do_params {};
        SymbolTable *current_scope {nullptr};
        bool use_function_type_params {false};
    public : 

        void visit_Function(const ASR::Function_t &x){(void)x;throw LCompilersException("Not expected to visit");}
        void visit_Program(const ASR::Program_t &x)  {(void)x;throw LCompilersException("Not expected to visit");}
        void visit_Module(const ASR::Module_t &x)    {(void)x;throw LCompilersException("Not expected to visit");}
        void visit_FunctionType(const ASR::FunctionType_t &x) { (void)x; }
        void visit_FunctionParam(const ASR::FunctionParam_t &x){
            LCOMPILERS_ASSERT(current_scope)
            if (std::find(ac_do_params.begin(), ac_do_params.end(),
                    x.m_param_number) != ac_do_params.end()) {
                return;
            }
            if (!visited_params.insert(x.m_param_number).second) return;
            if (x.m_type) {
                this->visit_ttype(*x.m_type);
            }
            ASR::expr_t* arg_expr = nullptr;
            if (!use_function_type_params) {
                ASR::Function_t* func = ASR::down_cast2<ASR::Function_t>(current_scope->asr_owner);
                arg_expr = func->m_args[x.m_param_number];
            }
            ArgInfo info = {static_cast<int>(x.m_param_number), x.m_type, arg_expr, &const_cast<ASR::expr_t&>((x.base))};
            if (!exists_in_arginfo(checked_integer_cast<int>(x.m_param_number), indices)) {
                indices.push_back(info);
            }
        }
        // A variable is identified by its symbol, not by a position in the
        // current scope: host- and use-associated variables are not in it.
        void visit_Var(const ASR::Var_t& x) {
            LCOMPILERS_ASSERT(current_scope)
            if (std::find(ac_do_variables.begin(), ac_do_variables.end(),
                    x.m_v) != ac_do_variables.end()) {
                return;
            }
            ASR::Var_t* xx = &const_cast<ASR::Var_t&>(x);
            if (!visited_vars.insert(xx->m_v).second) return;
            ASR::ttype_t* var_type = ASRUtils::expr_type(&xx->base);
            if (var_type) {
                this->visit_ttype(*var_type);
            }
            ArgInfo info = {-1, var_type, &xx->base , &xx->base};
            indices.push_back(info);
        }
        void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
            this->visit_expr(*x.m_start);
            this->visit_expr(*x.m_end);
            if (x.m_increment) {
                this->visit_expr(*x.m_increment);
            }
            bool pushed_var = false;
            bool pushed_param = false;
            if (ASR::is_a<ASR::Var_t>(*x.m_var)) {
                ac_do_variables.push_back(ASR::down_cast<ASR::Var_t>(x.m_var)->m_v);
                pushed_var = true;
            } else if (ASR::is_a<ASR::FunctionParam_t>(*x.m_var)) {
                ac_do_params.push_back(ASR::down_cast<ASR::FunctionParam_t>(x.m_var)->m_param_number);
                pushed_param = true;
            }
            for (size_t i = 0; i < x.n_values; i++) {
                this->visit_expr(*x.m_values[i]);
            }
            this->visit_ttype(*x.m_type);
            if (pushed_var) {
                ac_do_variables.pop_back();
            } else if (pushed_param) {
                ac_do_params.pop_back();
            }
        }
        // 
        static std::vector<ArgInfo> get(const ASR::expr_t* arg, SymbolTable* current_scope,
                bool use_function_type_params = false){
            get_arg_indices_used instance {};
            instance.current_scope = current_scope;
            instance.use_function_type_params = use_function_type_params;
            instance.visit_expr(*arg);
            return instance.indices;
        }

    };

    SymbolTable* get_helper_parent(SymbolTable* global_scope, ASR::expr_t* x,
            const std::vector<ArgInfo>& indices, SymbolTable* fallback_scope = nullptr) {
        SymbolTable* local_fallback = local_helper_scope ? local_helper_scope
            : (fallback_scope ? fallback_scope : current_scope);
        if (PassUtils::instantiation_scope_for_expr(global_scope, local_fallback, x) == local_fallback) {
            return local_fallback;
        }
        // FunctionType expressions reference parameters via FunctionParam
        // rather than Var, so check the corresponding argument Vars too (e.g.
        // a parameter whose m_type_declaration is a local derived type).
        for (const auto& arg : indices) {
            if (arg.arg_expr &&
                    PassUtils::instantiation_scope_for_expr(
                        global_scope, local_fallback, arg.arg_expr) == local_fallback) {
                return local_fallback;
            }
        }
        return global_scope;
    }

    void replace_IntrinsicArrayFunction(ASR::IntrinsicArrayFunction_t *x) {
        if( newargsp != nullptr /*Processing FunctionParam*/) {
            return BaseExprReplacer<ReplaceFunctionCall>::replace_IntrinsicArrayFunction(x);
            
        }
        if (!assignment_value) return;

        std::vector<ArgInfo> indices = get_arg_indices_used::get(&x->base, current_scope);

        SymbolTable* global_scope = helper_scope ? helper_scope : current_scope->get_tu_scope();
        SetChar current_function_dependencies; current_function_dependencies.clear(al);
        // The hoisted expression may name a type declared inside a program,
        // which nothing in the global scope can reach and no ExternalSymbol
        // can import, so the helper belongs where that expression stood.
        SymbolTable* helper_parent = get_helper_parent(
            global_scope, ASRUtils::EXPR((ASR::asr_t*)x), indices);
        SymbolTable* new_scope = al.make_new<SymbolTable>(helper_parent);
        SymbolTable* new_function_scope_copy = new_function_scope;
        new_function_scope = new_scope;

        ASRUtils::SymbolDuplicator sd(al);
        ASRUtils::ASRBuilder b(al, x->base.base.loc);
        Vec<ASR::expr_t*> new_args; new_args.reserve(al, indices.size());
        Vec<ASR::call_arg_t> new_call_args; new_call_args.reserve(al, indices.size());
        Vec<ASR::call_arg_t> args_for_return_var; args_for_return_var.reserve(al, indices.size());

        Vec<ASR::stmt_t*> new_body; new_body.reserve(al, 1);
        std::string new_function_name = helper_parent->get_unique_name("__lcompilers_created_helper_function_", false);
        ASR::ttype_t* integer_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x->base.base.loc, 4));
        ASR::expr_t* return_var = b.Variable(new_scope, new_scope->get_unique_name("__lcompilers_return_var_", false), integer_type, ASR::intentType::ReturnVar);

        helper_arguments.clear();
        helper_param_arguments.clear();
        for (auto arg: indices) {
            ASR::expr_t* arg_expr = arg.arg_expr;
            ASR::expr_t* new_var_expr = nullptr;
            if (is_a<ASR::Var_t>(*arg_expr)) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(arg_expr);
                ASR::ttype_t* override_type = ASR::is_a<ASR::FunctionParam_t>(*arg.arg_param)
                    ? arg.arg_type : nullptr;
                ASR::symbol_t* new_sym = add_helper_argument(var->m_v, new_scope, sd, override_type);
                new_var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, var->base.base.loc, new_sym));
                new_args.push_back(al, new_var_expr);
            }
            if (new_var_expr && ASR::is_a<ASR::FunctionParam_t>(*arg.arg_param)) {
                helper_param_arguments[static_cast<uint32_t>(arg.arg_number)] = new_var_expr;
            }
            ASR::call_arg_t new_call_arg; new_call_arg.loc = arg_expr->base.loc; new_call_arg.m_value = arg.arg_param;
            new_call_args.push_back(al, new_call_arg);

            ASR::call_arg_t arg_for_return_var; arg_for_return_var.loc = arg_expr->base.loc; arg_for_return_var.m_value = arg.arg_expr;
            args_for_return_var.push_back(al, arg_for_return_var);
        }

        remap_helper_argument_types(new_args);

        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::expr_t* assignment_value_copy = duplicator.duplicate_expr(assignment_value);
        collect_and_create_new_externalSymbols(assignment_value_copy);
        replace_FunctionParam_with_FunctionArgs(assignment_value_copy, new_args);
        helper_param_arguments.clear();
        new_body.push_back(al, b.Assignment(return_var, assignment_value_copy));
        ASR::asr_t* new_function = ASRUtils::make_Function_t_util(al, x->base.base.loc,
                    new_scope, s2c(al, new_function_name), current_function_dependencies.p, current_function_dependencies.n,
                    new_args.p, new_args.n,
                    new_body.p, new_body.n,
                    return_var,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::deftypeType::Implementation,
                    nullptr, false, false, false, false, false, nullptr, 0,
                    false, false, false);

        ASR::symbol_t* new_function_sym = ASR::down_cast<ASR::symbol_t>(new_function);
        helper_parent->add_or_overwrite_symbol(new_function_name, new_function_sym);

        ASR::expr_t* new_function_call = ASRUtils::EXPR(ASRUtils::make_FunctionCall_t_util(al, x->base.base.loc,
                        new_function_sym,
                        new_function_sym,
                        new_call_args.p, new_call_args.n,
                        integer_type,
                        nullptr,
                        nullptr
                        ));
        *current_expr = new_function_call;

        ASR::expr_t* function_call_for_return_var = ASRUtils::EXPR(ASRUtils::make_FunctionCall_t_util(al, x->base.base.loc,
                        new_function_sym,
                        new_function_sym,
                        args_for_return_var.p, args_for_return_var.n,
                        integer_type,
                        nullptr,
                        nullptr
                        ));
        call_for_return_var = function_call_for_return_var;
        new_function_scope = new_function_scope_copy;
    }

    /*
        *Replaces an expression that calls a function returning a non-scalar
        (array, struct, character) by a call to a new integer helper function
        that evaluates it. Used for the length member of the ASR::String type
        and for the dimensions of a local array.
        * Handles :
        - `ASR::StrLen`
        - `ASR::FunctionCall`
        - Any other integer expression (when not processing FunctionParam)
    */
    void replace_with_helper_function_call(ASR::expr_t *x) {
        if( newargsp != nullptr /*Processing FunctionParam*/) {
            switch(x->type){
                case ASR::StringLen:
                    return BaseExprReplacer<ReplaceFunctionCall>::replace_StringLen(ASR::down_cast<ASR::StringLen_t>(x));
                case ASR::FunctionCall:
                    return BaseExprReplacer<ReplaceFunctionCall>::replace_FunctionCall(ASR::down_cast<ASR::FunctionCall_t>(x));
                default : 
                    throw LCompilersException("Unhandled case");
            }
        }

        if (!assignment_value) return;

        std::vector<ArgInfo> indices = get_arg_indices_used::get(x, current_scope, use_function_type_params);
        SymbolTable* global_scope = helper_scope ? helper_scope : current_scope->get_tu_scope();
        SymbolTable* fallback_scope = current_scope;
        while (is_interface_scope(fallback_scope) && fallback_scope->parent) {
            fallback_scope = fallback_scope->parent;
        }
        SetChar current_function_dependencies; current_function_dependencies.clear(al);
        // The hoisted expression may name a type declared inside a program,
        // which nothing in the global scope can reach and no ExternalSymbol
        // can import, so the helper belongs where that expression stood.
        SymbolTable* helper_parent = get_helper_parent(
            global_scope, ASRUtils::EXPR((ASR::asr_t*)x), indices, fallback_scope);
        SymbolTable* new_scope = al.make_new<SymbolTable>(helper_parent);
        SymbolTable* new_function_scope_copy = new_function_scope;
        new_function_scope = new_scope;

        ASRUtils::SymbolDuplicator sd(al);
        ASRUtils::ASRBuilder b(al, x->base.loc);
        Vec<ASR::expr_t*> new_args; new_args.reserve(al, indices.size());
        Vec<ASR::call_arg_t> new_call_args; new_call_args.reserve(al, indices.size());
        Vec<ASR::call_arg_t> args_for_return_var; args_for_return_var.reserve(al, indices.size());

        Vec<ASR::stmt_t*> new_body; new_body.reserve(al, 1);
        std::string new_function_name = helper_parent->get_unique_name("__lcompilers_created_helper_function_", false);
        // The helper returns the value of the expression, also when that is
        // an allocatable function result.
        ASR::ttype_t* integer_type = ASRUtils::duplicate_type(al,
            ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(assignment_value)));
        ASR::expr_t* return_var = b.Variable(new_scope, new_scope->get_unique_name("__lcompilers_return_var_", false), integer_type, ASR::intentType::ReturnVar);

        helper_arguments.clear();
        helper_param_arguments.clear();
        for (auto arg: indices) {
            ASR::expr_t* arg_expr = arg.arg_expr;
            ASR::expr_t* new_var_expr = nullptr;
            if (arg_expr && is_a<ASR::Var_t>(*arg_expr)) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(arg_expr);
                ASR::ttype_t* override_type = ASR::is_a<ASR::FunctionParam_t>(*arg.arg_param)
                    ? arg.arg_type : nullptr;
                ASR::symbol_t* new_sym = add_helper_argument(var->m_v, new_scope, sd, override_type);
                new_var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, var->base.base.loc, new_sym));
                new_args.push_back(al, new_var_expr);
            } else if (ASR::is_a<ASR::FunctionParam_t>(*arg.arg_param)) {
                std::string arg_name = new_scope->get_unique_name(
                    "__lcompilers_param_" + std::to_string(arg.arg_number), false);
                ASR::ttype_t* param_type = ASRUtils::duplicate_type(al, arg.arg_type);
                new_var_expr = b.Variable(new_scope, arg_name, param_type, ASR::intentType::In);
                new_args.push_back(al, new_var_expr);
            }
            if (new_var_expr && ASR::is_a<ASR::FunctionParam_t>(*arg.arg_param)) {
                helper_param_arguments[static_cast<uint32_t>(arg.arg_number)] = new_var_expr;
            }
            ASR::call_arg_t new_call_arg; new_call_arg.loc = arg.arg_param->base.loc; new_call_arg.m_value = arg.arg_param;
            new_call_args.push_back(al, new_call_arg);

            if (arg_expr) {
                ASR::call_arg_t arg_for_return_var; arg_for_return_var.loc = arg_expr->base.loc; arg_for_return_var.m_value = arg.arg_expr;
                args_for_return_var.push_back(al, arg_for_return_var);
            }
        }

        remap_helper_argument_types(new_args);

        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::expr_t* assignment_value_copy = duplicator.duplicate_expr(assignment_value);
        replace_FunctionParam_with_FunctionArgs(assignment_value_copy, new_args);
        helper_param_arguments.clear();
        
        collect_and_create_new_externalSymbols(assignment_value_copy);
        new_body.push_back(al, b.Assignment(return_var, assignment_value_copy));
        ASR::asr_t* new_function = ASRUtils::make_Function_t_util(al, x->base.loc,
                    new_scope, s2c(al, new_function_name), current_function_dependencies.p, current_function_dependencies.n,
                    new_args.p, new_args.n,
                    new_body.p, new_body.n,
                    return_var,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::deftypeType::Implementation,
                    nullptr, false, false, false, false, false, nullptr, 0,
                    false, false, false);

        ASR::symbol_t* new_function_sym = ASR::down_cast<ASR::symbol_t>(new_function);
        helper_parent->add_or_overwrite_symbol(new_function_name, new_function_sym);

        ASR::expr_t* new_function_call = ASRUtils::EXPR(ASRUtils::make_FunctionCall_t_util(al, x->base.loc,
                        new_function_sym,
                        new_function_sym,
                        new_call_args.p, new_call_args.n,
                        integer_type,
                        nullptr,
                        nullptr
                        ));
        *current_expr = new_function_call;

        if (!use_function_type_params) {
            ASR::expr_t* function_call_for_return_var = ASRUtils::EXPR(ASRUtils::make_FunctionCall_t_util(al, x->base.loc,
                            new_function_sym,
                            new_function_sym,
                            args_for_return_var.p, args_for_return_var.n,
                            integer_type,
                            nullptr,
                            nullptr
                            ));
            call_for_return_var = function_call_for_return_var;
        }
        new_function_scope = new_function_scope_copy;
    }

};

/* ========================= ENTRY ARRAY BOUNDS ===============================*/

/*
    The bounds of an explicit-shape dummy, result or automatic array are specification
    expressions. They are evaluated on entry to the procedure or BLOCK, and a
    later redefinition of a variable they reference does not change them
    (F2018 8.5.8.2, 10.1.11). The type of the array, and every array type
    that semantics copied from it into the body, would otherwise evaluate the
    bound expression again at each use.

    Each nonconstant bound is therefore captured in a new integer local that
    is initialized with the bound on entry, and the array type, as well as
    the types in the body that describe the shape of the array, refer to that
    local instead:

        real :: tmp(n)              integer :: __libasr_extent_tmp_1 = max(0, n)
        n = 7                  ->   real :: tmp(__libasr_extent_tmp_1)
        print *, size(tmp + 1)      ...

    Extents are clamped to max(0, length) (F2018 8.5.8.2). Interface bodies
    keep that expression inline, since they have no entry at which to evaluate
    it. FunctionType keeps the declared bounds; callers and module files must
    not depend on these locals. GPU passes substitute their initializers in
    device copies, but host scopes always keep their entry-fixed bounds.
*/

// Whether two expressions are the same tree. Unlike ASRUtils::expr_equal it
// does not treat unknown node kinds as equal.
static bool same_expr(ASR::expr_t* a, ASR::expr_t* b) {
    if (a == b) return true;
    if (a == nullptr || b == nullptr || a->type != b->type) return false;
    return LCompilers::pickle(a->base) == LCompilers::pickle(b->base);
}

// Replaces every occurrence of a target in an expression by its replacement.
// An enclosing occurrence is replaced before the ones it contains.
class ReplaceSameExpr : public ASR::BaseExprReplacer<ReplaceSameExpr> {
public:
    std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>> replacements;

    void replace_expr(ASR::expr_t* x) {
        if (x == nullptr) return;
        for (auto &r : replacements) {
            if (same_expr(x, r.first)) {
                *current_expr = r.second;
                return;
            }
        }
        ASR::BaseExprReplacer<ReplaceSameExpr>::replace_expr(x);
    }

    void replace_in(ASR::expr_t* &expr) {
        current_expr = &expr;
        replace_expr(expr);
    }
};

struct CapturedArrayBounds {
    // Bounds as declared, and as captured (a Var of the new local for each
    // captured bound, nullptr for a bound that is left alone).
    ASR::dimension_t* declared;
    ASR::dimension_t* captured;
    size_t n_dims;
};

static bool is_constant_bound(ASR::expr_t* bound) {
    return bound == nullptr || ASRUtils::is_value_constant(bound) ||
        ASRUtils::is_value_constant(ASRUtils::expr_value(bound));
}

static bool is_entry_bound(SymbolTable* scope, ASR::expr_t* bound) {
    if (bound == nullptr || !ASR::is_a<ASR::Var_t>(*bound)) return false;
    ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(bound)->m_v;
    if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
    ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
    return v->m_parent_symtab == scope && ASRUtils::is_entry_initialized_local(*v);
}

/*
    Rewrites the array types in the body that were copied from the type of a
    captured array. An expression takes the shape of a captured array if it
    is a reference to it, or if it is an elemental or shape preserving
    operation on such an expression and has the same rank. Only the bounds
    that are the same tree as the declared bound are replaced, so a bound
    evaluated at that point of the body (e.g. of a function result) is kept.
*/
class CapturedArrayTypeRewriter : public ASR::BaseWalkVisitor<CapturedArrayTypeRewriter> {
private:
    Allocator &al;
    std::map<ASR::symbol_t*, CapturedArrayBounds> &captured;
    // For each expression being visited, the captured array whose shape one
    // of its operands has (nullptr if none).
    std::vector<ASR::symbol_t*> operand_shape;

    // The type of an expression that has the shape of its array operands.
    static ASR::ttype_t** shape_preserving_type(ASR::expr_t* x) {
        switch (x->type) {
            case ASR::exprType::ArrayPhysicalCast:
                return &ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_type;
            case ASR::exprType::ArrayBroadcast:
                return &ASR::down_cast<ASR::ArrayBroadcast_t>(x)->m_type;
            case ASR::exprType::Cast:
                return &ASR::down_cast<ASR::Cast_t>(x)->m_type;
            case ASR::exprType::IntegerBinOp:
                return &ASR::down_cast<ASR::IntegerBinOp_t>(x)->m_type;
            case ASR::exprType::UnsignedIntegerBinOp:
                return &ASR::down_cast<ASR::UnsignedIntegerBinOp_t>(x)->m_type;
            case ASR::exprType::RealBinOp:
                return &ASR::down_cast<ASR::RealBinOp_t>(x)->m_type;
            case ASR::exprType::ComplexBinOp:
                return &ASR::down_cast<ASR::ComplexBinOp_t>(x)->m_type;
            case ASR::exprType::LogicalBinOp:
                return &ASR::down_cast<ASR::LogicalBinOp_t>(x)->m_type;
            case ASR::exprType::IntegerCompare:
                return &ASR::down_cast<ASR::IntegerCompare_t>(x)->m_type;
            case ASR::exprType::UnsignedIntegerCompare:
                return &ASR::down_cast<ASR::UnsignedIntegerCompare_t>(x)->m_type;
            case ASR::exprType::RealCompare:
                return &ASR::down_cast<ASR::RealCompare_t>(x)->m_type;
            case ASR::exprType::ComplexCompare:
                return &ASR::down_cast<ASR::ComplexCompare_t>(x)->m_type;
            case ASR::exprType::LogicalCompare:
                return &ASR::down_cast<ASR::LogicalCompare_t>(x)->m_type;
            case ASR::exprType::StringCompare:
                return &ASR::down_cast<ASR::StringCompare_t>(x)->m_type;
            case ASR::exprType::StringConcat:
                return &ASR::down_cast<ASR::StringConcat_t>(x)->m_type;
            case ASR::exprType::IntegerUnaryMinus:
                return &ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_type;
            case ASR::exprType::RealUnaryMinus:
                return &ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_type;
            case ASR::exprType::ComplexUnaryMinus:
                return &ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_type;
            case ASR::exprType::IntegerBitNot:
                return &ASR::down_cast<ASR::IntegerBitNot_t>(x)->m_type;
            case ASR::exprType::LogicalNot:
                return &ASR::down_cast<ASR::LogicalNot_t>(x)->m_type;
            case ASR::exprType::RealCopySign:
                return &ASR::down_cast<ASR::RealCopySign_t>(x)->m_type;
            case ASR::exprType::ComplexRe:
                return &ASR::down_cast<ASR::ComplexRe_t>(x)->m_type;
            case ASR::exprType::ComplexIm:
                return &ASR::down_cast<ASR::ComplexIm_t>(x)->m_type;
            case ASR::exprType::StructInstanceMember:
                return &ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_type;
            case ASR::exprType::IntrinsicElementalFunction:
                return &ASR::down_cast<ASR::IntrinsicElementalFunction_t>(x)->m_type;
            case ASR::exprType::IntrinsicArrayFunction: {
                ASR::IntrinsicArrayFunction_t* f = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x);
                switch (static_cast<ASRUtils::IntrinsicArrayFunctions>(f->m_arr_intrinsic_id)) {
                    case ASRUtils::IntrinsicArrayFunctions::Cshift:
                    case ASRUtils::IntrinsicArrayFunctions::Eoshift:
                        return &f->m_type;
                    default:
                        return nullptr;
                }
            }
            case ASR::exprType::FunctionCall: {
                ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(x);
                ASR::symbol_t* fn = ASRUtils::symbol_get_past_external(call->m_name);
                if (ASR::is_a<ASR::Function_t>(*fn) &&
                        ASRUtils::get_FunctionType(ASR::down_cast<ASR::Function_t>(fn))->m_elemental) {
                    return &call->m_type;
                }
                return nullptr;
            }
            default:
                return nullptr;
        }
    }

    // Replaces the declared bounds of `bounds` in `type` by the captured ones.
    ASR::ttype_t* rewrite_type(ASR::ttype_t* type, const CapturedArrayBounds &bounds) {
        if (!ASR::is_a<ASR::Array_t>(*type)) return nullptr;
        ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(type);
        if (array_t->n_dims != bounds.n_dims) return nullptr;
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, array_t->n_dims);
        bool changed = false;
        for (size_t i = 0; i < array_t->n_dims; i++) {
            ASR::dimension_t dim = array_t->m_dims[i];
            if (bounds.captured[i].m_start && dim.m_start &&
                    same_expr(dim.m_start, bounds.declared[i].m_start)) {
                dim.m_start = bounds.captured[i].m_start;
                changed = true;
            }
            if (bounds.captured[i].m_length && dim.m_length &&
                    same_expr(dim.m_length, bounds.declared[i].m_length)) {
                dim.m_length = bounds.captured[i].m_length;
                changed = true;
            }
            dims.push_back(al, dim);
        }
        if (!changed) return type;
        return ASRUtils::duplicate_type(al, type, &dims, array_t->m_physical_type, true);
    }

    void replace_declared_bounds(ASR::expr_t* &value, const CapturedArrayBounds &bounds) {
        if (value == nullptr || ASRUtils::is_value_constant(value)) return;
        // The value may share nodes with the declared type.
        ASRUtils::ExprStmtDuplicator duplicator(al);
        value = duplicator.duplicate_expr(value);
        ReplaceSameExpr replace;
        for (size_t i = 0; i < bounds.n_dims; i++) {
            if (bounds.captured[i].m_length) {
                replace.replacements.push_back({bounds.declared[i].m_length,
                    bounds.captured[i].m_length});
            }
        }
        for (size_t i = 0; i < bounds.n_dims; i++) {
            if (bounds.captured[i].m_start) {
                replace.replacements.push_back({bounds.declared[i].m_start,
                    bounds.captured[i].m_start});
            }
        }
        replace.replace_in(value);
    }

    ASR::symbol_t* shape_of(ASR::expr_t* x, ASR::symbol_t* operand) {
        if (ASR::is_a<ASR::Var_t>(*x)) {
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x)->m_v;
            return captured.find(sym) != captured.end() ? sym : nullptr;
        }
        if (operand == nullptr) return nullptr;
        // The value of an inquiry about the shape of the array may be given
        // in terms of the declared bounds.
        if (ASR::is_a<ASR::ArraySize_t>(*x)) {
            replace_declared_bounds(ASR::down_cast<ASR::ArraySize_t>(x)->m_value, captured[operand]);
            return nullptr;
        }
        if (ASR::is_a<ASR::ArrayBound_t>(*x)) {
            replace_declared_bounds(ASR::down_cast<ASR::ArrayBound_t>(x)->m_value, captured[operand]);
            return nullptr;
        }
        if (ASR::is_a<ASR::IntrinsicArrayFunction_t>(*x) &&
                ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x)->m_arr_intrinsic_id ==
                    static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape)) {
            replace_declared_bounds(ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x)->m_value,
                captured[operand]);
            // `shape(tmp)`, as used by the broadcast in `tmp = 1`.
            return operand;
        }
        ASR::ttype_t** type = shape_preserving_type(x);
        if (type == nullptr) return nullptr;
        ASR::ttype_t* new_type = rewrite_type(*type, captured[operand]);
        if (new_type == nullptr) return nullptr;
        *type = new_type;
        return operand;
    }

public:
    CapturedArrayTypeRewriter(Allocator &al_,
        std::map<ASR::symbol_t*, CapturedArrayBounds> &captured_)
        : al(al_), captured(captured_) {}

    void visit_expr(const ASR::expr_t &x) {
        operand_shape.push_back(nullptr);
        ASR::BaseWalkVisitor<CapturedArrayTypeRewriter>::visit_expr(x);
        ASR::symbol_t* operand = operand_shape.back();
        operand_shape.pop_back();
        ASR::symbol_t* shape = shape_of(const_cast<ASR::expr_t*>(&x), operand);
        if (shape && !operand_shape.empty() && operand_shape.back() == nullptr) {
            operand_shape.back() = shape;
        }
    }

    void visit_ttype(const ASR::ttype_t &x) {
        // Expressions in a type (e.g. bounds) are not operands of the
        // expression that has the type.
        operand_shape.push_back(nullptr);
        ASR::BaseWalkVisitor<CapturedArrayTypeRewriter>::visit_ttype(x);
        operand_shape.pop_back();
    }

    // The captured array whose shape the expression `x` has (nullptr if none).
    ASR::symbol_t* visit_operand(ASR::expr_t* x) {
        operand_shape.push_back(nullptr);
        visit_expr(*x);
        ASR::symbol_t* shape = operand_shape.back();
        operand_shape.pop_back();
        return shape;
    }

    /*
        An associate name takes the shape of its selector. Its type was
        copied from the type of the selector, so it gets the captured bounds
        as well, and it is itself treated as a captured array from then on:
        a selector of a nested ASSOCIATE, or an expression in the body, may
        have its shape.
    */
    void capture_associate_name(ASR::expr_t* target, ASR::symbol_t* shape) {
        if (shape == nullptr || !ASR::is_a<ASR::Var_t>(*target)) return;
        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(target)->m_v;
        if (!ASR::is_a<ASR::Variable_t>(*sym)) return;
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
        ASR::ttype_t* new_type = rewrite_type(v->m_type, captured[shape]);
        if (new_type) v->m_type = new_type;
        if (captured.find(sym) == captured.end()) {
            captured[sym] = captured[shape];
            added_associate_names = true;
        }
    }

    // Whether `target` is the associate name of an ASSOCIATE whose selector
    // is an expression: semantics declares a nonpointer variable in the
    // AssociateBlock and assigns the value of the selector to it.
    static bool is_expression_associate_name(ASR::expr_t* target) {
        if (!ASR::is_a<ASR::Var_t>(*target)) return false;
        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(target)->m_v;
        if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
        return v->m_parent_symtab->asr_owner &&
            ASR::is_a<ASR::symbol_t>(*v->m_parent_symtab->asr_owner) &&
            ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(
                v->m_parent_symtab->asr_owner)) &&
            !ASRUtils::is_pointer(v->m_type) &&
            !ASRUtils::is_allocatable(v->m_type);
    }

public:
    // Whether an associate name became a captured array during the last
    // walk (see capture_associate_name); another walk then updates the
    // expressions that have its shape.
    bool added_associate_names = false;

    void visit_Associate(const ASR::Associate_t &x) {
        ASR::symbol_t* shape = visit_operand(x.m_value);
        visit_expr(*x.m_target);
        capture_associate_name(x.m_target, shape);
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        if (!is_expression_associate_name(x.m_target)) {
            ASR::BaseWalkVisitor<CapturedArrayTypeRewriter>::visit_Assignment(x);
            return;
        }
        ASR::symbol_t* shape = visit_operand(x.m_value);
        visit_expr(*x.m_target);
        capture_associate_name(x.m_target, shape);
        if (x.m_overloaded) visit_stmt(*x.m_overloaded);
    }
};

/*
    The explicit-shape arrays that an expression references. A Var names a
    Variable directly only in the scope that declares it or a nested one, so
    the bounds of the array name variables visible where the expression is.
*/
class ExplicitShapeArrayCollector : public ASR::BaseWalkVisitor<ExplicitShapeArrayCollector> {
public:
    std::set<ASR::symbol_t*> arrays;
    bool has_function_param_array = false;

    static bool is_explicit_shape_array_type(ASR::ttype_t* type) {
        if (!type || !ASR::is_a<ASR::Array_t>(*type)) return false;
        ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(type);
        if (array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) return false;
        if (array_t->n_dims == 0) return false;
        for (size_t i = 0; i < array_t->n_dims; i++) {
            if (array_t->m_dims[i].m_start == nullptr ||
                    array_t->m_dims[i].m_length == nullptr) return false;
        }
        return true;
    }

    void visit_Var(const ASR::Var_t &x) {
        if (!ASR::is_a<ASR::Variable_t>(*x.m_v)) return;
        ASR::ttype_t* type = ASR::down_cast<ASR::Variable_t>(x.m_v)->m_type;
        if (!is_explicit_shape_array_type(type)) return;
        arrays.insert(x.m_v);
    }

    void visit_FunctionParam(const ASR::FunctionParam_t &x) {
        if (is_explicit_shape_array_type(x.m_type)) {
            has_function_param_array = true;
        }
    }
};

/*
    Rewrites String_t::m_len in statement bodies when visit_String replaced
    a variable's character length expression with a helper function call.
    Expressions such as ArrayItem(out, 1) carry a copy of the element's
    String_t from semantics, which would otherwise retain the unhoisted
    expression (such as an ImpliedDoLoop) in the body.
*/
class RewrittenStringLenRewriter : public ASR::BaseWalkVisitor<RewrittenStringLenRewriter> {
    Allocator &al;
    const std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>> &replacements;
public:
    RewrittenStringLenRewriter(Allocator &al_,
        const std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>> &replacements_)
        : al(al_), replacements(replacements_) {}

    void visit_String(const ASR::String_t &x) {
        if (x.m_len != nullptr) {
            for (const auto &r : replacements) {
                if (same_expr(x.m_len, r.first)) {
                    ASRUtils::ExprStmtDuplicator dup(al);
                    const_cast<ASR::String_t&>(x).m_len = dup.duplicate_expr(r.second);
                    return;
                }
            }
        }
        ASR::BaseWalkVisitor<RewrittenStringLenRewriter>::visit_String(x);
    }
};

/* ================================== VISITOR ==================================*/

class FunctionTypeVisitor : public ASR::CallReplacerOnExpressionsVisitor<FunctionTypeVisitor>
{
private:

    // Check if expression contains any sub-expression that returns a non-scalar (array, struct,character)
    class expr_contains_functionCall_with_Nonscalar_return 
    : public ASR::BaseWalkVisitor<expr_contains_functionCall_with_Nonscalar_return>{
    private :
        expr_contains_functionCall_with_Nonscalar_return() = default;
        bool found = false; // If any sub-expression is of non-scalar return
        bool is_non_scalar(ASR::ttype_t* type){
            // A result returned through an argument, for example any
            // allocatable or polymorphic result. The subroutine_from_function
            // pass would assign it only after the declarations.
            if (PassUtils::is_result_returned_through_argument(type)) {
                return true;
            }
            type = ASRUtils::type_get_past_allocatable_pointer(type);
            return ASRUtils::is_character(*type) || 
            ASRUtils::is_array(type)      ||
            ASRUtils::is_struct(*type);
        }
        // Whether only references to user procedures count.
        bool function_calls_only = false;
        bool is_call_to_function(const ASR::expr_t* expr){
            if (function_calls_only) {
                return ASR::is_a<ASR::FunctionCall_t>(*expr);
            }
            return ASR::is_a<ASR::FunctionCall_t>(*expr) || 
            ASR::is_a<ASR::IntrinsicArrayFunction_t>(*expr) ||
            ASR::is_a<ASR::IntrinsicElementalFunction_t>(*expr);
        }
    public :
        static bool check(const ASR::expr_t* expr, bool function_calls_only = false){
            LCOMPILERS_ASSERT(expr)
            expr_contains_functionCall_with_Nonscalar_return instance {};
            instance.function_calls_only = function_calls_only;
            instance.visit_expr(*expr);
            return instance.found;
        }

        void visit_expr(const ASR::expr_t &b){
            if(
                (is_call_to_function(&b) &&
                is_non_scalar(ASRUtils::expr_type(&b))) ||
                (!function_calls_only && ASR::is_a<ASR::ArraySection_t>(b)) ||
                ASR::is_a<ASR::ImpliedDoLoop_t>(b)
            ){
                found = true;
                return;
            }
            ASR::BaseWalkVisitor<expr_contains_functionCall_with_Nonscalar_return>::visit_expr(b);
        }
    };

public:

    Allocator &al;
    ReplaceFunctionCall replacer;
    SymbolTable* current_scope;
    Vec<ASR::stmt_t*> pass_result;
    ASR::TranslationUnit_t &tt;
    std::map<ASR::symbol_t*, CapturedArrayBounds> captured;
    // Set when only the procedures defined elsewhere that this translation
    // unit uses need their declarations rewritten, see
    // PassUtils::procedures_defined_elsewhere_used.
    const std::set<const ASR::Function_t*>* used_defined_elsewhere = nullptr;
    std::set<ASR::Function_t*> rewritten_signatures;
    std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>> rewritten_string_lens;
    bool in_function_signature = false;



    FunctionTypeVisitor(Allocator &al_, ASR::TranslationUnit_t &tt) : al(al_), replacer(al_, tt, current_scope), tt(tt) {
        current_scope = nullptr;
        pass_result.reserve(al, 1);
    }

    /*
        A specification expression inquires about the bounds of a local
        array, never about its elements (F2018 10.1.11). Before `expr` is
        evaluated in a helper function, the inquiries about an explicit-shape
        array are replaced by the bounds it is declared with, which for an
        automatic array are the locals that capture them on entry. The helper
        is then passed those bounds rather than the array, whose type names
        variables of the scope that declares it.
    */
    void replace_explicit_shape_inquiries(ASR::expr_t* &expr) {
        for (int iter = 0; iter < 16; iter++) {
            ExplicitShapeArrayCollector collector;
            collector.visit_expr(*expr);
            if (collector.arrays.empty() && !collector.has_function_param_array) {
                break;
            }
            if (!replace_declared_array_inquiries(al, expr, collector.arrays,
                    collector.has_function_param_array)) {
                break;
            }
        }
    }

    void call_replacer_(ASR::expr_t* /*value*/) {
        replace_explicit_shape_inquiries(*current_expr);
        replacer.current_expr = current_expr;
        replacer.assignment_value = *current_expr;
        replacer.replace_expr(*current_expr);
        replacer.assignment_value = nullptr;
    }


    /*
        A specification expression of a local array may call a function
        returning a non-scalar, e.g. `real :: tmp(comp(construct(3)))` with
        `construct` returning a derived type. Later passes would evaluate
        such a call as a statement at the start of the body, after the
        array has already been sized. Evaluate the whole bound in a helper
        function instead, so that the bound is self-contained and the
        function result is finalized before the body executes.
    */
    void replace_nonscalar_calls_in_array_bounds(const ASR::Variable_t &x) {
        bool in_interface = is_interface_scope(current_scope);
        if (!in_interface && x.m_intent != ASR::intentType::Local) return;
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(x.m_type);
        if (!ASR::is_a<ASR::Array_t>(*type)) return;
        ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(type);
        bool changed = false;
        for (size_t i = 0; i < array_t->n_dims; i++) {
            ASR::expr_t** bounds[2] = {&array_t->m_dims[i].m_start, &array_t->m_dims[i].m_length};
            for (ASR::expr_t** bound : bounds) {
                // Intrinsic array functions in a bound of a local array are
                // handled by later passes as before; interface bodies have no
                // entry-bound locals so any non-scalar call must be hoisted.
                if (*bound && expr_contains_functionCall_with_Nonscalar_return::check(
                        *bound, !in_interface)) {
                    replace_explicit_shape_inquiries(*bound);
                    replacer.current_expr = bound;
                    replacer.assignment_value = *bound;
                    replacer.replace_with_helper_function_call(*bound);
                    replacer.assignment_value = nullptr;
                    changed = true;
                }
            }
        }
        if (changed) {
            ASR::Variable_t* v = const_cast<ASR::Variable_t*>(&x);
            SetChar dependencies; dependencies.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, dependencies, v->m_type,
                v->m_symbolic_value, v->m_value, v->m_name);
            v->m_dependencies = dependencies.p;
            v->n_dependencies = dependencies.size();
        }
    }

    // Same for the initializer of a local that captures such a bound on entry.
    void replace_nonscalar_calls_in_entry_initializer(const ASR::Variable_t &x) {
        if (!ASRUtils::is_entry_initialized_local(x)) return;
        if (expr_contains_functionCall_with_Nonscalar_return::check(x.m_symbolic_value)) {
            ASR::expr_t** initializer = const_cast<ASR::expr_t**>(&x.m_symbolic_value);
            replace_explicit_shape_inquiries(*initializer);
            replacer.current_expr = initializer;
            replacer.assignment_value = *initializer;
            replacer.replace_with_helper_function_call(*initializer);
            replacer.assignment_value = nullptr;
        }
    }

    ASR::expr_t* create_bound_local(SymbolTable* scope, const ASR::Variable_t &array,
            const char* what, size_t dim, ASR::expr_t* bound) {
        if (is_entry_bound(scope, bound)) return bound;
        std::string name = scope->get_unique_name("__libasr_" +
            std::string(what) + "_" + array.m_name + "_" + std::to_string(dim + 1), false);
        ASR::ttype_t* type = ASRUtils::duplicate_type(al,
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(bound)));
        SetChar dependencies; dependencies.reserve(al, 1);
        ASRUtils::collect_variable_dependencies(al, dependencies, type, bound);
        ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
            al, bound->base.loc, scope, s2c(al, name), dependencies.p, dependencies.size(),
            ASR::intentType::Local, bound, nullptr, ASR::storage_typeType::Default, type,
            nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
        scope->add_symbol(name, sym);
        return ASRUtils::EXPR(ASR::make_Var_t(al, bound->base.loc, sym));
    }

    // Captures the non-constant bounds of explicit-shape arrays declared in
    // `scope` in locals initialized on entry (see CapturedArrayTypeRewriter).
    bool capture_array_bounds(SymbolTable* scope, bool interface = false) {
        bool any_captured = false;
        ASRUtils::ExprStmtDuplicator duplicator(al);
        for (auto &name : ASRUtils::determine_variable_declaration_order(scope)) {
            ASR::symbol_t* sym = scope->get_symbol(name);
            if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            if (!ASR::is_a<ASR::Array_t>(*v->m_type)) continue;
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(v->m_type);
            if (array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) continue;
            bool runtime_shape = false;
            bool entry_shape = true;
            for (size_t i = 0; i < array_t->n_dims; i++) {
                const ASR::dimension_t& dim = array_t->m_dims[i];
                // Inlining can flatten a nested declaration into a scope
                // whose body first defines its bounds (e.g. ASSOCIATE).
                // Replaying this pass must not hoist those reads to entry.
                if (!interface && (ASRUtils::undefined_local_on_entry(dim.m_start, scope) ||
                        ASRUtils::undefined_local_on_entry(dim.m_length, scope))) {
                    entry_shape = false;
                    break;
                }
                runtime_shape = runtime_shape || (dim.m_length != nullptr &&
                    (!is_constant_bound(dim.m_start) || !is_constant_bound(dim.m_length)));
            }
            if (!runtime_shape || !entry_shape) continue;
            Vec<ASR::dimension_t> captured_dims; captured_dims.reserve(al, array_t->n_dims);
            Vec<ASR::dimension_t> new_dims; new_dims.reserve(al, array_t->n_dims);
            bool any_dim_captured = false;
            for (size_t i = 0; i < array_t->n_dims; i++) {
                ASR::dimension_t dim = array_t->m_dims[i];
                ASR::dimension_t captured_dim; captured_dim.loc = dim.loc;
                captured_dim.m_start = nullptr; captured_dim.m_length = nullptr;
                ASR::dimension_t new_dim = dim;
                if (!interface && !is_constant_bound(dim.m_start)) {
                    captured_dim.m_start = create_bound_local(scope, *v, "lbound", i,
                        duplicator.duplicate_expr(dim.m_start));
                    new_dim.m_start = captured_dim.m_start;
                }
                if (!interface && is_entry_bound(scope, dim.m_length)) {
                    // A cumulative or repeated pass must reuse its entry
                    // type, including the result, rather than recapture it.
                    captured_dim.m_length = dim.m_length;
                    new_dim.m_length = dim.m_length;
                } else if (!is_constant_bound(dim.m_length)) {
                    ASR::expr_t* length = duplicator.duplicate_expr(dim.m_length);
                    if (captured_dim.m_start) {
                        // The extent is `ubound - lbound + 1`: evaluate the
                        // lower bound only once.
                        ReplaceSameExpr replace_start;
                        replace_start.replacements.push_back({dim.m_start, captured_dim.m_start});
                        replace_start.replace_in(length);
                    }
                    if (!interface) {
                        PassUtils::FunctionCallFinder finder;
                        finder.visit_expr(*length);
                        if (finder.found) {
                            // Keep MAX intrinsic: a function reference inside
                            // it would otherwise be outlined by a later pass.
                            length = create_bound_local(scope, *v, "length", i, length);
                        }
                    }
                    ASR::expr_t* extent = ASRUtils::Max::create_extent(al, length);
                    captured_dim.m_length = interface || ASRUtils::is_value_constant(extent)
                        ? extent : create_bound_local(scope, *v, "extent", i, extent);
                    new_dim.m_length = captured_dim.m_length;
                }
                captured_dims.push_back(al, captured_dim);
                new_dims.push_back(al, new_dim);
                any_dim_captured = any_dim_captured ||
                    captured_dim.m_start || captured_dim.m_length;
            }
            if (!any_dim_captured) continue;
            v->m_type = ASRUtils::duplicate_type(al, v->m_type, &new_dims,
                array_t->m_physical_type, true);
            SetChar dependencies; dependencies.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, dependencies, v->m_type,
                v->m_symbolic_value, v->m_value, v->m_name);
            v->m_dependencies = dependencies.p;
            v->n_dependencies = dependencies.size();
            captured[sym] = {ASRUtils::duplicate_dimensions(al, array_t->m_dims, array_t->n_dims),
                captured_dims.p, array_t->n_dims};
            any_captured = true;
        }
        return any_captured;
    }

    // Clamp explicit character length expressions to max(0, len) per
    // Fortran 2018 7.4.4.2 without mutating interned type nodes.
    static ASR::ttype_t* clamp_string_length_in_type(Allocator &al, ASR::ttype_t *type) {
        if (!type) return type;
        if (ASR::is_a<ASR::Allocatable_t>(*type)) {
            ASR::Allocatable_t *alloc = ASR::down_cast<ASR::Allocatable_t>(type);
            ASR::ttype_t *inner = clamp_string_length_in_type(al, alloc->m_type);
            if (inner == alloc->m_type) return type;
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, type->base.loc, inner));
        }
        if (ASR::is_a<ASR::Pointer_t>(*type)) {
            ASR::Pointer_t *ptr = ASR::down_cast<ASR::Pointer_t>(type);
            ASR::ttype_t *inner = clamp_string_length_in_type(al, ptr->m_type);
            if (inner == ptr->m_type) return type;
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, type->base.loc, inner));
        }
        if (ASR::is_a<ASR::Array_t>(*type)) {
            ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
            ASR::ttype_t *inner = clamp_string_length_in_type(al, arr->m_type);
            if (inner == arr->m_type) return type;
            return ASRUtils::TYPE(ASR::make_Array_t(al, type->base.loc, inner,
                arr->m_dims, arr->n_dims, arr->m_physical_type, arr->m_memory_space));
        }
        if (ASR::is_a<ASR::String_t>(*type)) {
            ASR::String_t *str = ASR::down_cast<ASR::String_t>(type);
            if (str->m_len_kind != ASR::string_length_kindType::ExpressionLength
                    || str->m_len == nullptr) {
                return type;
            }
            ASR::expr_t *clamped = ASRUtils::Max::create_extent(al, str->m_len);
            if (clamped == str->m_len) return type;
            return ASRUtils::TYPE(ASR::make_String_t(al, type->base.loc,
                str->m_kind, clamped, str->m_len_kind, str->m_physical_type));
        }
        return type;
    }

    void visit_Variable(const ASR::Variable_t &x){
        replace_nonscalar_calls_in_array_bounds(x);
        if (ASRUtils::is_entry_initialized_local(x)) {
            // Treat the initializer like the array bound it was taken from.
            replace_nonscalar_calls_in_entry_initializer(x);
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&x.m_symbolic_value);
            if (is_function_call_or_intrinsic_array_function(x.m_symbolic_value)) {
                this->call_replacer_(x.m_symbolic_value);
            }
            this->visit_expr(*x.m_symbolic_value);
            current_expr = current_expr_copy;
        }
        if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(x.m_type)) &&
                is_function_in_current_tu(x.m_type_declaration)) {
            return;
        }
        visit_ttype(*x.m_type);
        ASR::ttype_t *clamped_type = clamp_string_length_in_type(al, x.m_type);
        if (clamped_type != x.m_type) {
            const_cast<ASR::Variable_t&>(x).m_type = clamped_type;
        }
    }

/* --------------------> CONSTRUCTS VISITORS <--------------------*/

/*  Construct Visitors Mustn't Visit The Body  */

    void visit_Function(const ASR::Function_t &x) { // NO Body Visiting
        // A procedure defined elsewhere that this translation unit never
        // uses only gets declared here, which needs no helper function.
        bool interface_only = used_defined_elsewhere
            && ASRUtils::is_defined_elsewhere(x);
        if (interface_only && used_defined_elsewhere->find(&x)
                == used_defined_elsewhere->end()) {
            return;
        }
        SymbolTable* current_scope_copy = current_scope;
        auto rewritten_string_lens_copy = std::move(rewritten_string_lens);
        rewritten_string_lens.clear();
        current_scope = x.m_symtab;
        if (capture_array_bounds(x.m_symtab,
                ASRUtils::get_FunctionType(x)->m_deftype != ASR::deftypeType::Implementation)) {
            CapturedArrayTypeRewriter rewriter(al, captured);
            do {
                rewriter.added_associate_names = false;
                rewriter.visit_Function(x);
            } while (rewriter.added_associate_names);
        }
        in_function_signature = true;
        this->visit_ttype(*x.m_function_signature); // Visit signature first to handle returnVar
        in_function_signature = false;
        if (interface_only) {
            visit_interface_declarations(x);
        } else {
            for( auto sym: x.m_symtab->get_scope() ) {
                visit_symbol(*sym.second);
            }
            if (!rewritten_string_lens.empty()) {
                RewrittenStringLenRewriter str_rewriter(al, rewritten_string_lens);
                for (size_t i = 0; i < x.n_body; i++) {
                    str_rewriter.visit_stmt(*x.m_body[i]);
                }
            }
        }
        rewritten_string_lens = std::move(rewritten_string_lens_copy);
        current_scope = current_scope_copy;
    }

    /*
        Of a procedure defined elsewhere, only the declarations a caller here
        can evaluate are rewritten: those of its dummy arguments and result,
        and of the locals they depend on, such as captured array bounds. Its
        other locals are compiled in the translation unit that defines it, so
        helpers for them would be dead here. They could also call procedures
        that PassUtils::procedures_defined_elsewhere_used does not include,
        whose declarations later passes would then not lower.
    */
    void visit_interface_declarations(const ASR::Function_t &x) {
        std::vector<ASR::symbol_t*> pending;
        std::set<ASR::symbol_t*> seen;
        auto add = [&](ASR::symbol_t* sym) {
            if (sym != nullptr && ASR::is_a<ASR::Variable_t>(*sym)
                    && ASRUtils::symbol_parent_symtab(sym) == x.m_symtab
                    && seen.insert(sym).second) {
                pending.push_back(sym);
            }
        };
        for (size_t i = 0; i < x.n_args; i++) {
            if (ASR::is_a<ASR::Var_t>(*x.m_args[i])) {
                add(ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v);
            }
        }
        if (x.m_return_var && ASR::is_a<ASR::Var_t>(*x.m_return_var)) {
            add(ASR::down_cast<ASR::Var_t>(x.m_return_var)->m_v);
        }
        while (!pending.empty()) {
            ASR::symbol_t* sym = pending.back();
            pending.pop_back();
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            for (size_t i = 0; i < v->n_dependencies; i++) {
                add(x.m_symtab->get_symbol(v->m_dependencies[i]));
            }
            visit_symbol(*sym);
        }
    }

    template<typename T>
    void visit_construct(const T &x){ // NO Body Visiting
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        for( auto sym: x.m_symtab->get_scope() ) {
            visit_symbol(*sym.second);
        }
        current_scope = current_scope_copy;
    }
    
    void visit_Block(const ASR::Block_t &x) {
        auto rewritten_string_lens_copy = std::move(rewritten_string_lens);
        rewritten_string_lens.clear();
        if (capture_array_bounds(x.m_symtab)) {
            CapturedArrayTypeRewriter rewriter(al, captured);
            do {
                rewriter.added_associate_names = false;
                rewriter.visit_Block(x);
            } while (rewriter.added_associate_names);
        }
        visit_construct(x);
        if (!rewritten_string_lens.empty()) {
            RewrittenStringLenRewriter str_rewriter(al, rewritten_string_lens);
            for (size_t i = 0; i < x.n_body; i++) {
                str_rewriter.visit_stmt(*x.m_body[i]);
            }
        }
        rewritten_string_lens = std::move(rewritten_string_lens_copy);
    }
    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) { visit_construct(x); }
    void visit_Module(const ASR::Module_t &x)                   { visit_construct(x); }
    void visit_Program(const ASR::Program_t &x) {
        auto rewritten_string_lens_copy = std::move(rewritten_string_lens);
        rewritten_string_lens.clear();
        if (capture_array_bounds(x.m_symtab)) {
            CapturedArrayTypeRewriter rewriter(al, captured);
            do {
                rewriter.added_associate_names = false;
                rewriter.visit_Program(x);
            } while (rewriter.added_associate_names);
        }
        visit_construct(x);
        if (!rewritten_string_lens.empty()) {
            RewrittenStringLenRewriter str_rewriter(al, rewritten_string_lens);
            for (size_t i = 0; i < x.n_body; i++) {
                str_rewriter.visit_stmt(*x.m_body[i]);
            }
        }
        rewritten_string_lens = std::move(rewritten_string_lens_copy);
    }
    void visit_AssociateBlock(const ASR::AssociateBlock_t &x)   { visit_construct(x); }

/* <---------------------------------------->*/

    bool is_function_call_or_intrinsic_array_function(ASR::expr_t* expr) {
        if (!expr) return false;
        if (is_a<ASR::FunctionCall_t>(*expr)) {
            return true;
        } else if (is_a<ASR::IntrinsicArrayFunction_t>(*expr)) {
            return true;
        }
        return false;
    }

    void set_type_of_result_var(const ASR::FunctionType_t &x, ASR::Function_t* func) {
        if (func->m_return_var == nullptr) {
            // A function that only declares a procedure type, such as the
            // interface of an opaque procedure, has no result variable.
            return;
        }
        if( ASR::is_a<ASR::Array_t>(*x.m_return_var_type) ) {
            // Its entry type has already been separated from the declared
            // signature. Process its initializer rather than restoring the
            // signature's bounds over the captured ones.
            if (captured.count(ASR::down_cast<ASR::Var_t>(func->m_return_var)->m_v)) {
                return;
            }
            ASR::ttype_t* return_type_copy = ASRUtils::duplicate_type(al, x.m_return_var_type);
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(return_type_copy);
            Vec<ASR::expr_t*> new_args; new_args.reserve(al, func->n_args);
            for (size_t j = 0; j < func->n_args; j++) {
                new_args.push_back(al, func->m_args[j]);
            }
            for( size_t i = 0; i < array_t->n_dims; i++ ) {
                replacer.replace_FunctionParam_with_FunctionArgs(array_t->m_dims[i].m_start, new_args);
                replacer.replace_FunctionParam_with_FunctionArgs(array_t->m_dims[i].m_length, new_args);
            }
            if (ASR::is_a<ASR::String_t>(*array_t->m_type) &&
                    ASR::down_cast<ASR::String_t>(array_t->m_type)->m_len) {
                replacer.replace_FunctionParam_with_FunctionArgs(
                    ASR::down_cast<ASR::String_t>(array_t->m_type)->m_len, new_args);
            }
            ASRUtils::EXPR2VAR(func->m_return_var)->m_type = return_type_copy;
        } else if (ASR::is_a<ASR::String_t>(*x.m_return_var_type)){
            ASR::ttype_t* return_type_copy = ASRUtils::duplicate_type(al, x.m_return_var_type);
            ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(return_type_copy);
            Vec<ASR::expr_t*> new_args; new_args.reserve(al, func->n_args);
            for (size_t i = 0; i < func->n_args; i++) {new_args.push_back(al, func->m_args[i]);}
            if(str_type->m_len){
                replacer.replace_FunctionParam_with_FunctionArgs(str_type->m_len, new_args);
            }
            ASRUtils::EXPR2VAR(func->m_return_var)->m_type = return_type_copy;
        } else {
            LCompilersException("Type : " +ASRUtils::type_to_str_fortran_expr(x.m_return_var_type, func->m_return_var) + " isn't a supproted case\n");
        }
    }

    void visit_Array(const ASR::Array_t &x) {
        if (x.m_physical_type == ASR::array_physical_typeType::AssumedRankArray) return;
        if (is_function_call_or_intrinsic_array_function(x.m_dims->m_length)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_dims->m_length));
            this->call_replacer_(x.m_dims->m_length);
            current_expr = current_expr_copy;
        }

        ASR::CallReplacerOnExpressionsVisitor<FunctionTypeVisitor>::visit_Array(x);
    }

    void visit_String(const ASR::String_t &x){
        if (x.m_len && expr_contains_functionCall_with_Nonscalar_return::check(x.m_len)) {
            ASR::expr_t* old_len = x.m_len;
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_len));
            { // Same as `this->call_replacer_()`. We did in here to workaround. In general this needs a refactor.
                replace_explicit_shape_inquiries(*current_expr);
                replacer.current_expr = current_expr;
                replacer.assignment_value = *current_expr;
                replacer.replace_with_helper_function_call(*current_expr);
            }
            if (!in_function_signature && !replacer.use_function_type_params
                    && x.m_len != old_len) {
                rewritten_string_lens.push_back({old_len, x.m_len});
            }
            current_expr = current_expr_copy;
        }
    }

    void visit_IntegerBinOp(const ASR::IntegerBinOp_t &x) {
        if (is_function_call_or_intrinsic_array_function(x.m_left)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_left));
            this->call_replacer_(x.m_left);
            current_expr = current_expr_copy;
        }

        if (is_function_call_or_intrinsic_array_function(x.m_right)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_right));
            this->call_replacer_(x.m_right);
            current_expr = current_expr_copy;
        }

        ASR::CallReplacerOnExpressionsVisitor<FunctionTypeVisitor>::visit_IntegerBinOp(x);
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::expr_t* arg = x.m_args[i];
            if (is_function_call_or_intrinsic_array_function(arg)) {
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = const_cast<ASR::expr_t**>(&(x.m_args[i]));
                this->call_replacer_(x.m_args[i]);
                current_expr = current_expr_copy;
            }
        }

        ASR::CallReplacerOnExpressionsVisitor<FunctionTypeVisitor>::visit_IntrinsicElementalFunction(x);
    }

    void visit_RealBinOp(const ASR::RealBinOp_t &x) {
        if (is_function_call_or_intrinsic_array_function(x.m_left)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_left));
            this->call_replacer_(x.m_left);
            current_expr = current_expr_copy;
        }

        if (is_function_call_or_intrinsic_array_function(x.m_right)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_right));
            this->call_replacer_(x.m_right);
            current_expr = current_expr_copy;
        }

        ASR::CallReplacerOnExpressionsVisitor<FunctionTypeVisitor>::visit_RealBinOp(x);
    }

    void visit_Cast(const ASR::Cast_t &x) {

        if (is_function_call_or_intrinsic_array_function(x.m_arg)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_arg));
            this->call_replacer_(x.m_arg);
            current_expr = current_expr_copy;
        }

        ASR::CallReplacerOnExpressionsVisitor<FunctionTypeVisitor>::visit_Cast(x);
    }

    bool replace_nonscalar_calls_in_expr(ASR::expr_t* &expr) {
        if (expr && expr_contains_functionCall_with_Nonscalar_return::check(expr)) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &expr;
            replace_explicit_shape_inquiries(*current_expr);
            replacer.current_expr = current_expr;
            replacer.assignment_value = *current_expr;
            replacer.replace_with_helper_function_call(*current_expr);
            replacer.assignment_value = nullptr;
            current_expr = current_expr_copy;
            return true;
        }
        return false;
    }

    bool rewrite_nonscalar_calls_in_signature_type(ASR::ttype_t* t) {
        if (!t) return false;
        t = ASRUtils::type_get_past_allocatable_pointer(t);
        bool changed = false;
        if (ASR::is_a<ASR::Array_t>(*t)) {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(t);
            if (arr->m_physical_type != ASR::array_physical_typeType::AssumedRankArray) {
                for (size_t i = 0; i < arr->n_dims; i++) {
                    if (replace_nonscalar_calls_in_expr(arr->m_dims[i].m_start)) {
                        changed = true;
                    }
                    if (replace_nonscalar_calls_in_expr(arr->m_dims[i].m_length)) {
                        changed = true;
                    }
                }
            }
            if (rewrite_nonscalar_calls_in_signature_type(arr->m_type)) {
                changed = true;
            }
        } else if (ASR::is_a<ASR::String_t>(*t)) {
            ASR::String_t* str = ASR::down_cast<ASR::String_t>(t);
            if (replace_nonscalar_calls_in_expr(str->m_len)) {
                changed = true;
            }
        } else if (ASR::is_a<ASR::FunctionType_t>(*t)) {
            if (rewrite_function_type(*ASR::down_cast<ASR::FunctionType_t>(t))) {
                changed = true;
            }
        }
        return changed;
    }

    bool is_function_in_current_tu(ASR::symbol_t* sym) {
        if (!sym) return false;
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!sym || !ASR::is_a<ASR::Function_t>(*sym)) return false;
        SymbolTable* sym_parent = ASRUtils::symbol_parent_symtab(sym);
        return sym_parent && sym_parent->get_tu_scope() == tt.m_symtab;
    }

    bool is_synced_procedure_arg(ASR::Function_t* func, size_t arg_index, ASR::ttype_t* arg_type) {
        if (!func || arg_index >= func->n_args || !arg_type) return false;
        if (!ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(arg_type))) return false;
        ASR::expr_t* arg = func->m_args[arg_index];
        if (!arg || !ASR::is_a<ASR::Var_t>(*arg)) return false;
        ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(arg)->m_v;
        if (is_function_in_current_tu(arg_sym)) {
            return true;
        }
        if (ASR::is_a<ASR::Variable_t>(*arg_sym)) {
            ASR::Variable_t* arg_var = ASR::down_cast<ASR::Variable_t>(arg_sym);
            return is_function_in_current_tu(arg_var->m_type_declaration);
        }
        return false;
    }

    bool rewrite_function_type(const ASR::FunctionType_t &x) {
        ASR::Function_t* func = nullptr;
        ASR::asr_t* asr_owner = current_scope ? current_scope->asr_owner : nullptr;
        if (asr_owner && ASR::is_a<ASR::symbol_t>(*asr_owner)) {
            ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(asr_owner);
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                ASR::Function_t* owner_func = ASR::down_cast<ASR::Function_t>(sym);
                const ASR::ttype_t* current_type = (const ASR::ttype_t*)&x;
                if (owner_func->m_function_signature == current_type) {
                    func = owner_func;
                }
            }
        }

        bool saved_use_function_type_params = replacer.use_function_type_params;
        replacer.use_function_type_params = (func == nullptr);
        bool signature_changed = false;

        for (size_t i = 0; i < x.n_arg_types; i++) {
            if (is_synced_procedure_arg(func, i, x.m_arg_types[i])) {
                continue;
            }
            if (rewrite_nonscalar_calls_in_signature_type(x.m_arg_types[i])) {
                signature_changed = true;
            }
        }

        ASR::ttype_t* return_var_type = x.m_return_var_type;
        if (func == nullptr) {
            if (rewrite_nonscalar_calls_in_signature_type(return_var_type)) {
                signature_changed = true;
            }
            replacer.use_function_type_params = saved_use_function_type_params;
            return signature_changed;
        }
        SymbolTable* local_helper_scope_copy = replacer.local_helper_scope;
        replacer.local_helper_scope = current_scope->parent ? current_scope->parent : current_scope;

        if (return_var_type && ASRUtils::is_array(return_var_type)) {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(return_var_type)));
            for (size_t i = 0; i < arr->n_dims; i++) {
                ASR::dimension_t dim = arr->m_dims[i];
                ASR::expr_t* start = dim.m_start;
                ASR::expr_t* end = dim.m_length;
                if (start && is_a<ASR::IntegerBinOp_t>(*start)) {
                    ASR::IntegerBinOp_t* binop = ASR::down_cast<ASR::IntegerBinOp_t>(start);
                    if (is_function_call_or_intrinsic_array_function(binop->m_left)) {
                        ASR::expr_t** current_expr_copy = current_expr;
                        current_expr = const_cast<ASR::expr_t**>(&(binop->m_left));
                        this->call_replacer_(binop->m_left);
                        current_expr = current_expr_copy;
                        signature_changed = true;
                    }
                    if (is_function_call_or_intrinsic_array_function(binop->m_right)) {
                        ASR::expr_t** current_expr_copy = current_expr;
                        current_expr = const_cast<ASR::expr_t**>(&(binop->m_right));
                        this->call_replacer_(binop->m_right);
                        current_expr = current_expr_copy;
                        signature_changed = true;
                    }

                }
                if (end && is_a<ASR::IntegerBinOp_t>(*end)) {
                    ASR::IntegerBinOp_t* binop = ASR::down_cast<ASR::IntegerBinOp_t>(end);
                    if (is_function_call_or_intrinsic_array_function(binop->m_left)) {
                        ASR::expr_t** current_expr_copy = current_expr;
                        current_expr = const_cast<ASR::expr_t**>(&(binop->m_left));
                        this->call_replacer_(binop->m_left);
                        current_expr = current_expr_copy;
                        signature_changed = true;
                    }
                    if (is_function_call_or_intrinsic_array_function(binop->m_right)) {
                        ASR::expr_t** current_expr_copy = current_expr;
                        current_expr = const_cast<ASR::expr_t**>(&(binop->m_right));
                        this->call_replacer_(binop->m_right);
                        current_expr = current_expr_copy;
                        signature_changed = true;
                    }

                }
                if (is_function_call_or_intrinsic_array_function(start)) {
                    ASR::expr_t** current_expr_copy = current_expr;
                    current_expr = const_cast<ASR::expr_t**>(&(arr->m_dims[i].m_start));
                    this->call_replacer_(start);
                    current_expr = current_expr_copy;
                    signature_changed = true;
                }
                if (is_function_call_or_intrinsic_array_function(end)) {
                    ASR::expr_t** current_expr_copy = current_expr;
                    current_expr = const_cast<ASR::expr_t**>(&(arr->m_dims[i].m_length));
                    this->call_replacer_(end);
                    current_expr = current_expr_copy;
                    signature_changed = true;
                }
            }

            if (rewrite_nonscalar_calls_in_signature_type(return_var_type)) {
                signature_changed = true;
            }
            set_type_of_result_var(x, func); // TODO : Make sure to call this only when the returnVar already changed (This does unnecessary replacement for all array return nodes + string)
        } else if (return_var_type && ASRUtils::is_character(*return_var_type)) {
            ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(return_var_type));
            if (str_t->m_len && expr_contains_functionCall_with_Nonscalar_return::check(str_t->m_len)) {
                signature_changed = true;
            }
            visit_String(*str_t);
            set_type_of_result_var(x, func);
        } else if (return_var_type && ASR::is_a<ASR::FunctionType_t>(
                *ASRUtils::type_get_past_allocatable_pointer(return_var_type))) {
            if (rewrite_nonscalar_calls_in_signature_type(return_var_type)) {
                signature_changed = true;
            }
        }
        replacer.local_helper_scope = local_helper_scope_copy;

        if (signature_changed) {
            rewritten_signatures.insert(func);
        }

        replacer.use_function_type_params = saved_use_function_type_params;
        return signature_changed;
    }

    void visit_FunctionType(const ASR::FunctionType_t &x) {
        rewrite_function_type(x);
    }

};

/*
    A translation unit can be compiled in the scope of an enclosing one, as
    interactive evaluation does, and call the procedures declared there. The
    types of the calls are built from the signatures of those procedures,
    which this pass rewrote in the translation unit that declares them, not in
    this one. Rewrite them here too, with the helper functions created in this
    translation unit, which is the one compiled.
*/
class EnclosingUnitProcedureCollector
    : public ASR::BaseWalkVisitor<EnclosingUnitProcedureCollector>
{
    SymbolTable* unit_scope;

    void collect(ASR::symbol_t* name) {
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(name);
        if (sym == nullptr) return;
        // A type-bound call names the binding, not the procedure.
        sym = ASRUtils::symbol_get_past_StructMethodDeclaration(sym);
        if (!ASR::is_a<ASR::Function_t>(*sym)) return;
        if (ASRUtils::symbol_parent_symtab(sym)->get_tu_scope() == unit_scope) return;
        ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(sym);
        if (std::find(procedures.begin(), procedures.end(), f) == procedures.end()) {
            procedures.push_back(f);
        }
    }

public:
    std::vector<ASR::Function_t*> procedures;

    EnclosingUnitProcedureCollector(SymbolTable* unit_scope)
        : unit_scope(unit_scope) {}

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        collect(x.m_name);
        ASR::BaseWalkVisitor<EnclosingUnitProcedureCollector>::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        collect(x.m_name);
        ASR::BaseWalkVisitor<EnclosingUnitProcedureCollector>::visit_SubroutineCall(x);
    }
};

static void rewrite_enclosing_unit_signatures(FunctionTypeVisitor &v,
        ASR::TranslationUnit_t &unit) {
    if (unit.m_symtab->parent == nullptr) return;
    EnclosingUnitProcedureCollector collector(unit.m_symtab);
    collector.visit_TranslationUnit(unit);
    v.replacer.helper_scope = unit.m_symtab;
    for (ASR::Function_t* f : collector.procedures) {
        v.current_scope = f->m_symtab;
        v.visit_FunctionType(*ASR::down_cast<ASR::FunctionType_t>(
            f->m_function_signature));
    }
    v.replacer.helper_scope = nullptr;
    v.current_scope = nullptr;
}

class SyncRewrittenSignatures
    : public ASR::ASRPassBaseWalkVisitor<SyncRewrittenSignatures>
{
    Allocator &al;
    std::set<ASR::Function_t*> &rewritten_signatures;

    ASR::Function_t* rewritten_function(ASR::symbol_t* sym) {
        if (!sym) return nullptr;
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!sym || !ASR::is_a<ASR::Function_t>(*sym)) return nullptr;
        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
        return rewritten_signatures.count(fn) ? fn : nullptr;
    }

public:
    SyncRewrittenSignatures(Allocator &al,
            std::set<ASR::Function_t*> &rewritten_signatures)
        : al(al), rewritten_signatures(rewritten_signatures) {}

    void visit_Variable(const ASR::Variable_t &x) {
        ASR::ASRPassBaseWalkVisitor<SyncRewrittenSignatures>::visit_Variable(x);
        ASR::ttype_t* type = x.m_type;
        if (!ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(type))) {
            return;
        }
        ASR::Function_t* decl = rewritten_function(x.m_type_declaration);
        if (!decl) return;
        ASR::ttype_t* new_type = ASRUtils::import_procedure_type(
            al, decl->m_function_signature, x.m_parent_symtab);
        if (ASR::is_a<ASR::Pointer_t>(*type)) {
            new_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, new_type));
        }
        const_cast<ASR::Variable_t&>(x).m_type = new_type;
    }

    void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t &x) {
        ASR::ASRPassBaseWalkVisitor<SyncRewrittenSignatures>::visit_FunctionPointerCast(x);
        ASR::Function_t* to_fn = rewritten_function(x.m_to);
        if (!to_fn) return;
        const_cast<ASR::FunctionPointerCast_t&>(x).m_type =
            ASRUtils::import_procedure_type(al, to_fn->m_function_signature, current_scope);
    }

    template <typename CallT>
    void sync_call_array_cast_types(const CallT &x) {
        if (!current_scope || x.n_args == 0) return;
        ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(x.m_name);
        if (!callee) return;
        callee = ASRUtils::symbol_get_past_StructMethodDeclaration(callee);
        ASR::Function_t* fn = rewritten_function(callee);
        if (!fn) return;
        ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(*fn);
        if (!ft) return;

        size_t limit = std::min(x.n_args, ft->n_arg_types);
        for (size_t i = 0; i < limit; i++) {
            ASR::expr_t* arg = x.m_args[i].m_value;
            if (!arg || !ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg)) continue;
            ASR::ArrayPhysicalCast_t* arr_cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg);
            if (!ASR::is_a<ASR::Array_t>(*arr_cast->m_type)) continue;
            ASR::ttype_t* formal_t = ASRUtils::type_get_past_allocatable_pointer(ft->m_arg_types[i]);
            if (!ASR::is_a<ASR::Array_t>(*formal_t)) continue;

            ASR::Array_t* cast_arr = ASR::down_cast<ASR::Array_t>(arr_cast->m_type);
            ASR::Array_t* formal_arr = ASR::down_cast<ASR::Array_t>(formal_t);
            if (cast_arr->n_dims != formal_arr->n_dims) continue;
            if (formal_arr->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) continue;

            ASRUtils::ReplaceFunctionParamWithArg r(al, x.m_args, x.n_args);
            SetChar temp_deps;
            temp_deps.reserve(al, 1);
            ASRUtils::CheckSymbolReplacer c(al, current_scope, temp_deps);
            ASRUtils::ExprStmtDuplicator dup(al);
            dup.allow_procedure_calls = true;

            Vec<ASR::dimension_t> new_dims;
            new_dims.reserve(al, formal_arr->n_dims);
            bool valid = true;
            for (size_t d = 0; d < formal_arr->n_dims; d++) {
                ASR::dimension_t dim;
                dim.loc = arg->base.loc;
                if (formal_arr->m_dims[d].m_start == nullptr &&
                        formal_arr->m_dims[d].m_length == nullptr) {
                    if (arr_cast->m_new == ASR::array_physical_typeType::DescriptorArray) {
                        valid = false;
                        break;
                    }
                    dim.m_start = nullptr;
                    dim.m_length = nullptr;
                    new_dims.push_back(al, dim);
                    continue;
                }
                ASR::expr_t* repl_start = r.replace_FunctionParam_with_arg(formal_arr->m_dims[d].m_start);
                ASR::expr_t* repl_len = r.replace_FunctionParam_with_arg(formal_arr->m_dims[d].m_length);
                dim.m_start = (repl_start == formal_arr->m_dims[d].m_start) ? dup.duplicate_expr(repl_start) : repl_start;
                dim.m_length = (repl_len == formal_arr->m_dims[d].m_length) ? dup.duplicate_expr(repl_len) : repl_len;
                bool start_ok = (dim.m_start == nullptr) ||
                    (c.check_and_update_symbols(dim.m_start) &&
                     !ASRUtils::has_unbounded_pointer_array_item(dim.m_start));
                bool len_ok = (dim.m_length == nullptr) ||
                    (c.check_and_update_symbols(dim.m_length) &&
                     !ASRUtils::has_unbounded_pointer_array_item(dim.m_length));
                if (!start_ok || !len_ok) {
                    valid = false;
                    break;
                }
                new_dims.push_back(al, dim);
            }
            if (valid) {
                arr_cast->m_type = ASRUtils::duplicate_type(
                    al, arr_cast->m_type, &new_dims, cast_arr->m_physical_type, true);
            }
        }
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        ASR::ASRPassBaseWalkVisitor<SyncRewrittenSignatures>::visit_SubroutineCall(x);
        sync_call_array_cast_types(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        ASR::ASRPassBaseWalkVisitor<SyncRewrittenSignatures>::visit_FunctionCall(x);
        sync_call_array_cast_types(x);
    }

    void visit_Function(const ASR::Function_t &x) {
        ASR::ASRPassBaseWalkVisitor<SyncRewrittenSignatures>::visit_Function(x);
        ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(x);
        if (ft->n_arg_types != x.n_args) return;
        bool updated = false;
        for (size_t i = 0; i < x.n_args; i++) {
            if (!x.m_args[i] || !ASR::is_a<ASR::Var_t>(*x.m_args[i])) continue;
            ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v;
            if (ASR::Function_t* dummy = rewritten_function(arg_sym)) {
                ft->m_arg_types[i] = ASRUtils::import_procedure_type(
                    al, dummy->m_function_signature, x.m_symtab);
                updated = true;
            } else if (ASR::is_a<ASR::Variable_t>(*arg_sym)) {
                ASR::Variable_t* arg_var = ASR::down_cast<ASR::Variable_t>(arg_sym);
                if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(arg_var->m_type)) &&
                        rewritten_function(arg_var->m_type_declaration)) {
                    ft->m_arg_types[i] = ASRUtils::import_procedure_type(
                        al, arg_var->m_type, x.m_symtab);
                    updated = true;
                }
            }
        }
        if (updated) {
            rewritten_signatures.insert(const_cast<ASR::Function_t*>(&x));
        }
    }
};

void pass_replace_function_call_in_declaration(Allocator &al, ASR::TranslationUnit_t &unit,
                        const LCompilers::PassOptions& pass_options) {
    FunctionTypeVisitor v(al, unit);
    std::set<const ASR::Function_t*> used_defined_elsewhere;
    if (pass_options.skip_bodies_defined_elsewhere) {
        used_defined_elsewhere =
            PassUtils::procedures_defined_elsewhere_used(unit);
        v.used_defined_elsewhere = &used_defined_elsewhere;
    }
    PassUtils::make_new_tu_functions_private(unit, [&]() {
        v.visit_TranslationUnit(unit);
        rewrite_enclosing_unit_signatures(v, unit);
    });
    if (!v.rewritten_signatures.empty()) {
        SyncRewrittenSignatures sync(al, v.rewritten_signatures);
        sync.visit_TranslationUnit(unit);
    }
    PassUtils::UpdateDependenciesVisitor x(al);
    x.visit_TranslationUnit(unit);
}


} // namespace LCompilers
