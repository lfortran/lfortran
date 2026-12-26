#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/replace_init_expr.h>
#include <libasr/pass/pass_utils.h>

#include <vector>

namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

class ReplaceInitExpr: public ASR::BaseExprReplacer<ReplaceInitExpr> {

    public:

    Allocator& al;
    std::map<SymbolTable*, Vec<ASR::stmt_t*>>& symtab2decls;

    SymbolTable* current_scope;
    ASR::expr_t* result_var;
    ASR::cast_kindType cast_kind;
    ASR::ttype_t* casted_type;
    bool perform_cast;

    ReplaceInitExpr(
        Allocator& al_,
        std::map<SymbolTable*, Vec<ASR::stmt_t*>>& symtab2decls_) :
    al(al_), symtab2decls(symtab2decls_),
    current_scope(nullptr), result_var(nullptr),
    cast_kind(ASR::cast_kindType::IntegerToInteger),
    casted_type(nullptr), perform_cast(false) {}

    void replace_ArrayConstant(ASR::ArrayConstant_t* x) {
        if( symtab2decls.find(current_scope) == symtab2decls.end() ) {
            Vec<ASR::stmt_t*> result_vec_;
            result_vec_.reserve(al, 0);
            symtab2decls[current_scope] = result_vec_;
        }
        Vec<ASR::stmt_t*>* result_vec = &symtab2decls[current_scope];
        bool remove_original_statement = false;
        if( casted_type != nullptr ) {
            casted_type = ASRUtils::type_get_past_array(casted_type);
        }
        PassUtils::ReplacerUtils::replace_ArrayConstant(x, this,
            remove_original_statement, result_vec,
            perform_cast, cast_kind, casted_type);
        *current_expr = nullptr;
    }

    void replace_ArrayConstructor(ASR::ArrayConstructor_t* x) {
        if( symtab2decls.find(current_scope) == symtab2decls.end() ) {
            Vec<ASR::stmt_t*> result_vec_;
            result_vec_.reserve(al, 0);
            symtab2decls[current_scope] = result_vec_;
        }
        Vec<ASR::stmt_t*>* result_vec = &symtab2decls[current_scope];
        if( casted_type != nullptr ) {
            casted_type = ASRUtils::type_get_past_array(casted_type);
        }
        PassUtils::ReplacerUtils::replace_ArrayConstructor_(al, x, result_var, result_vec,
            current_scope, perform_cast, cast_kind, casted_type);
        *current_expr = nullptr;
    }

    // Assigns `value` to the variable at the start of the body of `scope`
    void assign_value(ASR::expr_t* value, SymbolTable* scope) {
        if( symtab2decls.find(scope) == symtab2decls.end() ) {
            Vec<ASR::stmt_t*> result_vec_;
            result_vec_.reserve(al, 0);
            symtab2decls[scope] = result_vec_;
        }
        symtab2decls[scope].push_back(al, ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(
                al, value->base.loc, result_var, value, nullptr,
                false, false)));
    }

    void replace_ArrayBroadcast(ASR::ArrayBroadcast_t* x) {
        assign_value(ASRUtils::EXPR((ASR::asr_t*)x), current_scope);
        *current_expr = nullptr;
    }

    void replace_StructConstructor(ASR::StructConstructor_t* x) {
        if( symtab2decls.find(current_scope) == symtab2decls.end() ) {
            Vec<ASR::stmt_t*> result_vec_;
            result_vec_.reserve(al, 0);
            symtab2decls[current_scope] = result_vec_;
        }
        Vec<ASR::stmt_t*>* result_vec = &symtab2decls[current_scope];
        bool remove_original_statement = false;
        PassUtils::ReplacerUtils::replace_StructConstructor(
            x, this, true, remove_original_statement, result_vec,
            perform_cast, cast_kind, casted_type);
        *current_expr = nullptr;
    }

    void replace_Cast(ASR::Cast_t* x) {
        bool perform_cast_copy = perform_cast;
        ASR::cast_kindType cast_kind_copy = cast_kind;
        ASR::ttype_t* casted_type_copy = casted_type;
        perform_cast = true;
        cast_kind = x->m_kind;
        LCOMPILERS_ASSERT(x->m_type != nullptr);
        casted_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(x->m_type));
        if (ASR::is_a<ASR::ArrayConstructor_t>(*x->m_arg)) {
            // The assignments made of the array constructor give all elements
            // their values. The value would add one assignment per element.
            x->m_value = nullptr;
        }
        BaseExprReplacer<ReplaceInitExpr>::replace_Cast(x);
        perform_cast = perform_cast_copy;
        cast_kind = cast_kind_copy;
        casted_type = casted_type_copy;
        *current_expr = nullptr;
    }

    void replace_ArrayReshape(ASR::ArrayReshape_t* x) {
        // We don't need to replace the shape here, as it will overwrite some results
        x->m_shape = nullptr;

        // If the array is a Var, get past it to it's value
        if (ASR::is_a<ASR::Var_t>(*x->m_array)) {
            ASR::Variable_t *arr_variable = ASRUtils::EXPR2VAR(x->m_array);
            if (arr_variable->m_value != nullptr) {
                x->m_array = arr_variable->m_value;
            }
        } else if (ASR::is_a<ASR::ArrayConstructor_t>(*x->m_array)) {
            ASR::ArrayConstructor_t *arr_constructor = ASR::down_cast<ASR::ArrayConstructor_t>(x->m_array);
            if (arr_constructor->m_value) {
                x->m_array = arr_constructor->m_value;
            }
        } else if (ASRUtils::is_value_constant(ASRUtils::expr_value(x->m_array))) {
            // e.g. `-[1.5, 2.5]`
            x->m_array = ASRUtils::expr_value(x->m_array);
        }

        BaseExprReplacer<ReplaceInitExpr>::replace_ArrayReshape(x);
    }

};

// Whether an expression contains an implied do loop
class ImpliedDoLoopFinder: public ASR::BaseWalkVisitor<ImpliedDoLoopFinder> {

    public:

    bool found = false;

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t& /*x*/) {
        found = true;
    }

};

// An initializer with an implied do loop whose value is known is replaced by
// its value, in every scope, including those of BLOCK constructs and derived
// types. The passes below would lower the items of the loop, e.g.
// `repeat("a", i)`, into statements outside of the loop, where its variable is
// not defined. This runs after InitExprVisitor, which moves initializers into
// the body as assignments: there a loop is lowered as a loop, while an array
// constant would need one assignment per element.
class ImpliedDoLoopInitializerVisitor:
    public ASR::BaseWalkVisitor<ImpliedDoLoopInitializerVisitor> {

    public:

    Allocator& al;

    ImpliedDoLoopInitializerVisitor(Allocator& al_) : al(al_) {}

    void visit_Variable(const ASR::Variable_t& x) {
        if (x.m_symbolic_value == nullptr) {
            return;
        }
        ASR::expr_t* value = x.m_value ? x.m_value
            : ASRUtils::expr_value(x.m_symbolic_value);
        if (!ASRUtils::is_value_constant(value)) {
            return;
        }
        ImpliedDoLoopFinder loops;
        loops.visit_expr(*x.m_symbolic_value);
        if (loops.found) {
            ASRUtils::ExprStmtDuplicator duplicator(al);
            const_cast<ASR::Variable_t&>(x).m_symbolic_value =
                duplicator.duplicate_expr(value);
        }
    }

};

class InitExprVisitor : public ASR::CallReplacerOnExpressionsVisitor<InitExprVisitor>
{
    private:

        Allocator& al;
        ReplaceInitExpr replacer;
        std::map<SymbolTable*, Vec<ASR::stmt_t*>> symtab2decls;
        bool coarray;
        bool static_saved_arrays;

    public:

        InitExprVisitor(Allocator& al_, bool coarray_, bool static_saved_arrays_) :
        al(al_), replacer(al_, symtab2decls), coarray(coarray_),
        static_saved_arrays(static_saved_arrays_) {
        }

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.replace_expr(*current_expr);
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);

            // Collect leading CPtrToPointer statements from the existing body
            // first (e.g. equivalence pointer setup). These must execute before
            // any init-expr assignments that index into the pointer arrays.
            size_t i = 0;
            for (; i < n_body; i++) {
                if (ASR::is_a<ASR::CPtrToPointer_t>(*m_body[i])) {
                    body.push_back(al, m_body[i]);
                } else {
                    break;
                }
            }

            if( symtab2decls.find(current_scope) != symtab2decls.end() ) {
                Vec<ASR::stmt_t*>& decls = symtab2decls[current_scope];
                for (size_t j = 0; j < decls.size(); j++) {
                    body.push_back(al, decls[j]);
                }
                symtab2decls.erase(current_scope);
            }

            for (; i < n_body; i++) {
                body.push_back(al, m_body[i]);
            }
            m_body = body.p;
            n_body = body.size();
        }

        void visit_SymbolsContainingSymbolTable() {
            std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(current_scope);
            for (auto &a : var_order) {
                ASR::symbol_t* sym = current_scope->get_symbol(a);
                this->visit_symbol(*sym);
            }
        }

        void visit_Program(const ASR::Program_t& x) {
            ASR::Program_t& xx = const_cast<ASR::Program_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;
            visit_SymbolsContainingSymbolTable();
            transform_stmts(xx.m_body, xx.n_body);
            current_scope = current_scope_copy;
        }

        void visit_Function(const ASR::Function_t& x) {
            ASR::Function_t& xx = const_cast<ASR::Function_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;
            visit_SymbolsContainingSymbolTable();
            transform_stmts(xx.m_body, xx.n_body);
            current_scope = current_scope_copy;
        }

        void visit_Module(const ASR::Module_t& x) {
            ASR::Module_t& xx = const_cast<ASR::Module_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = xx.m_symtab;
            visit_SymbolsContainingSymbolTable();
            current_scope = current_scope_copy;
        }

        // The initial value of `x`, or its value if it is a conversion of a
        // constant, e.g. of a real array to integer. The conversion of an
        // array constructor with an implied do loop is left as it is: the
        // program fills the array by a loop, and the executable does not
        // hold its elements.
        static ASR::expr_t* get_initial_value(const ASR::Variable_t &x) {
            if (x.m_symbolic_value && ASR::is_a<ASR::Cast_t>(*x.m_symbolic_value)
                    && ASRUtils::expr_value(x.m_symbolic_value)) {
                ASR::expr_t* arg = ASR::down_cast<ASR::Cast_t>(x.m_symbolic_value)->m_arg;
                if (ASR::is_a<ASR::ArrayConstructor_t>(*arg)) {
                    ImpliedDoLoopFinder loops;
                    loops.visit_expr(*arg);
                    if (loops.found) {
                        return x.m_symbolic_value;
                    }
                }
                return ASRUtils::expr_value(x.m_symbolic_value);
            }
            return x.m_symbolic_value;
        }

        // Whether `x` is an array of the main program whose initial value the
        // backend can lay out as static data.
        bool is_static_program_array(const ASR::Variable_t &x,
                ASR::symbol_t* asr_owner) {
            if (!static_saved_arrays ||
                    !asr_owner || !ASR::is_a<ASR::Program_t>(*asr_owner) ||
                    x.m_common_block || (coarray && x.n_codims > 0) ||
                    (x.m_storage != ASR::storage_typeType::Default &&
                     x.m_storage != ASR::storage_typeType::Save) ||
                    !x.m_symbolic_value || !x.m_value ||
                    !ASR::is_a<ASR::ArrayConstant_t>(*get_initial_value(x)) ||
                    !ASR::is_a<ASR::ArrayConstant_t>(*x.m_value) ||
                    !ASR::is_a<ASR::Array_t>(*x.m_type)) {
                return false;
            }
            ASR::array_physical_typeType physical_type =
                ASRUtils::extract_physical_type(x.m_type);
            ASR::ttype_t* element_type = ASRUtils::type_get_past_array(x.m_type);
            if (ASR::is_a<ASR::String_t>(*element_type)) {
                return physical_type == ASR::array_physical_typeType::PointerArray
                    && ASRUtils::get_fixed_size_of_array(x.m_type) > 0;
            }
            if (physical_type != ASR::array_physical_typeType::FixedSizeArray) {
                return false;
            }
            return ASR::is_a<ASR::Integer_t>(*element_type)
                || ASR::is_a<ASR::Real_t>(*element_type)
                || ASR::is_a<ASR::Logical_t>(*element_type)
                || ASR::is_a<ASR::Complex_t>(*element_type)
                || ASR::is_a<ASR::StructType_t>(*element_type);
        }

        // Whether `x` is an array constructor whose items are scalars, implied
        // do loops, and arrays that are stored. The size of an array
        // constructor that is part of another expression is not computed
        // correctly when it holds nested implied do loops (#22166).
        static bool is_flat_array_constructor(ASR::expr_t* x) {
            if (!ASR::is_a<ASR::ArrayConstructor_t>(*x)) {
                return false;
            }
            ASR::ArrayConstructor_t* constructor =
                ASR::down_cast<ASR::ArrayConstructor_t>(x);
            for (size_t i = 0; i < constructor->n_args; i++) {
                ASR::expr_t* item = constructor->m_args[i];
                if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*item) &&
                        !ASR::is_a<ASR::Var_t>(*item) &&
                        !ASR::is_a<ASR::ArrayConstant_t>(*item) &&
                        ASRUtils::is_array(ASRUtils::expr_type(item))) {
                    return false;
                }
            }
            return true;
        }

        void visit_Variable(const ASR::Variable_t &x) {
            ASR::symbol_t* asr_owner = ASRUtils::get_asr_owner(&(x.base));
            if (is_static_program_array(x, asr_owner)) {
                // Variables of the main program have the SAVE attribute
                // (F2018 8.5.16). One assignment per element would make the
                // code and the compile time grow with the size of the array.
                ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
                xx.m_symbolic_value = get_initial_value(x);
                xx.m_storage = ASR::storage_typeType::Save;
                return;
            }
            // A variable of a module, or a global an interactive cell declares
            // directly in its translation unit, is initialized statically:
            // there is no body to put assignments into. So is a threadprivate
            // variable, which the openmp pass makes a global: the initial
            // value of every thread's copy is static data.
            bool is_static_global = (asr_owner && ASR::is_a<ASR::Module_t>(*asr_owner))
                || ASRUtils::is_tu_scope(x.m_parent_symtab)
                || x.m_storage == ASR::storage_typeType::Threadprivate;
            ASR::expr_t* symbolic_value = x.m_symbolic_value;
            if( symbolic_value && ASR::is_a<ASR::Cast_t>(*symbolic_value) ) {
                symbolic_value = ASR::down_cast<ASR::Cast_t>(symbolic_value)->m_arg;
            }
            bool is_struct_array_broadcast = symbolic_value &&
                ASR::is_a<ASR::ArrayBroadcast_t>(*symbolic_value) &&
                ASRUtils::is_array(ASRUtils::expr_type(symbolic_value)) &&
                ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::type_get_past_array(
                        ASRUtils::expr_type(symbolic_value)));
            bool can_lower_struct_array_broadcast = is_struct_array_broadcast &&
                x.m_storage != ASR::storage_typeType::Parameter &&
                x.m_storage != ASR::storage_typeType::Save &&
                x.m_storage != ASR::storage_typeType::Threadprivate &&
                !(asr_owner && ASR::is_a<ASR::Module_t>(*asr_owner));
            bool can_lower_intrinsic_array_broadcast = symbolic_value &&
                ASR::is_a<ASR::ArrayBroadcast_t>(*symbolic_value) &&
                !is_struct_array_broadcast &&
                x.m_storage != ASR::storage_typeType::Parameter &&
                x.m_abi != ASR::abiType::BindC &&
                !is_static_global;
            // RESHAPE of an array that is not evaluated at compile time, e.g.
            // `reshape([([(i, i=1,2)], j=1,2)], [2, 2])`
            bool is_unfolded_reshape = symbolic_value &&
                ASR::is_a<ASR::ArrayReshape_t>(*symbolic_value) &&
                !ASRUtils::is_value_constant(x.m_value) &&
                !ASRUtils::is_value_constant(
                    ASRUtils::expr_value(x.m_symbolic_value));
            if (is_unfolded_reshape && !is_flat_array_constructor(
                    ASR::down_cast<ASR::ArrayReshape_t>(symbolic_value)->m_array)) {
                ImpliedDoLoopFinder loops;
                loops.visit_expr(*symbolic_value);
                if (loops.found && asr_owner && ASR::is_a<ASR::Program_t>(*asr_owner) &&
                        !is_static_global && !x.m_common_block &&
                        symbolic_value == x.m_symbolic_value) {
                    // Left as it is, the variable would silently be zero
                    throw LCompilersException("the initial value of `" +
                        std::string(x.m_name) + "` is not supported yet: RESHAPE "
                        "of an array constructor in another expression");
                }
                is_unfolded_reshape = false;
            }
            // The initial value of a variable in a common block is the
            // initial value of the block's static storage, not code.
            // A constant initializer, including a derived-type StructConstant
            // of a translation-unit-owned global (an interactive cell), is
            // static data too: those node kinds are not lowerable here and
            // fall through to the return below.
            if( x.m_common_block != nullptr ||
                !(symbolic_value &&
                  (ASR::is_a<ASR::ArrayConstant_t>(*symbolic_value) ||
                   ASR::is_a<ASR::StructConstructor_t>(*symbolic_value) ||
                   (ASR::is_a<ASR::Cast_t>(*x.m_symbolic_value) && ASR::is_a<ASR::ArrayReshape_t>(*symbolic_value)) ||
                   is_unfolded_reshape ||
                   ASR::is_a<ASR::ArrayConstructor_t>(*symbolic_value) ||
                   can_lower_struct_array_broadcast ||
                   can_lower_intrinsic_array_broadcast)) ||
                 (is_static_global &&
                  (ASR::is_a<ASR::ArrayConstant_t>(*symbolic_value) ||
                   ASR::is_a<ASR::ArrayConstructor_t>(*symbolic_value) ||
                   ASR::is_a<ASR::ArrayBroadcast_t>(*symbolic_value) ||
                   ASR::is_a<ASR::ArrayReshape_t>(*symbolic_value))) ||
                (x.m_storage == ASR::storage_typeType::Save && asr_owner &&
                (ASR::is_a<ASR::Function_t>(*asr_owner) ||
                 ASR::is_a<ASR::Block_t>(*asr_owner))) ||
                // The coarray pass assigns a coarray its initial value in the
                // startup initializer, ahead of the synchronization every
                // image does before running its program. An assignment in
                // the body would come after that, and could overwrite a value
                // another image has already put there.
                (coarray && x.n_codims > 0)) {
                return ;
            }

            ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
            replacer.result_var = ASRUtils::EXPR(ASR::make_Var_t(al,
                                    x.base.base.loc, &(xx.base)));
            if (is_unfolded_reshape) {
                replacer.assign_value(x.m_symbolic_value, x.m_parent_symtab);
                xx.m_symbolic_value = nullptr;
                xx.m_value = nullptr;
                visit_ttype(*x.m_type);
                return;
            }

            SymbolTable* current_scope_copy = current_scope;
            current_scope = x.m_parent_symtab;
            if (x.m_symbolic_value && (x.m_storage != ASR::storage_typeType::Parameter ||
                (x.m_value == nullptr && ASR::is_a<ASR::ArrayReshape_t>(*symbolic_value)))) {
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = const_cast<ASR::expr_t**>(&(x.m_symbolic_value));
                call_replacer();
                current_expr = current_expr_copy;
                if( x.m_symbolic_value ) {
                    LCOMPILERS_ASSERT(x.m_value != nullptr);
                    visit_expr(*x.m_symbolic_value);
                } else {
                    xx.m_value = nullptr;
                }
            }
            visit_ttype(*x.m_type);
            current_scope = current_scope_copy;
        }

};

void pass_replace_init_expr(Allocator &al,
    ASR::TranslationUnit_t &unit,
    const LCompilers::PassOptions& pass_options) {
    InitExprVisitor v(al, pass_options.coarray, pass_options.static_saved_arrays);
    v.visit_TranslationUnit(unit);
    ImpliedDoLoopInitializerVisitor loop_initializers(al);
    loop_initializers.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor w(al);
    w.visit_TranslationUnit(unit);
}


} // namespace LCompilers
