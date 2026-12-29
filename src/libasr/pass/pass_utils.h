#ifndef LFORTRAN_PASS_UTILS_H
#define LFORTRAN_PASS_UTILS_H

#include "libasr/asr_utils.h"
#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/asr_pass_walk_visitor.h>
#include <libasr/asr_verify.h>

#include <cctype>
#include <deque>
#include <functional>
#include <unordered_set>

namespace LCompilers {

    namespace PassUtils {

    // Restore casts after replacements change the physical types of shared operands.
    void normalize_string_physical_casts(Allocator &al, ASR::TranslationUnit_t &unit);

    // Restores the array ComplexRe/ComplexIm invariant after a pass changes
    // the physical type or dimensions of an array variable: the operand must
    // be a DescriptorArray, and when the operand now has explicit dimensions
    // while the result type still has empty ones, fill in the result type's
    // dimensions with lower bounds of 1.
    template <typename T>
    static inline void restore_complex_part_array_descriptor(Allocator &al, T *x) {
        if (!ASRUtils::is_array(x->m_type) ||
                !ASRUtils::is_array(ASRUtils::expr_type(x->m_arg))) {
            return;
        }
        x->m_arg = ASRUtils::cast_to_descriptor(al, x->m_arg);
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(x->m_type, m_dims);
        ASR::dimension_t* arg_dims = nullptr;
        size_t arg_n_dims = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(x->m_arg), arg_dims);
        if (ASRUtils::is_dimension_empty(m_dims, n_dims) &&
                arg_n_dims == n_dims &&
                !ASRUtils::is_dimension_empty(arg_dims, arg_n_dims)) {
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            Vec<ASR::dimension_t> dim_vec;
            dim_vec.reserve(al, arg_n_dims);
            ASR::ttype_t* int_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, x->base.base.loc, 4));
            for (size_t i = 0; i < arg_n_dims; i++) {
                ASR::dimension_t dim;
                dim.loc = x->base.base.loc;
                dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, x->base.base.loc, 1, int_type));
                dim.m_length = arg_dims[i].m_length
                    ? duplicator.duplicate_expr(arg_dims[i].m_length) : nullptr;
                dim_vec.push_back(al, dim);
            }
            x->m_type = ASRUtils::duplicate_type(al, x->m_type, &dim_vec,
                ASR::array_physical_typeType::DescriptorArray, true);
        }
    }

    // Verifies the invariant that `verify_options` selects, which the pass
    // `pass_name` has just established, whenever the passes are verified.
    // The verification after each pass does not know which passes have run,
    // so a pass that establishes an invariant checks it itself.
    void verify_pass_invariant(const ASR::TranslationUnit_t &unit,
        const PassOptions &pass_options, const ASRVerifyOptions &verify_options,
        const std::string &pass_name);

    // The lock of the OpenMP critical constructs named `name`. Every critical
    // construct of that name in the program must use the same lock, so it is
    // a global variable under the name other compilers give it, with common
    // linkage, which the linker merges across object files.
    static inline ASR::symbol_t *omp_critical_name_lock(Allocator &al,
            const Location &loc, SymbolTable *scope, const std::string &name) {
        SymbolTable *global_scope = scope;
        while (global_scope->parent != nullptr) {
            global_scope = global_scope->parent;
        }
        // The leading underscores keep the name apart from any Fortran
        // name in the global scope
        std::string lock_name = "__lcompilers_omp_critical_" + name;
        ASR::symbol_t *lock_sym = global_scope->get_symbol(lock_name);
        if (lock_sym == nullptr) {
            lock_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                al, loc, global_scope, s2c(al, lock_name), nullptr, 0,
                ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default,
                ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPointer)),
                nullptr, ASR::abiType::BindC, ASR::accessType::Public,
                ASR::presenceType::Required, false, false, false,
                s2c(al, ".gomp_critical_user_" + name)));
            global_scope->add_symbol(lock_name, lock_sym);
        }
        return lock_sym;
    }

    // The name of a temporary a pass creates, `__libasr_created_` followed
    // by `hint`, made unique in `scope`. The hint is often the name of the
    // symbol a call is made through, which can be an alias that is not an
    // identifier, such as `~tensor_t@construct` for a generic procedure
    // named like a derived type; every character that cannot appear in an
    // identifier is replaced by an underscore, so the temporary has a name
    // every backend can declare.
    static inline std::string temporary_name(SymbolTable *scope,
            const std::string &hint) {
        std::string name = "__libasr_created_" + hint;
        for (char &c : name) {
            if (!(std::isalnum(static_cast<unsigned char>(c)) || c == '_')) {
                c = '_';
            }
        }
        return scope->get_unique_name(name);
    }

    // The scalar polymorphic object that `x` views with the type of a type
    // guard, as `x` in `class is (t)` of `select type (x)`, or `x` itself.
    static inline ASR::expr_t* get_past_type_guard(ASR::expr_t* x) {
        while( ASR::is_a<ASR::Cast_t>(*x) ) {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(x);
            if( (cast->m_kind != ASR::cast_kindType::ClassToClass &&
                 cast->m_kind != ASR::cast_kindType::ClassToStruct) ||
                ASRUtils::is_array(cast->m_type) ) {
                break;
            }
            x = cast->m_arg;
        }
        return x;
    }

    // Whether two integer expressions are the same expression, node for
    // node: the same operations on the same variables, components and
    // constants, a name reached through any external symbol standing for
    // what it names. Anything not compared here compares unequal, so a
    // `true` can be relied on (unlike ASRUtils::expr_equal, which lets an
    // unknown node pass).
    static inline bool same_expression(ASR::expr_t* a, ASR::expr_t* b) {
        if( a == nullptr || b == nullptr ) return a == b;
        if( a == b ) return true;
        // Two constants are the same when they have the same value,
        // however they are spelled: `1` and `int(1, kind=4)`.
        int64_t a_value = 0, b_value = 0;
        bool a_constant = ASRUtils::extract_value(ASRUtils::expr_value(a),
            a_value);
        bool b_constant = ASRUtils::extract_value(ASRUtils::expr_value(b),
            b_value);
        if( a_constant || b_constant ) {
            return a_constant && b_constant && a_value == b_value;
        }
        if( a->type != b->type ) return false;
        switch( a->type ) {
            case ASR::exprType::Var:
                return ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(a)->m_v) ==
                    ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(b)->m_v);
            case ASR::exprType::IntegerConstant:
                return lf_i128_eq(ASRUtils::extract_int128_value(a),
                    ASRUtils::extract_int128_value(b));
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t* x = ASR::down_cast<ASR::IntegerBinOp_t>(a);
                ASR::IntegerBinOp_t* y = ASR::down_cast<ASR::IntegerBinOp_t>(b);
                return x->m_op == y->m_op &&
                    same_expression(x->m_left, y->m_left) &&
                    same_expression(x->m_right, y->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return same_expression(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(a)->m_arg,
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(b)->m_arg);
            case ASR::exprType::IntegerCompare: {
                ASR::IntegerCompare_t* x = ASR::down_cast<ASR::IntegerCompare_t>(a);
                ASR::IntegerCompare_t* y = ASR::down_cast<ASR::IntegerCompare_t>(b);
                return x->m_op == y->m_op &&
                    same_expression(x->m_left, y->m_left) &&
                    same_expression(x->m_right, y->m_right);
            }
            case ASR::exprType::IfExp: {
                ASR::IfExp_t* x = ASR::down_cast<ASR::IfExp_t>(a);
                ASR::IfExp_t* y = ASR::down_cast<ASR::IfExp_t>(b);
                return same_expression(x->m_test, y->m_test) &&
                    same_expression(x->m_body, y->m_body) &&
                    same_expression(x->m_orelse, y->m_orelse);
            }
            case ASR::exprType::Cast: {
                ASR::Cast_t* x = ASR::down_cast<ASR::Cast_t>(a);
                ASR::Cast_t* y = ASR::down_cast<ASR::Cast_t>(b);
                return x->m_kind == y->m_kind &&
                    x->m_type->type == y->m_type->type &&
                    ASRUtils::extract_kind_from_ttype_t(x->m_type) ==
                        ASRUtils::extract_kind_from_ttype_t(y->m_type) &&
                    same_expression(x->m_arg, y->m_arg);
            }
            case ASR::exprType::ArrayPhysicalCast:
                return same_expression(
                    ASR::down_cast<ASR::ArrayPhysicalCast_t>(a)->m_arg,
                    ASR::down_cast<ASR::ArrayPhysicalCast_t>(b)->m_arg);
            case ASR::exprType::BufferCast:
                return same_expression(
                    ASR::down_cast<ASR::BufferCast_t>(a)->m_arg,
                    ASR::down_cast<ASR::BufferCast_t>(b)->m_arg);
            case ASR::exprType::ArraySize: {
                ASR::ArraySize_t* x = ASR::down_cast<ASR::ArraySize_t>(a);
                ASR::ArraySize_t* y = ASR::down_cast<ASR::ArraySize_t>(b);
                return same_expression(x->m_v, y->m_v) &&
                    same_expression(x->m_dim, y->m_dim);
            }
            case ASR::exprType::ArrayBound: {
                ASR::ArrayBound_t* x = ASR::down_cast<ASR::ArrayBound_t>(a);
                ASR::ArrayBound_t* y = ASR::down_cast<ASR::ArrayBound_t>(b);
                return x->m_bound == y->m_bound &&
                    same_expression(x->m_v, y->m_v) &&
                    same_expression(x->m_dim, y->m_dim);
            }
            case ASR::exprType::IntrinsicArrayFunction: {
                ASR::IntrinsicArrayFunction_t* x =
                    ASR::down_cast<ASR::IntrinsicArrayFunction_t>(a);
                ASR::IntrinsicArrayFunction_t* y =
                    ASR::down_cast<ASR::IntrinsicArrayFunction_t>(b);
                if (x->m_arr_intrinsic_id != y->m_arr_intrinsic_id ||
                        x->n_args != y->n_args) {
                    return false;
                }
                for (size_t i = 0; i < x->n_args; i++) {
                    if (!same_expression(x->m_args[i], y->m_args[i])) {
                        return false;
                    }
                }
                return true;
            }
            case ASR::exprType::StructInstanceMember: {
                ASR::StructInstanceMember_t* x =
                    ASR::down_cast<ASR::StructInstanceMember_t>(a);
                ASR::StructInstanceMember_t* y =
                    ASR::down_cast<ASR::StructInstanceMember_t>(b);
                return ASRUtils::symbol_get_past_external(x->m_m) ==
                        ASRUtils::symbol_get_past_external(y->m_m) &&
                    same_expression(x->m_v, y->m_v);
            }
            case ASR::exprType::ArrayItem: {
                ASR::ArrayItem_t* x = ASR::down_cast<ASR::ArrayItem_t>(a);
                ASR::ArrayItem_t* y = ASR::down_cast<ASR::ArrayItem_t>(b);
                if( x->n_args != y->n_args ||
                    !same_expression(x->m_v, y->m_v) ) {
                    return false;
                }
                for( size_t i = 0; i < x->n_args; i++ ) {
                    if( !same_expression(x->m_args[i].m_left, y->m_args[i].m_left) ||
                        !same_expression(x->m_args[i].m_right, y->m_args[i].m_right) ||
                        !same_expression(x->m_args[i].m_step, y->m_args[i].m_step) ) {
                        return false;
                    }
                }
                return true;
            }
            default:
                return false;
        }
    }

    // True when `sym` is a derived type or procedure that only a scope
    // inside a program or a procedure can name.
    static inline bool only_locally_visible(ASR::symbol_t* sym) {
        if( sym == nullptr ) return false;
        sym = ASRUtils::symbol_get_past_external(sym);
        if( sym == nullptr ) return false;
        if( !ASR::is_a<ASR::Struct_t>(*sym) &&
            !ASR::is_a<ASR::Function_t>(*sym) ) {
            return false;
        }
        if( ASR::is_a<ASR::Struct_t>(*sym) ) {
            ASR::ttype_t* signature = ASR::down_cast<ASR::Struct_t>(
                sym)->m_struct_signature;
            if( signature != nullptr &&
                ASR::is_a<ASR::StructType_t>(*signature) &&
                ASR::down_cast<ASR::StructType_t>(
                    signature)->m_is_unlimited_polymorphic ) {
                return false;
            }
        }
        ASR::symbol_t* owner = ASRUtils::get_asr_owner(sym);
        return owner != nullptr && !ASR::is_a<ASR::Module_t>(*owner);
    }

    // The same decision for a hoisted expression: if anything it names is
    // only visible locally, the helper cannot live in the global scope.
    class LocalSymbolFinder: public ASR::BaseWalkVisitor<LocalSymbolFinder> {
        public:
            bool found = false;
            SymbolTable* target_scope = nullptr;
            bool is_invisible_in_target(ASR::symbol_t* sym) {
                if( !only_locally_visible(sym) ) return false;
                if( target_scope != nullptr ) {
                    ASR::symbol_t* past = ASRUtils::symbol_get_past_external(sym);
                    SymbolTable* sym_scope = past ? ASRUtils::symbol_parent_symtab(past) : nullptr;
                    for( SymbolTable* s = target_scope; s != nullptr; s = s->parent ) {
                        if( s == sym_scope ) return false;
                    }
                }
                return true;
            }
            void visit_Var(const ASR::Var_t& x) {
                if( is_invisible_in_target(x.m_v) ) found = true;
                ASR::symbol_t* v = ASRUtils::symbol_get_past_external(x.m_v);
                if( v != nullptr && ASR::is_a<ASR::Variable_t>(*v) &&
                    is_invisible_in_target(ASR::down_cast<ASR::Variable_t>(
                        v)->m_type_declaration) ) {
                    found = true;
                }
            }
            void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                if( is_invisible_in_target(x.m_name) ) found = true;
                ASR::BaseWalkVisitor<LocalSymbolFinder>::visit_FunctionCall(x);
            }
    };

    class FunctionCallFinder: public ASR::BaseWalkVisitor<FunctionCallFinder> {
        public:
            bool found = false;
            void visit_FunctionCall(const ASR::FunctionCall_t& /*x*/) {
                found = true;
            }
    };

    // The extent of an array constructor element, for the type of the array
    // section it is assigned to. A type is an annotation, not an evaluation,
    // so an extent that needs a function call (e.g. `size(f(x > 0))`) is
    // left deferred; the section's bounds already give it.
    static inline ASR::expr_t* get_constructor_section_extent_for_type(
            ASR::expr_t* curr_init, Allocator& al) {
        ASR::expr_t* size = ASRUtils::get_size(curr_init, al, true);
        FunctionCallFinder finder;
        finder.visit_expr(*size);
        return finder.found ? nullptr : size;
    }

    static inline SymbolTable* instantiation_scope_for_expr(
            SymbolTable* global_scope, SymbolTable* caller_scope,
            ASR::expr_t* expr) {
        if( caller_scope == nullptr || expr == nullptr ) return global_scope;
        LocalSymbolFinder finder;
        finder.target_scope = global_scope;
        finder.visit_expr(*expr);
        return finder.found ? caller_scope : global_scope;
    }

    // An instantiated intrinsic helper is shared, so it belongs in the global
    // scope -- but only if everything it will name is visible from there. An
    // argument whose derived type or procedure is contained in a program or a
    // procedure is not, and no ExternalSymbol can reach it either, so the
    // helper has to be built where the caller stands instead.
    static inline SymbolTable* instantiation_scope(SymbolTable* global_scope,
            SymbolTable* caller_scope, Vec<ASR::call_arg_t>& args) {
        if( caller_scope == nullptr ) return global_scope;
        for( size_t i = 0; i < args.size(); i++ ) {
            if( args[i].m_value == nullptr ) continue;
            std::vector<ASR::symbol_t*> named;
            // `get_struct_sym_from_struct_expr` only answers for an expression
            // of derived type, and raises otherwise, so ask it nothing else.
            ASR::ttype_t* arg_type = ASRUtils::expr_type(args[i].m_value);
            if( arg_type != nullptr &&
                (ASRUtils::is_struct(*arg_type) || ASRUtils::is_class_type(
                    ASRUtils::extract_type(arg_type))) ) {
                named.push_back(ASRUtils::get_struct_sym_from_struct_expr(
                    args[i].m_value));
            }
            if( ASR::is_a<ASR::Var_t>(*args[i].m_value) ) {
                ASR::symbol_t* v = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(args[i].m_value)->m_v);
                if( v != nullptr && ASR::is_a<ASR::Function_t>(*v) ) {
                    named.push_back(v);
                } else if( v != nullptr && ASR::is_a<ASR::Variable_t>(*v) ) {
                    named.push_back(ASR::down_cast<ASR::Variable_t>(
                        v)->m_type_declaration);
                }
            }
            for( ASR::symbol_t* sym: named ) {
                if( sym == nullptr ) continue;
                sym = ASRUtils::symbol_get_past_external(sym);
                if( sym == nullptr ) continue;
                // Only a derived type or a procedure is named by the helper
                // it builds. `get_struct_sym_from_struct_expr` answers for
                // any expression, so anything else it hands back says
                // nothing about where the helper can live.
                if( !ASR::is_a<ASR::Struct_t>(*sym) &&
                    !ASR::is_a<ASR::Function_t>(*sym) ) {
                    continue;
                }
                // An unlimited polymorphic type is synthesised per scope, so
                // wherever the helper goes it can have its own.
                if( ASR::is_a<ASR::Struct_t>(*sym) ) {
                    ASR::ttype_t* signature = ASR::down_cast<ASR::Struct_t>(
                        sym)->m_struct_signature;
                    if( signature != nullptr &&
                        ASR::is_a<ASR::StructType_t>(*signature) &&
                        ASR::down_cast<ASR::StructType_t>(
                            signature)->m_is_unlimited_polymorphic ) {
                        continue;
                    }
                }
                ASR::symbol_t* owner = ASRUtils::get_asr_owner(sym);
                if( owner != nullptr && !ASR::is_a<ASR::Module_t>(*owner) ) {
                    return caller_scope;
                }
            }
        }
        return global_scope;
    }

    // Runs `instantiate` and marks every procedure it added to the
    // translation unit's own scope Private. Such a procedure is a helper
    // instantiated for calls in this translation unit only; another
    // translation unit instantiates its own under the same name, so the
    // helpers must not clash at link time.
    void make_new_tu_functions_private(ASR::TranslationUnit_t &unit,
        const std::function<void()> &instantiate);

    // The procedures defined in another translation unit
    // (`ASRUtils::is_defined_elsewhere`) whose dummy argument and result
    // declarations the code compiled in this one can evaluate: those it
    // calls or otherwise names, those named in the declarations of such a
    // procedure, and, conservatively, every procedure bound to a derived
    // type, which code a pass creates can call. A code generator that only
    // declares the procedures defined elsewhere needs the declarations of
    // no others lowered.
    std::set<const ASR::Function_t*> procedures_defined_elsewhere_used(
        ASR::TranslationUnit_t &unit);


        ASR::asr_t* make_Assignment_t_util(Allocator &al, const Location &a_loc,
            ASR::expr_t* a_target, ASR::expr_t* a_value,
            ASR::stmt_t* a_overloaded, bool a_realloc_lhs);

        bool is_array(ASR::expr_t* x);

        void get_dim_rank(ASR::ttype_t* x_type, ASR::dimension_t*& m_dims, int& n_dims);

        ASR::ttype_t* set_dim_rank(ASR::ttype_t* x_type, ASR::dimension_t*& m_dims, int& n_dims,
                                    Allocator& al);

        int get_rank(ASR::expr_t* x);

        // `base` is the array somewhere inside the component chain `expr`, and
        // `replacement` is the element of it that has just been indexed out.
        // Rebuild every `%` level above `base` on top of `replacement`, so a
        // chain of any depth survives: `v%nest%ii` with `v` an array becomes
        // `v(i)%nest%ii`, not `v(i)%ii`. A level that inherited its shape from
        // `base` drops it, since one element of `base` is a scalar; a level
        // whose component is declared an array keeps its own dimensions, which
        // one element of `base` still holds whole.
        ASR::expr_t* rebuild_struct_member_chain(Allocator& al,
            ASR::expr_t* expr, ASR::expr_t* base, ASR::expr_t* replacement);

        ASR::expr_t* create_array_ref(ASR::expr_t* arr_expr, Vec<ASR::expr_t*>& idx_vars,
            Allocator& al, SymbolTable* current_scope=nullptr, bool perform_cast=false,
            ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr);

        ASR::expr_t* create_array_ref(ASR::symbol_t* arr, Vec<ASR::expr_t*>& idx_vars, Allocator& al,
            const Location& loc, ASR::ttype_t* _type, SymbolTable* current_scope=nullptr,
            bool perform_cast=false, ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr);

        ASR::expr_t* create_array_ref(ASR::expr_t* arr_expr, ASR::expr_t* idx_var, Allocator& al,
            SymbolTable* current_scope=nullptr, bool perform_cast=false,
            ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr);

        bool is_args_contains_allocatable(ASR::expr_t* x);

        ASR::ttype_t* get_matching_type(ASR::expr_t* sibling, Allocator& al);

        ASR::expr_t* create_var(int64_t counter, std::string suffix, const Location& loc,
                                ASR::ttype_t* var_type, Allocator& al, SymbolTable*& current_scope, ASR::expr_t* var = nullptr);

        ASR::expr_t* create_var(int64_t counter, std::string suffix, const Location& loc,
                                ASR::expr_t* sibling, Allocator& al, SymbolTable*& current_scope);

        void create_vars(Vec<ASR::expr_t*>& vars, int n_vars, const Location& loc,
                         Allocator& al, SymbolTable*& current_scope, std::string suffix="_k",
                         ASR::intentType intent=ASR::intentType::Local,
                         ASR::presenceType presence=ASR::presenceType::Required,
                         int index_kind=4);

        void create_idx_vars(Vec<ASR::expr_t*>& idx_vars, int n_dims, const Location& loc,
                             Allocator& al, SymbolTable*& current_scope, std::string suffix="_k",
                             int index_kind=4);

        void create_idx_vars(Vec<ASR::expr_t*>& idx_vars, ASR::array_index_t* m_args, int n_dims,
                             std::vector<int>& value_indices, const Location& loc, Allocator& al,
                             SymbolTable*& current_scope, std::string suffix="_k",
                             int index_kind=4);

        void create_idx_vars(Vec<ASR::expr_t*>& idx_vars, Vec<ASR::expr_t*>& loop_vars,
                             std::vector<int>& loop_var_indices,
                             Vec<ASR::expr_t*>& vars, Vec<ASR::expr_t*>& incs,
                             const Location& loc, Allocator& al,
                             SymbolTable*& current_scope, std::string suffix="_k",
                             int index_kind=4);

        ASR::expr_t* create_compare_helper(Allocator &al, const Location &loc, ASR::expr_t* left, ASR::expr_t* right,
                                            ASR::cmpopType op);

        ASR::expr_t* create_binop_helper(Allocator &al, const Location &loc, ASR::expr_t* left, ASR::expr_t* right,
                                            ASR::binopType op);

        ASR::expr_t* get_bound(ASR::expr_t* arr_expr, int64_t dim, std::string bound,
                                Allocator& al, int integer_kind = 4);

        ASR::expr_t* get_flipsign(ASR::expr_t* arg0, ASR::expr_t* arg1,
                             Allocator& al, ASR::TranslationUnit_t& unit, const Location& loc,
                             PassOptions& pass_options);

        ASR::expr_t* to_int32(ASR::expr_t* x, ASR::ttype_t* int32type, Allocator& al);

        ASR::expr_t* create_auxiliary_variable_for_expr(ASR::expr_t* expr, std::string& name,
            Allocator& al, SymbolTable*& current_scope, ASR::stmt_t*& assign_stmt);

        ASR::expr_t* create_auxiliary_variable(const Location& loc, std::string& name,
            Allocator& al, SymbolTable*& current_scope, ASR::ttype_t* var_type,
            ASR::intentType var_intent=ASR::intentType::Local, ASR::symbol_t* var_decl=nullptr, ASR::expr_t* var=nullptr);

        bool is_nameable_array_constant(ASR::ArrayConstant_t* x,
            bool allow_multidim=false);

        bool is_reevaluable_integer_expr(ASR::expr_t* expr,
            bool through_components=false,
            bool through_array_elements=false);

        ASR::expr_t* create_named_array_constant(Allocator& al,
            ASR::ArrayConstant_t* x, SymbolTable* current_scope);

        ASR::expr_t* get_sign_from_value(ASR::expr_t* arg0, ASR::expr_t* arg1,
                                         Allocator& al, ASR::TranslationUnit_t& unit,
                                         Location& loc, PassOptions& pass_options);

        // Whether the iterations of the DO loop `x` can be unrolled by
        // unroll_iterations: every statement of its body can be duplicated,
        // and none can leave an iteration or be jumped to (EXIT, CYCLE,
        // GO TO, a label).
        bool can_unroll_iterations(Allocator &al, const ASR::DoLoop_t &x);

        // The body of a DO loop over `group` with the step factor * step
        // that runs `factor` iterations of the DO loop `x` (of the constant
        // step `step`) in a row:
        //
        //     i = group
        //     ...
        //     i = group + step
        //     ...
        //     i = group + (factor - 1) * step
        //     ...
        //
        // `x` must satisfy can_unroll_iterations.
        std::vector<ASR::stmt_t*> unroll_iterations(Allocator &al,
            const ASR::DoLoop_t &x, ASR::expr_t *group, int64_t step,
            int64_t factor);

        ASR::stmt_t* create_do_loop_helper_pack(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* array, ASR::expr_t* mask,
            ASR::expr_t* res, ASR::expr_t* idx, int curr_idx);

        ASR::expr_t* create_array_size_pack(Allocator &al, const Location &loc, ASR::expr_t* array, int n_dims);

        // The run-time shape check of the assignment to `target` of an
        // expression whose array operands are `components`, which it takes.
        ASR::stmt_t* make_DebugCheckArrayBounds(Allocator &al, const Location &loc,
            ASR::expr_t* target, Vec<ASR::expr_t*>& components, bool move_allocation);

        // Whether the allocated object of `alloc_arg` has a shape (or, for a
        // character object with `m_len_expr`, a character length) other than
        // the one `alloc_arg` gives it (F2018 10.2.1.3), also when both have
        // the same number of elements, e.g. `a = transpose(a)`, as the
        // `shape_differs` of a ReAlloc. The extents are compared as integers
        // of `idx_type`. It reads the descriptor, so it is evaluated only
        // while the object is allocated. An object of rank 0 without a
        // character length expression never differs.
        ASR::expr_t* make_shape_differs(Allocator &al, const Location &loc,
            const ASR::alloc_arg_t& alloc_arg, ASR::ttype_t* idx_type);

        // The variable or component whose dynamic type a polymorphic value
        // (scalar or array) has, or nullptr when the value is not polymorphic
        // or that mold expression is not known. A section or element of an
        // array has the dynamic type of the array.
        ASR::expr_t* get_polymorphic_array_mold(Allocator &al, ASR::expr_t* value);

        ASR::stmt_t* create_do_loop_helper_unpack(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* vector, ASR::expr_t* mask,
            ASR::expr_t* res, ASR::expr_t* idx, int curr_idx);

        ASR::stmt_t* create_do_loop_helper_cshift(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* array_var,
            ASR::expr_t* res_var, ASR::expr_t* array, ASR::expr_t* res, int curr_idx,
            int shifting_dim = 0);

        ASR::stmt_t* create_do_loop_helper_count(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* mask, ASR::expr_t* res,
            int curr_idx);

        ASR::stmt_t* create_do_loop_helper_count_dim(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, std::vector<ASR::expr_t*> res_idx,
            ASR::stmt_t* inner_most_do_loop, ASR::expr_t* c, ASR::expr_t* mask, ASR::expr_t* res,
            int curr_idx, int dim);

        ASR::stmt_t* create_do_loop_helper_norm2(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* array, ASR::expr_t* res,
            int curr_idx, ASR::expr_t* factor = nullptr);

        ASR::stmt_t* create_do_loop_helper_norm2_dim(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, std::vector<ASR::expr_t*> res_idx,
            ASR::stmt_t* inner_most_do_loop, ASR::expr_t* c, ASR::expr_t* array, ASR::expr_t* res,
            int curr_idx, int dim, ASR::stmt_t* finalize);

        ASR::stmt_t* create_do_loop_helper_parity(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::expr_t* array, ASR::expr_t* res,
            int curr_idx);

        ASR::stmt_t* create_do_loop_helper_parity_dim(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, std::vector<ASR::expr_t*> res_idx,
            ASR::stmt_t* inner_most_do_loop, ASR::expr_t* c, ASR::expr_t* array, ASR::expr_t* res,
            int curr_idx, int dim);

        ASR::stmt_t* create_do_loop_helper_random_number(Allocator &al, const Location &loc,
            std::vector<ASR::expr_t*> do_loop_variables, ASR::symbol_t* s, ASR::expr_t* arr,
            ASR::ttype_t* return_type, ASR::expr_t* arr_item, ASR::stmt_t* stmt, int curr_idx);

        static inline bool is_aggregate_type(ASR::expr_t* var) {
            return ASR::is_a<ASR::StructType_t>(*ASRUtils::expr_type(var))
                   && !ASRUtils::is_class_type(ASRUtils::expr_type(var));
        }

        /*  Checks for any non-primitive-function-return type
            like fixed strings or allocatables.
            allocatable string, allocatable integer, etc.. */
        static inline bool is_non_primitive_return_type(ASR::ttype_t* x){
            // TODO : Handle other allocatable types and fixed strings.
            // CChar strings are raw i8 values, treated as primitive
            bool is_cchar = false;
            if (x && ASRUtils::is_string_only(x)) {
                ASR::String_t* str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::type_get_past_allocatable_pointer(x));
                is_cchar = (str->m_physical_type == ASR::string_physical_typeType::CChar);
            }
            return (ASRUtils::is_string_only(x) && !is_cchar) ||
                    (x && (ASR::is_a<ASR::List_t>(*x)
                       || ASR::is_a<ASR::Dict_t>(*x)
                       || ASR::is_a<ASR::Set_t>(*x)
                       || ASR::is_a<ASR::Tuple_t>(*x)));
        }

        static inline bool is_aggregate_or_array_type(ASR::expr_t* var) {
            return (ASR::is_a<ASR::StructType_t>(
                        *ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type((var))))
                    || ASRUtils::is_array(ASRUtils::expr_type(var))
                    || ASR::is_a<ASR::SymbolicExpression_t>(*ASRUtils::expr_type(var)));
        }

        static inline bool is_aggregate_or_array_type(ASR::ttype_t* type) {
            return (ASR::is_a<ASR::StructType_t>(
                        *ASRUtils::type_get_past_allocatable_pointer(type))
                    || ASRUtils::is_array(type)
                    || ASR::is_a<ASR::SymbolicExpression_t>(*type));
        }

        // Whether a function result of type `type` is returned through a
        // dummy argument, the subroutine_from_function pass making the
        // function a subroutine: array, derived type, polymorphic, string
        // and every allocatable result, including an allocatable scalar of
        // an intrinsic type. The caller gets an allocatable result in an
        // allocatable variable, whose value it can reference or assign like
        // that of any other variable, and which it deallocates.
        static inline bool is_result_returned_through_argument(ASR::ttype_t* type) {
            return is_non_primitive_return_type(type) ||
                is_aggregate_or_array_type(type) ||
                ASRUtils::is_allocatable(type);
        }

        static inline bool is_result_returned_through_argument(ASR::expr_t* result) {
            return is_result_returned_through_argument(ASRUtils::expr_type(result));
        }


        static inline bool is_symbolic_list_type(ASR::expr_t* var) {
            if (ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(var))) {
                ASR::List_t *list = ASR::down_cast<ASR::List_t>(ASRUtils::expr_type(var));
                return (list->m_type->type == ASR::ttypeType::SymbolicExpression);
            }
            return false;
        }

        static inline void allocate_res_var(Allocator& al, ASR::FunctionCall_t* x, Vec<ASR::call_arg_t> &new_args,
                            ASR::expr_t* result_var_, Vec<ASR::stmt_t*>& pass_result, std::vector<int> map) {
            ASR::expr_t* func_call_merge = nullptr;
            ASR::Function_t* sum = ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(x->m_name));
            ASR::symbol_t* res = sum->m_symtab->resolve_symbol("result");
            if (res) {
                ASR::ttype_t* type = ASRUtils::duplicate_type(al, x->m_type);
                ASR::Array_t* res_arr = ASR::down_cast<ASR::Array_t>(type);
                for (size_t i = 0; i < res_arr->n_dims; i++) {
                    if (ASR::is_a<ASR::FunctionCall_t>(*res_arr->m_dims[i].m_length)) {
                        func_call_merge = res_arr->m_dims[i].m_length;
                        ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(func_call_merge);
                        if (ASR::is_a<ASR::ArraySize_t>(*func_call->m_args[0].m_value)) {
                            ASR::ArraySize_t *array_size = ASR::down_cast<ASR::ArraySize_t>(func_call->m_args[0].m_value);
                            if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*new_args[map[0]].m_value)) {
                                array_size->m_v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(new_args[map[0]].m_value)->m_arg;
                            } else {
                                array_size->m_v = new_args[map[0]].m_value;
                            }
                            func_call->m_args[0].m_value = ASRUtils::EXPR((ASR::asr_t*) array_size);
                        }
                        if (ASR::is_a<ASR::ArraySize_t>(*func_call->m_args[1].m_value)) {
                            ASR::ArraySize_t *array_size = ASR::down_cast<ASR::ArraySize_t>(func_call->m_args[1].m_value);
                            if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*new_args[map[1]].m_value))
                                array_size->m_v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(new_args[map[1]].m_value)->m_arg;
                            else {
                                array_size->m_v = new_args[map[1]].m_value;
                            }
                            func_call->m_args[1].m_value = ASRUtils::EXPR((ASR::asr_t*) array_size);
                        }
                        if (ASR::is_a<ASR::IntegerCompare_t>(*func_call->m_args[2].m_value)) {
                            ASR::IntegerCompare_t *integer_compare = ASR::down_cast<ASR::IntegerCompare_t>(func_call->m_args[2].m_value);
                            integer_compare->m_right = new_args[map[2]].m_value;
                            func_call->m_args[2].m_value = ASRUtils::EXPR((ASR::asr_t*) integer_compare);
                        }
                        res_arr->m_dims[i].m_length = func_call_merge;
                    }
                }
                if (func_call_merge) {
                    // allocate result array
                    Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(al, 1);
                    ASR::alloc_arg_t alloc_arg; alloc_arg.loc = x->base.base.loc;
                    alloc_arg.m_a = result_var_; alloc_arg.m_len_expr = nullptr;
                    alloc_arg.m_type = nullptr; alloc_arg.m_dims = ASRUtils::dimensions_copy(al, res_arr->m_dims, res_arr->n_dims);
                    alloc_arg.n_dims = res_arr->n_dims; alloc_arg.m_sym_subclass = nullptr;
                    alloc_arg.m_codims = nullptr; alloc_arg.n_codims = 0;
                    alloc_args.push_back(al, alloc_arg);

                    ASR::stmt_t* allocate_stmt = ASRUtils::STMT(ASR::make_Allocate_t(al,
                                            x->base.base.loc, alloc_args.p, alloc_args.n, nullptr, nullptr, nullptr));
                    pass_result.push_back(al, allocate_stmt);
                }
            }
        }

        static inline ASR::expr_t* get_actual_arg_(ASR::expr_t* arg, Vec<ASR::call_arg_t>& func_call_args, Vec<ASR::expr_t*> actual_args) {
            if (!ASR::is_a<ASR::Var_t>(*arg)) return arg;
            std::string arg_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(arg)->m_v);
            for (size_t i = 0; i < func_call_args.size(); i++) {
                ASR::expr_t* func_arg = func_call_args[i].m_value;
                if (func_arg == nullptr) {
                    continue;
                }
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*func_arg)) {
                    func_arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(func_arg)->m_arg;
                }
                if (ASR::is_a<ASR::Var_t>(*func_arg)) {
                    std::string func_arg_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(func_arg)->m_v);
                    if (arg_name == func_arg_name) {
                        return actual_args[i];
                    }
                }
            }
            return arg;
        }

        template <class StructType>
        class PassVisitor: public ASR::ASRPassBaseWalkVisitor<StructType> {

            private:

                StructType& self() { return static_cast<StructType&>(*this); }

            public:

                bool asr_changed, retain_original_stmt = false,
                    remove_original_stmt = false;
                Allocator& al;
                Vec<ASR::stmt_t*> pass_result;

                PassVisitor(Allocator& al_, SymbolTable* current_scope_): al{al_}
                {
                    this->current_scope = current_scope_;
                    pass_result.n = 0;
                }

                // A statement list nested in a compound statement (the body
                // of an IF or a loop) is transformed while that statement is
                // being visited. What the last statement of the nested list
                // asked for itself must not be taken for what the enclosing
                // statement asks for, or removing that last statement would
                // remove the whole enclosing statement as well, so the
                // enclosing statement's requests are restored afterwards.
                void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
                    bool enclosing_retain = retain_original_stmt;
                    bool enclosing_remove = remove_original_stmt;
                    Vec<ASR::stmt_t*> body;
                    body.reserve(al, n_body);
                    if (pass_result.size() > 0) {
                        asr_changed = true;
                        for (size_t j=0; j < pass_result.size(); j++) {
                            body.push_back(al, pass_result[j]);
                        }
                        pass_result.n = 0;
                    }
                    for (size_t i=0; i<n_body; i++) {
                        // Not necessary after we check it after each visit_stmt in every
                        // visitor method:
                        pass_result.n = 0;
                        retain_original_stmt = false;
                        remove_original_stmt = false;
                        self().visit_stmt(*m_body[i]);
                        if (pass_result.size() > 0) {
                            asr_changed = true;
                            for (size_t j=0; j < pass_result.size(); j++) {
                                body.push_back(al, pass_result[j]);
                            }
                            if( retain_original_stmt ) {
                                body.push_back(al, m_body[i]);
                                retain_original_stmt = false;
                            }
                            pass_result.n = 0;
                        } else if(!remove_original_stmt) {
                            body.push_back(al, m_body[i]);
                        }
                    }
                    m_body = body.p;
                    n_body = body.size();
                    retain_original_stmt = enclosing_retain;
                    remove_original_stmt = enclosing_remove;
                }

                void visit_Program(const ASR::Program_t &x) {
                    // FIXME: this is a hack, we need to pass in a non-const `x`,
                    // which requires to generate a TransformVisitor.
                    ASR::Program_t &xx = const_cast<ASR::Program_t&>(x);
                    SymbolTable* current_scope_copy = this->current_scope;
                    this->current_scope = xx.m_symtab;
                    transform_stmts(xx.m_body, xx.n_body);

                    // Transform nested functions and subroutines
                    for (auto &item : x.m_symtab->get_scope()) {
                        if (ASR::is_a<ASR::Function_t>(*item.second)) {
                            ASR::Function_t *s = ASR::down_cast<ASR::Function_t>(item.second);
                            self().visit_Function(*s);
                        }
                        if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
                            ASR::AssociateBlock_t *s = ASR::down_cast<ASR::AssociateBlock_t>(item.second);
                            self().visit_AssociateBlock(*s);
                        }
                        if (ASR::is_a<ASR::Block_t>(*item.second)) {
                            ASR::Block_t *s = ASR::down_cast<ASR::Block_t>(item.second);
                            self().visit_Block(*s);
                        }
                    }
                    this->current_scope = current_scope_copy;
                }

                void visit_Function(const ASR::Function_t &x) {
                    // FIXME: this is a hack, we need to pass in a non-const `x`,
                    // which requires to generate a TransformVisitor.
                    ASR::Function_t &xx = const_cast<ASR::Function_t&>(x);
                    SymbolTable* current_scope_copy = this->current_scope;
                    this->current_scope = xx.m_symtab;
                    self().visit_ttype(*x.m_function_signature);
                    for (size_t i=0; i<x.n_args; i++) {
                        self().visit_expr(*x.m_args[i]);
                    }
                    transform_stmts(xx.m_body, xx.n_body);

                    if (x.m_return_var) {
                        self().visit_expr(*x.m_return_var);
                    }

                    for (auto &item : x.m_symtab->get_scope()) {
                        if (ASR::is_a<ASR::Function_t>(*item.second)) {
                            ASR::Function_t *s = ASR::down_cast<ASR::Function_t>(item.second);
                            self().visit_Function(*s);
                        }
                        if (ASR::is_a<ASR::Block_t>(*item.second)) {
                            ASR::Block_t *s = ASR::down_cast<ASR::Block_t>(item.second);
                            self().visit_Block(*s);
                        }
                        if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
                            ASR::AssociateBlock_t *s = ASR::down_cast<ASR::AssociateBlock_t>(item.second);
                            self().visit_AssociateBlock(*s);
                        }
                    }
                    this->current_scope = current_scope_copy;
                }

        };

        template <class StructType>
        class SkipOptimizationFunctionVisitor: public PassVisitor<StructType> {

            public:

                SkipOptimizationFunctionVisitor(Allocator& al_): PassVisitor<StructType>(al_, nullptr) {
                }

                void visit_Function(const ASR::Function_t &x) {
                    if( ASRUtils::is_intrinsic_optimization<ASR::Function_t>(&x) ) {
                        return ;
                    }
                    PassUtils::PassVisitor<StructType>::visit_Function(x);
                }

        };

        class UpdateDependenciesVisitor : public ASR::BaseWalkVisitor<UpdateDependenciesVisitor> {

            private:

                SetChar function_dependencies;
                SetChar module_dependencies;
                SetChar deferred_module_dependencies;
                SetChar variable_dependencies;
                Allocator& al;
                bool fill_function_dependencies;
                bool fill_module_dependencies;
                bool fill_variable_dependencies;
                bool _return_var_or_intent_out = false;
                SymbolTable* current_scope;
                const ASR::Module_t* current_module = nullptr;
                std::string current_name;
                std::unordered_set<const ASR::StructType_t*> visited_struct_types_;

            public:

                UpdateDependenciesVisitor(Allocator &al_)
                : al(al_), fill_function_dependencies(false),
                fill_module_dependencies(false),
                fill_variable_dependencies(false)
                {
                    function_dependencies.n = 0;
                    module_dependencies.n = 0;
                    deferred_module_dependencies.n = 0;
                    variable_dependencies.n = 0;
                    current_scope = nullptr;
                }

                void visit_Function(const ASR::Function_t& x) {
                    ASR::Function_t& xx = const_cast<ASR::Function_t&>(x);
                    SymbolTable* current_scope_copy = current_scope;
                    current_scope = xx.m_symtab;
                    SetChar function_dependencies_copy;
                    function_dependencies_copy.from_pointer_n_copy(al, function_dependencies.p, function_dependencies.size());
                    function_dependencies.n = 0;
                    function_dependencies.reserve(al, 1);
                    bool fill_function_dependencies_copy = fill_function_dependencies;
                    fill_function_dependencies = true;
                    std::unordered_set<const ASR::StructType_t*> saved_struct_types;
                    saved_struct_types.swap(this->visited_struct_types_);
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_Function(x);
                    this->visited_struct_types_.swap(saved_struct_types);
                    xx.m_dependencies = function_dependencies.p;
                    xx.n_dependencies = function_dependencies.size();
                    fill_function_dependencies = fill_function_dependencies_copy;
                    function_dependencies.from_pointer_n_copy(al,
                        function_dependencies_copy.p,
                        function_dependencies_copy.size()
                    );
                    current_scope = current_scope_copy;
                }

                void visit_Program(const ASR::Program_t& x){
                    SymbolTable* current_scope_copy = current_scope;
                    current_scope = x.m_symtab;
                    std::unordered_set<const ASR::StructType_t*> saved_struct_types;
                    saved_struct_types.swap(this->visited_struct_types_);
                    BaseWalkVisitor::visit_Program(x);
                    this->visited_struct_types_.swap(saved_struct_types);
                    current_scope = current_scope_copy;
                }

                void visit_StructType(const ASR::StructType_t& x) {
                    if (!this->visited_struct_types_.insert(&x).second) return;
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_StructType(x);
                }

                void visit_Module(const ASR::Module_t& x) {
                    SymbolTable *parent_symtab = current_scope;
                    const ASR::Module_t* current_module_copy = current_module;
                    current_scope = x.m_symtab;
                    current_module = &x;
                    ASR::Module_t& xx = const_cast<ASR::Module_t&>(x);
                    module_dependencies.n = 0;
                    module_dependencies.reserve(al, 1);
                    deferred_module_dependencies.n = 0;
                    deferred_module_dependencies.reserve(al, 1);
                    bool fill_module_dependencies_copy = fill_module_dependencies;
                    fill_module_dependencies = true;
                    std::unordered_set<const ASR::StructType_t*> saved_struct_types;
                    saved_struct_types.swap(this->visited_struct_types_);
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_Module(x);
                    this->visited_struct_types_.swap(saved_struct_types);
                    for( size_t i = 0; i < xx.n_dependencies; i++ ) {
                        module_dependencies.push_back(al, xx.m_dependencies[i]);
                    }
                    for( size_t i = 0; i < deferred_module_dependencies.size(); i++ ) {
                        module_dependencies.push_back(al, deferred_module_dependencies.p[i]);
                    }
                    xx.n_dependencies = module_dependencies.size();
                    xx.m_dependencies = module_dependencies.p;
                    fill_module_dependencies = fill_module_dependencies_copy;
                    current_module = current_module_copy;
                    current_scope = parent_symtab;
                }

                void visit_Variable(const ASR::Variable_t& x) {
                    std::string current_name_copy = current_name;
                    current_name = x.m_name;
                    ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
                    variable_dependencies.n = 0;
                    variable_dependencies.reserve(al, 1);
                    bool fill_variable_dependencies_copy = fill_variable_dependencies;
                    fill_variable_dependencies = true;
                    _return_var_or_intent_out = (x.m_intent == ASR::intentType::Out ||
                                                x.m_intent == ASR::intentType::ReturnVar ||
                                                x.m_intent == ASR::intentType::InOut);
                    std::unordered_set<const ASR::StructType_t*> saved_struct_types;
                    saved_struct_types.swap(this->visited_struct_types_);
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_Variable(x);
                    this->visited_struct_types_.swap(saved_struct_types);
                    _return_var_or_intent_out = false;
                    xx.n_dependencies = variable_dependencies.size();
                    xx.m_dependencies = variable_dependencies.p;
                    fill_variable_dependencies = fill_variable_dependencies_copy;
                    current_name = current_name_copy;
                }

                void visit_Var(const ASR::Var_t& x) {
                    if( fill_variable_dependencies && ASRUtils::symbol_name(x.m_v) != current_name ) {
                        variable_dependencies.push_back(al, ASRUtils::symbol_name(x.m_v));
                    }
                }

                void add_external_module_dependency(ASR::symbol_t* sym) {
                    if( !fill_module_dependencies || !ASR::is_a<ASR::ExternalSymbol_t>(*sym) ) {
                        return;
                    }
                    ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
                    ASR::symbol_t* owner = ASRUtils::get_asr_owner(ext->m_external);
                    if( owner && ASR::is_a<ASR::Module_t>(*owner) ) {
                        if( ASR::down_cast<ASR::Module_t>(owner) != current_module ) {
                            module_dependencies.push_back(al, ext->m_module_name);
                        }
                        return;
                    }
                    ASR::Module_t* ext_mod = ASRUtils::get_sym_module(ext->m_external);
                    if( ext_mod != nullptr && ext_mod != current_module ) {
                        deferred_module_dependencies.push_back(al, ext_mod->m_name);
                    }
                    if( ASR::is_a<ASR::StructMethodDeclaration_t>(*ext->m_external) ) {
                        ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::StructMethodDeclaration_t>(ext->m_external)->m_proc);
                        ASR::Module_t* proc_mod = proc ? ASRUtils::get_sym_module(proc) : nullptr;
                        if( proc_mod != nullptr && proc_mod != current_module ) {
                            deferred_module_dependencies.push_back(al, proc_mod->m_name);
                        }
                    }
                }

                void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                    if(fill_variable_dependencies){
                        variable_dependencies.push_back(al, ASRUtils::symbol_name(x.m_name));
                    }
                    if (fill_function_dependencies) {
                        ASR::symbol_t* asr_owner_sym = nullptr;
                        if (current_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner)) {
                            asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner);
                        }

                        SymbolTable* temp_scope = current_scope;

                        if (asr_owner_sym &&
                            !ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name) &&
                            !ASR::is_a<ASR::Variable_t>(*x.m_name)) {
                            while (temp_scope->parent && temp_scope->asr_owner &&
                                   ASR::is_a<ASR::symbol_t>(*temp_scope->asr_owner)) {
                                ASR::symbol_t* temp_owner_sym =
                                    ASR::down_cast<ASR::symbol_t>(temp_scope->asr_owner);
                                if (!ASR::is_a<ASR::AssociateBlock_t>(*temp_owner_sym) &&
                                    !ASR::is_a<ASR::Block_t>(*temp_owner_sym)) {
                                    break;
                                }
                                temp_scope = temp_scope->parent;
                            }
                            if (!ASRUtils::is_scope_between(ASRUtils::symbol_parent_symtab(x.m_name),
                                    current_scope, temp_scope)) {
                                function_dependencies.push_back(al, ASRUtils::symbol_name(x.m_name));
                            }
                        }

                        if (_return_var_or_intent_out && temp_scope->get_counter() != ASRUtils::symbol_parent_symtab(x.m_name)->get_counter() &&
                            !ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name)) {
                            function_dependencies.push_back(al, ASRUtils::symbol_name(x.m_name));
                        }
                    }
                    add_external_module_dependency(x.m_name);
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_FunctionCall(x);
                }

                // Records the function and module dependencies that a call to
                // `name` as a subroutine introduces in the current scope.
                void add_subroutine_call_dependencies(ASR::symbol_t* name) {
                    if (fill_function_dependencies) {
                        ASR::symbol_t* asr_owner_sym = nullptr;
                        if (current_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner)) {
                            asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner);
                        }

                        SymbolTable* temp_scope = current_scope;

                        if (asr_owner_sym &&
                            !ASR::is_a<ASR::ExternalSymbol_t>(*name) &&
                            !ASR::is_a<ASR::Variable_t>(*name)) {
                            while (temp_scope->parent && temp_scope->asr_owner &&
                                   ASR::is_a<ASR::symbol_t>(*temp_scope->asr_owner)) {
                                ASR::symbol_t* temp_owner_sym =
                                    ASR::down_cast<ASR::symbol_t>(temp_scope->asr_owner);
                                if (!ASR::is_a<ASR::AssociateBlock_t>(*temp_owner_sym) &&
                                    !ASR::is_a<ASR::Block_t>(*temp_owner_sym)) {
                                    break;
                                }
                                temp_scope = temp_scope->parent;
                            }
                            if (!ASRUtils::is_scope_between(ASRUtils::symbol_parent_symtab(name),
                                    current_scope, temp_scope)) {
                                function_dependencies.push_back(al, ASRUtils::symbol_name(name));
                            }
                        }
                    }

                    add_external_module_dependency(name);
                }

                void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
                    add_subroutine_call_dependencies(x.m_name);
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_SubroutineCall(x);
                }

                void visit_StringFormat(const ASR::StringFormat_t& x) {
                    for (size_t i = 0; i < x.n_dtio_bindings; i++) {
                        add_subroutine_call_dependencies(x.m_dtio_bindings[i].m_procedure);
                    }
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_StringFormat(x);
                }

                void visit_BlockCall(const ASR::BlockCall_t& x) {
                    SymbolTable *parent_symtab = current_scope;
                    ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
                    current_scope = block->m_symtab;
                    for (size_t i=0; i<block->n_body; i++) {
                        visit_stmt(*(block->m_body[i]));
                    }
                    current_scope = parent_symtab;
                }

                void visit_AssociateBlock(const ASR::AssociateBlock_t& x) {
                    SymbolTable *parent_symtab = current_scope;
                    current_scope = x.m_symtab;
                    for (auto &a : x.m_symtab->get_scope()) {
                        this->visit_symbol(*a.second);
                    }
                    for (size_t i=0; i<x.n_body; i++) {
                        visit_stmt(*x.m_body[i]);
                    }
                    current_scope = parent_symtab;
                }

                void visit_Block(const ASR::Block_t& x) {
                    SymbolTable *parent_symtab = current_scope;
                    current_scope = x.m_symtab;
                    for (auto &a : x.m_symtab->get_scope()) {
                        this->visit_symbol(*a.second);
                    }
                    for (size_t i=0; i<x.n_body; i++) {
                        visit_stmt(*x.m_body[i]);
                    }
                    current_scope = parent_symtab;
                }

                void visit_Assignment(const ASR::Assignment_t& x) {
                    ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
                    ASR::expr_t* a_target = xx.m_target;
                    bool is_allocatable = ASRUtils::is_allocatable(a_target);
                    if ( ASR::is_a<ASR::StructInstanceMember_t>(*a_target) ) {
                        ASR::StructInstanceMember_t* a_target_struct = ASR::down_cast<ASR::StructInstanceMember_t>(a_target);
                        is_allocatable |= ASRUtils::is_allocatable(a_target_struct->m_v);
                    }
                    xx.m_realloc_lhs &= is_allocatable;
                    BaseWalkVisitor<UpdateDependenciesVisitor>::visit_Assignment(x);
                }
            // TODO: Uncomment the following in LFortran
            /*
                template <typename T>
                void visit_UserDefinedType(const T& x) {
                    T& xx = const_cast<T&>(x);
                    SetChar vec; vec.reserve(al, 1);
                    for( auto itr: x.m_symtab->get_scope() ) {
                        ASR::ttype_t* type = ASRUtils::extract_type(
                            ASRUtils::symbol_type(itr.second));
                        if( ASR::is_a<ASR::StructType_t>(*type) ) {
                            ASR::StructType_t* struct_t = ASR::down_cast<ASR::StructType_t>(type);
                            vec.push_back(al, ASRUtils::symbol_name(struct_t->m_derived_type));
                        } else if( ASR::is_a<ASR::EnumType_t>(*type) ) {
                            ASR::EnumType_t* enum_t = ASR::down_cast<ASR::EnumType_t>(type);
                            vec.push_back(al, ASRUtils::symbol_name(enum_t->m_enum_type));
                        }
                    }
                    xx.m_dependencies = vec.p;
                    xx.n_dependencies = vec.size();
                }

                void visit_Struct(const ASR::Struct_t& x) {
                    visit_UserDefinedType(x);
                }

                void visit_Union(const ASR::Union_t& x) {
                    visit_UserDefinedType(x);
                }
            */
        };

    namespace ReplacerUtils {
        /*
        F2018 7.5.10: if the data source `source` of an allocatable
        component is an unallocated allocatable object, the component
        of the constructed value is unallocated. When `source` is an
        allocatable variable or component, returns

            if (allocated(source)) then
                assign ! component = source
            else
                deallocate(component) ! only if allocated
            end if

        otherwise returns `assign` unchanged.
        */
        ASR::stmt_t* guard_allocatable_component_assignment(Allocator& al,
            const Location& loc, ASR::expr_t* source, ASR::expr_t* component,
            ASR::stmt_t* assign);

        template <typename T>
        void replace_StructConstructor(ASR::StructConstructor_t* x,
            T* replacer, bool inside_symtab, bool& remove_original_statement,
            Vec<ASR::stmt_t*>* result_vec,
            bool perform_cast=false,
            ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr,
            bool realloc_lhs=false) {
            if( replacer->result_var == nullptr ) {
                std::string result_var_name = replacer->current_scope->get_unique_name("temp_struct_var__");
                replacer->result_var = PassUtils::create_auxiliary_variable(x->base.base.loc,
                                    result_var_name, replacer->al, replacer->current_scope, x->m_type,
                                    ASR::Local, x->m_dt_sym, nullptr);
                if( !inside_symtab ) {
                    ASR::asr_t* owner = replacer->current_scope->asr_owner;
                    bool valid_temp_owner = owner != nullptr && (
                        owner->type == ASR::asrType::unit ||
                        (ASR::is_a<ASR::symbol_t>(*owner) && (
                            ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                            ASR::is_a<ASR::Program_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                            ASR::is_a<ASR::Block_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                            ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(owner)))));
                    if( valid_temp_owner ) {
                        ASR::down_cast<ASR::Variable_t>(
                            ASR::down_cast<ASR::Var_t>(replacer->result_var)->m_v)
                            ->m_storage = ASR::storage_typeType::TemporaryValue;
                    }
                }
                *replacer->current_expr = replacer->result_var;
            } else {
                if( inside_symtab ) {
                    *replacer->current_expr = nullptr;
                } else {
                    remove_original_statement = true;
                }
            }
            if( x->n_args == 0 ) {
                replacer->result_var = nullptr;
                return;
            }

            std::deque<ASR::symbol_t*> constructor_arg_syms;
            ASR::Struct_t* dt_dertype = ASR::down_cast<ASR::Struct_t>(
                                            ASRUtils::symbol_get_past_external(x->m_dt_sym));
            while( dt_dertype ) {
                for( int i = (int) dt_dertype->n_members - 1; i >= 0; i-- ) {
                    constructor_arg_syms.push_front(
                        dt_dertype->m_symtab->get_symbol(
                            dt_dertype->m_members[i]));
                }
                if( dt_dertype->m_parent != nullptr ) {
                    ASR::symbol_t* dt_der_sym = ASRUtils::symbol_get_past_external(
                                            dt_dertype->m_parent);
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::Struct_t>(*dt_der_sym));
                    dt_dertype = ASR::down_cast<ASR::Struct_t>(dt_der_sym);
                } else {
                    dt_dertype = nullptr;
                }
            }
            LCOMPILERS_ASSERT(constructor_arg_syms.size() == x->n_args);

            // A reference to `member` of `base`. `base` is the object this
            // constructor writes into, or, for a nested constructor argument,
            // the object that encloses it.
            auto member_ref = [&](ASR::expr_t* base, ASR::symbol_t* member) {
                ASR::symbol_t* base_sym = nullptr;
                if (ASR::is_a<ASR::Var_t>(*base)) {
                    base_sym = ASR::down_cast<ASR::Var_t>(base)->m_v;
                }
                return ASRUtils::EXPR(ASRUtils::getStructInstanceMember_t(
                    replacer->al, x->base.base.loc, (ASR::asr_t*) base,
                    base_sym, member, replacer->current_scope));
            };

            // F2018 7.5.10: a component with no corresponding
            // component-data-source has, in the value the constructor builds,
            // the status of an unallocated allocatable. The target of an
            // assignment takes that value, so such a component must not keep
            // whatever the target held before. The components are collected
            // here and released after the ones this constructor gives a value
            // to, so an argument can still read the target's previous value.
            // That holds within one constructor; an argument that is itself a
            // constructor releases its own omitted components when it is
            // lowered, which is before the arguments after it are assigned.
            Vec<ASR::expr_t*> omitted_components;
            omitted_components.reserve(replacer->al, x->n_args);

            for( size_t i = 0; i < x->n_args; i++ ) {
                ASR::symbol_t* member = constructor_arg_syms[i];
                if( x->m_args[i].m_value == nullptr ) {
                    // A variable's initializer is stored, not assigned, so
                    // there is no previous value to reset there. A component
                    // that is not allocatable reaches this lowering with a
                    // value: the frontend requires a data source or a default
                    // for it (a pointer component's `=> null()` counts, and an
                    // omitted derived-type component whose type has default
                    // initialization or allocatable components is filled in as
                    // a nested StructConstructor whose own omitted allocatable
                    // components are deallocated when it is lowered).
                    if( inside_symtab || !ASRUtils::is_allocatable(
                            ASRUtils::symbol_type(member)) ) {
                        continue ;
                    }
                    omitted_components.push_back(replacer->al,
                        member_ref(replacer->result_var, member));
                    continue ;
                }
                if( ASR::is_a<ASR::StructConstructor_t>(*x->m_args[i].m_value) ) {
                    ASR::expr_t* result_var_copy = replacer->result_var;
                    replacer->result_var = member_ref(result_var_copy, member);
                    ASR::expr_t** current_expr_copy = replacer->current_expr;
                    replacer->current_expr = &(x->m_args[i].m_value);
                    replacer->replace_expr(x->m_args[i].m_value);
                    replacer->current_expr = current_expr_copy;
                    replacer->result_var = result_var_copy;
                } else {
                    ASR::expr_t* derived_ref = member_ref(
                        replacer->result_var, member);
                    ASR::expr_t* x_m_args_i = x->m_args[i].m_value;
                    if( perform_cast ) {
                        LCOMPILERS_ASSERT(casted_type != nullptr);
                        x_m_args_i = ASRUtils::EXPR(ASR::make_Cast_t(replacer->al, x->base.base.loc,
                            x_m_args_i, cast_kind, casted_type, nullptr, nullptr));
                    }
                    ASR::stmt_t* assign;
                    if (ASRUtils::is_pointer(ASRUtils::expr_type(derived_ref))) {
                        assign = ASRUtils::STMT(ASRUtils::make_Associate_t_util(replacer->al,
                                                    x->base.base.loc, derived_ref, x_m_args_i));
                    } else {
                        bool member_is_allocatable =
                            ASRUtils::is_allocatable(ASRUtils::expr_type(derived_ref));
                        bool member_realloc = realloc_lhs || member_is_allocatable;
                        assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al,
                                                    x->base.base.loc, derived_ref,
                                                    x_m_args_i, nullptr, member_realloc, false));
                        if( member_is_allocatable ) {
                            assign = guard_allocatable_component_assignment(
                                replacer->al, x->base.base.loc,
                                x->m_args[i].m_value, derived_ref, assign);
                        }
                    }
                    result_vec->push_back(replacer->al, assign);
                }
            }
            if( omitted_components.size() > 0 ) {
                result_vec->push_back(replacer->al, ASRUtils::STMT(
                    ASR::make_ImplicitDeallocate_t(replacer->al,
                        x->base.base.loc, omitted_components.p,
                        omitted_components.size())));
            }
            replacer->result_var = nullptr;
        }

        void visit_ArrayConstructor(ASR::ArrayConstructor_t* x, Allocator& al,
            ASR::expr_t* arr_var, Vec<ASR::stmt_t*>* result_vec,
            ASR::expr_t* idx_var, SymbolTable* current_scope,
            bool perform_cast, ASR::cast_kindType cast_kind,
            ASR::ttype_t* casted_type);

        static inline void create_do_loop(Allocator& al, ASR::ImpliedDoLoop_t* idoloop,
        ASR::expr_t* arr_var, Vec<ASR::stmt_t*>* result_vec, SymbolTable*& current_scope,
        ASR::expr_t* arr_idx=nullptr, bool perform_cast=false,
        ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
        ASR::ttype_t* casted_type=nullptr) {
            // The variable of an implied DO in an array constructor is a
            // variable of its own (F2023 19.4), and that of an I/O implied DO
            // keeps its final value (F2023 12.6.3), so the loop simply
            // assigns the variable.
            const Location& loc = idoloop->m_var->base.loc;

            ASR::do_loop_head_t head;
            head.m_v = idoloop->m_var;
            head.m_start = idoloop->m_start;
            head.m_end = idoloop->m_end;
            head.m_increment = idoloop->m_increment;
            head.loc = head.m_v->base.loc;
            Vec<ASR::stmt_t*> doloop_body;
            doloop_body.reserve(al, 1);
            ASR::ttype_t *_type = ASRUtils::expr_type(idoloop->m_start);
            ASR::expr_t* const_1 = ASRUtils::make_IntegerConstant_util(al, arr_var->base.loc, 1, _type);
            ASR::expr_t *const_n, *offset, *num_grps, *grp_start;
            const_n = offset = num_grps = grp_start = nullptr;
            if( arr_idx == nullptr ) {
                const_n = ASRUtils::make_IntegerConstant_util(al, arr_var->base.loc, idoloop->n_values, _type);
                offset = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, arr_var->base.loc, idoloop->m_var,
                            ASR::binopType::Sub, idoloop->m_start, _type, nullptr));
                num_grps = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, arr_var->base.loc, offset,
                                ASR::binopType::Mul, const_n, _type, nullptr));
                grp_start = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, arr_var->base.loc, num_grps,
                                ASR::binopType::Add, const_1, _type, nullptr));
            }
            for( size_t i = 0; i < idoloop->n_values; i++ ) {
                Vec<ASR::array_index_t> args;
                ASR::array_index_t ai;
                ai.loc = arr_var->base.loc;
                ai.m_left = nullptr;
                if( arr_idx == nullptr ) {
                    ASR::expr_t* const_i = ASRUtils::make_IntegerConstant_util(al, arr_var->base.loc, i, _type);
                    ASR::expr_t* idx = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, arr_var->base.loc,
                                            grp_start, ASR::binopType::Add, const_i, _type, nullptr));
                    ai.m_right = idx;
                } else {
                    ai.m_right = arr_idx;
                }
                ai.m_step = nullptr;
                args.reserve(al, 1);
                args.push_back(al, ai);
                ASR::ttype_t* array_ref_type = ASRUtils::expr_type(arr_var);
                Vec<ASR::dimension_t> empty_dims;
                empty_dims.reserve(al, 1);
                array_ref_type = ASRUtils::duplicate_type(al, array_ref_type, &empty_dims);
                ASR::expr_t* array_ref = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, arr_var->base.loc,
                                            arr_var, args.p, args.size(),
                                            ASRUtils::type_get_past_pointer(
                                                ASRUtils::type_get_past_allocatable(array_ref_type)),
                                            ASR::arraystorageType::RowMajor, nullptr));
                if( ASR::is_a<ASR::ImpliedDoLoop_t>(*idoloop->m_values[i]) ) {
                    create_do_loop(al, ASR::down_cast<ASR::ImpliedDoLoop_t>(idoloop->m_values[i]),
                                   arr_var, &doloop_body, current_scope, arr_idx, perform_cast, cast_kind, casted_type);
                } else if( ASR::is_a<ASR::ArrayConstructor_t>(*idoloop->m_values[i]) ) {
                    ASR::ArrayConstructor_t* array_constructor = ASR::down_cast<ASR::ArrayConstructor_t>(idoloop->m_values[i]);
                    visit_ArrayConstructor(array_constructor, al, arr_var, &doloop_body,
                                           arr_idx, current_scope, perform_cast, cast_kind, casted_type);
                } else if( arr_idx != nullptr && ASRUtils::is_array(ASRUtils::expr_type(idoloop->m_values[i])) ) {
                    ASR::expr_t* curr_init = idoloop->m_values[i];
                    ASR::ttype_t* curr_init_type = ASRUtils::expr_type(curr_init);
                    int n_dims = ASRUtils::extract_n_dims_from_ttype(curr_init_type);
                    if (n_dims > 1 && (ASR::is_a<ASR::Var_t>(*curr_init) ||
                            ASR::is_a<ASR::StructInstanceMember_t>(*curr_init))) {
                        Vec<ASR::expr_t*> idx_vars_local;
                        PassUtils::create_idx_vars(idx_vars_local, n_dims, loc, al, current_scope, "_t");
                        Vec<ASR::stmt_t*> inner_body;
                        ASR::stmt_t* inner_doloop = nullptr;
                        for (int di = 0; di < n_dims; di++) {
                            ASR::do_loop_head_t head;
                            head.m_v = idx_vars_local[di];
                            head.m_start = PassUtils::get_bound(curr_init, di + 1, "lbound", al);
                            head.m_end = PassUtils::get_bound(curr_init, di + 1, "ubound", al);
                            head.m_increment = nullptr;
                            head.loc = head.m_v->base.loc;
                            inner_body.reserve(al, 1);
                            if (inner_doloop == nullptr) {
                                ASR::expr_t* ref = PassUtils::create_array_ref(curr_init, idx_vars_local, al,
                                    current_scope, perform_cast, cast_kind, casted_type);
                                ASR::expr_t* res = PassUtils::create_array_ref(arr_var, arr_idx, al, current_scope);
                                ASR::stmt_t* assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                                    al, loc, res, ref, nullptr, false, false));
                                inner_body.push_back(al, assign);
                                ASR::expr_t* one = ASRUtils::make_IntegerConstant_util(
                                    al, loc, 1, ASRUtils::expr_type(arr_idx));
                                ASR::expr_t* increment = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                                    al, loc, arr_idx, ASR::binopType::Add, one,
                                    ASRUtils::expr_type(arr_idx), nullptr));
                                ASR::stmt_t* inc_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                                    al, loc, arr_idx, increment, nullptr, false, false));
                                inner_body.push_back(al, inc_stmt);
                            } else {
                                inner_body.push_back(al, inner_doloop);
                            }
                            inner_doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head,
                                inner_body.p, inner_body.size(), nullptr, 0));
                        }
                        doloop_body.push_back(al, inner_doloop);
                    } else {
                    ASRUtils::ExprStmtDuplicator expr_duplicator(al);
                    ASR::expr_t* int32_one = ASRUtils::make_IntegerConstant_util(
                        al, loc, 1, ASRUtils::expr_type(arr_idx));
                    ASR::expr_t* start = arr_idx;
                    ASR::expr_t* curr_init_array_size = ASRUtils::get_size(
                        expr_duplicator.duplicate_expr(curr_init), al, false);
                    Vec<ASR::array_index_t> array_section_index;
                    array_section_index.reserve(al, 1);
                    ASR::array_index_t section_index; section_index.loc = loc;
                    ASR::expr_t* start_plus_size = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                        al, loc, start, ASR::binopType::Add, curr_init_array_size,
                        ASRUtils::expr_type(arr_idx), nullptr));
                    section_index.m_left = start;
                    section_index.m_right = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                        al, loc, start_plus_size, ASR::binopType::Sub, int32_one,
                        ASRUtils::expr_type(arr_idx), nullptr));
                    section_index.m_step = int32_one;
                    array_section_index.push_back(al, section_index);

                    ASR::dimension_t dimension;
                    dimension.loc = loc;
                    dimension.m_start = int32_one;
                    if( (ASRUtils::is_allocatable(ASRUtils::expr_type(curr_init)) ||
                        ASRUtils::is_pointer(ASRUtils::expr_type(curr_init)) ||
                        ASRUtils::is_dimension_empty(ASRUtils::expr_type(curr_init))) &&
                        (ASR::is_a<ASR::FunctionCall_t>(*curr_init) ||
                         ASR::is_a<ASR::RealBinOp_t>(*curr_init)) ) {
                        dimension.m_length = nullptr;
                    } else {
                        dimension.m_length = get_constructor_section_extent_for_type(curr_init, al);
                    }
                    Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
                    dims.push_back(al, dimension);
                    bool is_alloc_return_func = false;
                    if( dimension.m_length && ASR::is_a<ASR::ArraySize_t>(*dimension.m_length) ) {
                        ASR::ArraySize_t* array_size = ASR::down_cast<ASR::ArraySize_t>(dimension.m_length);
                        if( (ASR::is_a<ASR::FunctionCall_t>(*array_size->m_v) &&
                            ASRUtils::is_allocatable(array_size->m_v)) ||
                            ASR::is_a<ASR::IntrinsicArrayFunction_t>(*array_size->m_v) ) {
                            is_alloc_return_func = true;
                        }
                    }
                    ASR::ttype_t* section_type = ASRUtils::make_Array_t_util(al, loc,
                        ASRUtils::type_get_past_array(
                            ASRUtils::type_get_past_allocatable_pointer(
                                ASRUtils::expr_type(arr_var))),
                        dims.p, dims.size(), ASR::abiType::Source, false,
                        ASR::array_physical_typeType::DescriptorArray,
                        false, false, !is_alloc_return_func);
                    ASR::expr_t* res = ASRUtils::EXPR(ASR::make_ArraySection_t(
                        al, loc, arr_var, array_section_index.p, 1, section_type, nullptr));
                    ASR::expr_t* rhs = curr_init;
                    if (n_dims > 1) {
                        Vec<ASR::expr_t*> ac_args;
                        ac_args.reserve(al, 1);
                        ac_args.push_back(al, curr_init);
                        Vec<ASR::dimension_t> ac_dims;
                        ac_dims.reserve(al, 1);
                        ASR::dimension_t ac_dim;
                        ac_dim.loc = loc;
                        ac_dim.m_start = int32_one;
                        ac_dim.m_length = get_constructor_section_extent_for_type(curr_init, al);
                        ac_dims.push_back(al, ac_dim);
                        ASR::ttype_t* ac_type = ASRUtils::make_Array_t_util(
                            al, loc,
                            ASRUtils::extract_type(curr_init_type),
                            ac_dims.p, ac_dims.size());
                        rhs = ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(
                            al, loc, ac_args.p, ac_args.size(), ac_type,
                            ASR::arraystorageType::ColMajor));
                    }
                    ASR::stmt_t* doloop_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al,
                        arr_var->base.loc, res, rhs, nullptr, false, false));
                    doloop_body.push_back(al, doloop_stmt);
                    ASR::stmt_t* inc_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al,
                        arr_var->base.loc, arr_idx,
                        expr_duplicator.duplicate_expr(start_plus_size), nullptr, false, false));
                    doloop_body.push_back(al, inc_stmt);
                    }
                } else {
                    ASR::expr_t* idoloop_m_values_i = idoloop->m_values[i];
                    if( perform_cast ) {
                        LCOMPILERS_ASSERT(casted_type != nullptr);
                        idoloop_m_values_i = ASRUtils::EXPR(ASR::make_Cast_t(al, array_ref->base.loc,
                            idoloop_m_values_i, cast_kind, casted_type, nullptr, nullptr));
                    }
                    ASR::stmt_t* doloop_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, arr_var->base.loc,
                                                    array_ref, idoloop_m_values_i, nullptr, false, false));
                    doloop_body.push_back(al, doloop_stmt);
                    if( arr_idx != nullptr ) {
                        ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arr_var->base.loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, arr_var->base.loc, 4))));
                        ASR::expr_t* increment = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, arr_var->base.loc,
                                                    arr_idx, ASR::binopType::Add, one, ASRUtils::expr_type(arr_idx), nullptr));
                        ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, arr_var->base.loc,
                                                    arr_idx, increment, nullptr, false, false));
                        doloop_body.push_back(al, assign_stmt);
                    }
                }
            }
            ASR::stmt_t* doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, arr_var->base.loc,
                nullptr, head, doloop_body.p, doloop_body.size(), nullptr, 0));
            result_vec->push_back(al, doloop);
        }

        template <typename LOOP_BODY>
        static inline void create_do_loop(Allocator& al, const Location& loc,
            int value_rank, ASR::expr_t* value_array, Vec<ASR::expr_t*>& idx_vars,
            Vec<ASR::stmt_t*>& doloop_body, LOOP_BODY loop_body, SymbolTable* current_scope,
            Vec<ASR::stmt_t*>* result_vec) {
            PassUtils::create_idx_vars(idx_vars, value_rank, loc, al, current_scope, "_t");
            LCOMPILERS_ASSERT(value_rank == (int) idx_vars.size())

            ASR::stmt_t* doloop = nullptr;
            for( int i = 0; i < value_rank; i++ ) {
                // TODO: Add an If debug node to check if the lower and upper bounds of both the arrays are same.
                ASR::do_loop_head_t head;
                head.m_v = idx_vars[i];
                head.m_start = PassUtils::get_bound(value_array, i + 1, "lbound", al);
                head.m_end = PassUtils::get_bound(value_array, i + 1, "ubound", al);
                head.m_increment = nullptr;
                head.loc = head.m_v->base.loc;

                doloop_body.reserve(al, 1);
                if( doloop == nullptr ) {
                    loop_body();
                } else {
                    doloop_body.push_back(al, doloop);
                }
                doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head,
                    doloop_body.p, doloop_body.size(), nullptr, 0));
            }
            result_vec->push_back(al, doloop);
        }

        template <typename LOOP_BODY>
        static inline void create_do_loop(Allocator& al, const Location& loc,
            ASR::ArrayItem_t* array_item, Vec<ASR::expr_t*>& idx_vars, Vec<ASR::expr_t*>& temp_idx_vars,
            Vec<ASR::stmt_t*>& doloop_body, LOOP_BODY loop_body, SymbolTable* current_scope,
            Vec<ASR::stmt_t*>* result_vec) {
            int value_rank = checked_integer_cast<int>(array_item->n_args);
            PassUtils::create_idx_vars(idx_vars, value_rank, loc, al, current_scope, "_t");
            LCOMPILERS_ASSERT(value_rank == (int) idx_vars.size())
            temp_idx_vars.reserve(al, array_item->n_args);
            for( int i = 0; i < value_rank; i++ ) {
                if(ASRUtils::is_array(ASRUtils::expr_type(array_item->m_args[i].m_right))){
                    ASR::expr_t* ref = PassUtils::create_array_ref(array_item->m_args[i].m_right, idx_vars[i], al, current_scope);
                    temp_idx_vars.push_back(al, ref);
                } else {
                    temp_idx_vars.push_back(al, array_item->m_args[i].m_right);
                }
            }
            ASR::stmt_t* doloop = nullptr;
            for( int i = 0; i < value_rank; i++ ) {
                ASR::do_loop_head_t head;
                head.m_v = idx_vars[i];
                if(ASRUtils::is_array(ASRUtils::expr_type(array_item->m_args[i].m_right))) {
                    head.m_start = PassUtils::get_bound(array_item->m_args[i].m_right, 1, "lbound", al);
                    head.m_end = PassUtils::get_bound(array_item->m_args[i].m_right, 1, "ubound", al);
                    head.m_increment = nullptr;
                } else {
                    continue;
                }
                head.loc = head.m_v->base.loc;

                doloop_body.reserve(al, 1);
                if( doloop == nullptr ) {
                    loop_body();
                } else {
                    doloop_body.push_back(al, doloop);
                }
                doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head,
                    doloop_body.p, doloop_body.size(), nullptr, 0));
            }
            if(doloop != nullptr) result_vec->push_back(al, doloop);
        }

        template <typename LOOP_BODY>
        static inline void create_do_loop(Allocator& al, const Location& loc,
            ASR::ArraySection_t* array_section, Vec<ASR::expr_t*>& idx_vars, Vec<ASR::expr_t*>& temp_idx_vars,
            Vec<ASR::stmt_t*>& doloop_body, LOOP_BODY loop_body, SymbolTable* current_scope,
            Vec<ASR::stmt_t*>* result_vec) {
            PassUtils::create_idx_vars(idx_vars, checked_integer_cast<int>(array_section->n_args), loc, al, current_scope, "_t");
            LCOMPILERS_ASSERT(array_section->n_args == idx_vars.size())
            temp_idx_vars.reserve(al, array_section->n_args);
            for( size_t i = 0; i < array_section->n_args; i++ ) {
                if ( ASRUtils::is_array(ASRUtils::expr_type(array_section->m_args[i].m_right)) ) {
                    ASR::expr_t* ref = PassUtils::create_array_ref(array_section->m_args[i].m_right, idx_vars[i], al, current_scope);
                    temp_idx_vars.push_back(al, ref);
                } else if ( array_section->m_args[i].m_step != nullptr ) {
                    temp_idx_vars.push_back(al, idx_vars[i]);
                } else {
                    temp_idx_vars.push_back(al, array_section->m_args[i].m_right);
                }
            }

            ASR::stmt_t* doloop = nullptr;
            for( size_t i = 0; i < array_section->n_args; i++ ) {
                // TODO: Add an If debug node to check if the lower and upper bounds of both the arrays are same.
                ASR::do_loop_head_t head;
                head.m_v = idx_vars[i];
                if( ASRUtils::is_array(ASRUtils::expr_type(array_section->m_args[i].m_right)) ) {
                    head.m_start = PassUtils::get_bound(array_section->m_args[i].m_right, 1, "lbound", al);
                    head.m_end = PassUtils::get_bound(array_section->m_args[i].m_right, 1, "ubound", al);
                    head.m_increment = nullptr;
                } else if ( array_section->m_args[i].m_step == nullptr ) {
                    continue ;
                } else {
                    head.m_start = array_section->m_args[i].m_left;
                    head.m_end = array_section->m_args[i].m_right;
                    head.m_increment = array_section->m_args[i].m_step;
                }
                head.loc = head.m_v->base.loc;

                doloop_body.reserve(al, 1);
                if( doloop == nullptr ) {
                    loop_body();
                } else {
                    doloop_body.push_back(al, doloop);
                }
                doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head,
                            doloop_body.p, doloop_body.size(), nullptr, 0));
            }
            result_vec->push_back(al, doloop);
        }

        template <typename LOOP_BODY>
        static inline void create_do_loop_assign(Allocator& al, const Location& loc,
            ASR::expr_t* lhs, ASR::expr_t* rhs, Vec<ASR::expr_t*>& idx_vars, Vec<ASR::expr_t*>& temp_idx_vars_lhs,
            Vec<ASR::expr_t*>& temp_idx_vars_rhs, Vec<ASR::stmt_t*>& doloop_body, LOOP_BODY loop_body,
            SymbolTable* current_scope, Vec<ASR::stmt_t*>* result_vec) {
            if (ASR::is_a<ASR::ArrayItem_t>(*lhs) && ASR::is_a<ASR::ArrayItem_t>(*rhs)) {
                // Case : A([1,2,3]) = B([1,2,3])
                ASR::ArrayItem_t* lhs_array = ASR::down_cast<ASR::ArrayItem_t>(lhs);
                ASR::ArrayItem_t* rhs_array = ASR::down_cast<ASR::ArrayItem_t>(rhs);
                int n_array_indices = 0;
                for( size_t i = 0; i < rhs_array->n_args; i++ ) {
                    if (ASRUtils::is_array(ASRUtils::expr_type(rhs_array->m_args[i].m_right))) {
                        n_array_indices++;
                    }
                }
                if(n_array_indices == 0) return;
                PassUtils::create_idx_vars(idx_vars, n_array_indices, loc, al, current_scope, "_t");
                temp_idx_vars_rhs.reserve(al, rhs_array->n_args);
                temp_idx_vars_lhs.reserve(al, lhs_array->n_args);
                for( size_t i = 0, j = 0; i < rhs_array->n_args; i++ ) {
                    if (ASRUtils::is_array(ASRUtils::expr_type(rhs_array->m_args[i].m_right))) {
                        ASR::expr_t* ref = PassUtils::create_array_ref(rhs_array->m_args[i].m_right, idx_vars[j], al, current_scope);
                        temp_idx_vars_rhs.push_back(al, ref);
                        j++;
                    } else {
                        temp_idx_vars_rhs.push_back(al, rhs_array->m_args[i].m_right);
                    }
                }
                for( size_t i = 0, j = 0; i < lhs_array->n_args; i++ ) {
                    if (ASRUtils::is_array(ASRUtils::expr_type(lhs_array->m_args[i].m_right))) {
                        ASR::expr_t* ref = PassUtils::create_array_ref(lhs_array->m_args[i].m_right, idx_vars[j], al, current_scope);
                        temp_idx_vars_lhs.push_back(al, ref);
                        j++;
                    } else {
                        temp_idx_vars_lhs.push_back(al, lhs_array->m_args[i].m_right);
                    }
                }

                ASR::stmt_t* doloop = nullptr;
                for( size_t i = 0, j = 0; i < rhs_array->n_args; i++ ) {
                    ASR::do_loop_head_t head;
                    head.m_v = idx_vars[j];
                    if (ASRUtils::is_array(ASRUtils::expr_type(rhs_array->m_args[i].m_right))) {
                        head.m_start = PassUtils::get_bound(rhs_array->m_args[i].m_right, 1, "lbound", al);
                        head.m_end = PassUtils::get_bound(rhs_array->m_args[i].m_right, 1, "ubound", al);
                        head.m_increment = nullptr;
                        j++;
                    } else {
                        continue;
                    }
                    head.loc = head.m_v->base.loc;

                    doloop_body.reserve(al, 1);
                    if( doloop == nullptr ) {
                        loop_body();
                    } else {
                        doloop_body.push_back(al, doloop);
                    }
                    doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head,
                        doloop_body.p, doloop_body.size(), nullptr, 0));
                }
                result_vec->push_back(al, doloop);
            } else if (ASR::is_a<ASR::ArrayItem_t>(*lhs) && ASR::is_a<ASR::Var_t>(*rhs)) {
                // Case : A([1,2,3]) = A2
                ASR::ArrayItem_t* lhs_array = ASR::down_cast<ASR::ArrayItem_t>(lhs);
                int n_array_indices = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(rhs));
                if(n_array_indices == 0) return;
                PassUtils::create_idx_vars(idx_vars, n_array_indices, loc, al, current_scope, "_t");
                temp_idx_vars_rhs.reserve(al, n_array_indices);
                temp_idx_vars_lhs.reserve(al, lhs_array->n_args);
                for( int i = 0; i < n_array_indices; i++ ) {
                    temp_idx_vars_rhs.push_back(al, idx_vars[i]);
                }
                for( size_t i = 0, j = 0; i < lhs_array->n_args; i++ ) {
                    if (ASRUtils::is_array(ASRUtils::expr_type(lhs_array->m_args[i].m_right))) {
                        ASR::expr_t* ref = PassUtils::create_array_ref(lhs_array->m_args[i].m_right, idx_vars[j], al, current_scope);
                        temp_idx_vars_lhs.push_back(al, ref);
                        j++;
                    } else {
                        temp_idx_vars_lhs.push_back(al, lhs_array->m_args[i].m_right);
                    }
                }

                ASR::stmt_t* doloop = nullptr;
                for( size_t i = 0, j = 0; i < lhs_array->n_args; i++ ) {
                    ASR::do_loop_head_t head;
                    head.m_v = idx_vars[j];
                    if (ASRUtils::is_array(ASRUtils::expr_type(lhs_array->m_args[i].m_right))) {
                        head.m_start = PassUtils::get_bound(lhs_array->m_args[i].m_right, 1, "lbound", al);
                        head.m_end = PassUtils::get_bound(lhs_array->m_args[i].m_right, 1, "ubound", al);
                        head.m_increment = nullptr;
                        j++;
                    } else {
                        continue;
                    }
                    head.loc = head.m_v->base.loc;

                    doloop_body.reserve(al, 1);
                    if( doloop == nullptr ) {
                        loop_body();
                    } else {
                        doloop_body.push_back(al, doloop);
                    }
                    doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head,
                        doloop_body.p, doloop_body.size(), nullptr, 0));
                }
                result_vec->push_back(al, doloop);
            }
        }

        void visit_ArrayConstant(ASR::ArrayConstant_t* x, Allocator& al,
            ASR::expr_t* arr_var, Vec<ASR::stmt_t*>* result_vec,
            ASR::expr_t* idx_var, SymbolTable* current_scope,
            bool perform_cast=false, ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr);

        void visit_ArrayConstant(ASR::ArrayConstant_t* x, Allocator& al,
            ASR::expr_t* arr_var, Vec<ASR::stmt_t*>* result_vec,
            Vec<ASR::expr_t*>& idx_vars, SymbolTable* current_scope,
            bool perform_cast=false, ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr);

        void visit_ArrayConstructor(ASR::ArrayConstructor_t* x, Allocator& al,
            ASR::expr_t* arr_var, Vec<ASR::stmt_t*>* result_vec,
            ASR::expr_t* idx_var, SymbolTable* current_scope,
            bool perform_cast=false, ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr);

        template <typename T>
        static inline void replace_ArrayConstant(ASR::ArrayConstant_t* x, T* replacer,
            bool& remove_original_statement, Vec<ASR::stmt_t*>* result_vec,
            bool perform_cast=false,
            ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr) {
            LCOMPILERS_ASSERT(replacer->result_var != nullptr);
            if( ASRUtils::get_fixed_size_of_array(x->m_type) == 0 ) {
                remove_original_statement = true;
                return ;
            }

            const Location& loc = x->base.base.loc;
            if( ASR::is_a<ASR::Var_t>(*replacer->result_var) ) {
                [[maybe_unused]] ASR::ttype_t* result_var_type = ASRUtils::expr_type(replacer->result_var);
                Vec<ASR::expr_t*> idx_vars;
                PassUtils::create_idx_vars(idx_vars, ASRUtils::extract_n_dims_from_ttype(result_var_type), loc, replacer->al, replacer->current_scope);
                visit_ArrayConstant(x, replacer->al, replacer->result_var, result_vec,
                                    idx_vars, replacer->current_scope,
                                    perform_cast, cast_kind, casted_type);
            } else if( ASR::is_a<ASR::ArraySection_t>(*replacer->result_var) ) {
                ASR::ArraySection_t* target_section = ASR::down_cast<ASR::ArraySection_t>(replacer->result_var);
                int sliced_dims_count = 0;
                size_t sliced_dim_index = 0;
                for( size_t i = 0; i < target_section->n_args; i++ ) {
                    if( !(target_section->m_args[i].m_left == nullptr &&
                            target_section->m_args[i].m_right != nullptr &&
                            target_section->m_args[i].m_step == nullptr) ) {
                        sliced_dims_count += 1;
                        sliced_dim_index = i + 1;
                    }
                }
                if( sliced_dims_count != 1 ) {
                    throw LCompilersException("Target expressions only having one "
                                            "dimension sliced are supported for now.");
                }

                Vec<ASR::expr_t*> idx_vars;
                PassUtils::create_idx_vars(idx_vars, 1, loc, replacer->al, replacer->current_scope);
                ASR::expr_t* idx_var = idx_vars[0];
                ASR::expr_t* lb = PassUtils::get_bound(target_section->m_v, sliced_dim_index, "lbound", replacer->al);
                ASR::expr_t* const_1 = ASRUtils::make_IntegerConstant_util(replacer->al, loc, 1,
                                            ASRUtils::expr_type(idx_var));
                ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al,
                                                target_section->base.base.loc, idx_var, lb, nullptr, false, false));
                result_vec->push_back(replacer->al, assign_stmt);
                for( size_t k = 0; k < (size_t) ASRUtils::get_fixed_size_of_array(x->m_type); k++ ) {
                    Vec<ASR::array_index_t> args;
                    args.reserve(replacer->al, target_section->n_args);
                    for( size_t i = 0; i < target_section->n_args; i++ ) {
                        if( i + 1 == sliced_dim_index ) {
                            ASR::array_index_t ai;
                            ai.loc = target_section->base.base.loc;
                            ai.m_left = nullptr;
                            ai.m_step = nullptr;
                            ai.m_right = idx_var;
                            args.push_back(replacer->al, ai);
                        } else {
                            args.push_back(replacer->al, target_section->m_args[i]);
                        }
                    }

                    ASR::ttype_t* array_ref_type = ASRUtils::expr_type(replacer->result_var);
                    Vec<ASR::dimension_t> empty_dims;
                    empty_dims.reserve(replacer->al, 1);
                    array_ref_type = ASRUtils::duplicate_type(replacer->al, array_ref_type, &empty_dims);

                    ASR::expr_t* array_ref = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(replacer->al,
                                                    target_section->base.base.loc,
                                                    target_section->m_v,
                                                    args.p, args.size(),
                                                    ASRUtils::type_get_past_pointer(
                                                        ASRUtils::type_get_past_allocatable(array_ref_type)),
                                                    ASR::arraystorageType::RowMajor, nullptr));
                    ASR::expr_t* x_m_args_k = ASRUtils::fetch_ArrayConstant_value(replacer->al, x, k);
                    if( perform_cast ) {
                        LCOMPILERS_ASSERT(casted_type != nullptr);
                        x_m_args_k = ASRUtils::EXPR(ASR::make_Cast_t(replacer->al, array_ref->base.loc,
                            x_m_args_k, cast_kind, casted_type, nullptr, nullptr));
                    }
                    ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al, target_section->base.base.loc,
                                                    array_ref, x_m_args_k, nullptr, false, false));
                    result_vec->push_back(replacer->al, assign_stmt);
                    ASR::expr_t* increment = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(replacer->al, target_section->base.base.loc,
                                                idx_var, ASR::binopType::Add, const_1, ASRUtils::expr_type(idx_var), nullptr));
                    assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al, target_section->base.base.loc, idx_var, increment, nullptr, false, false));
                    result_vec->push_back(replacer->al, assign_stmt);
                }
            }
        }

        static inline void replace_ArrayConstructor_(Allocator& al, ASR::ArrayConstructor_t* x,
            ASR::expr_t* result_var, Vec<ASR::stmt_t*>* result_vec, SymbolTable* current_scope,
            bool perform_cast=false, ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr) {
            LCOMPILERS_ASSERT(result_var != nullptr);
            const Location& loc = x->base.base.loc;
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Var_t>(*result_var) ||
                ASR::is_a<ASR::StructInstanceMember_t>(*result_var));
            [[maybe_unused]] ASR::ttype_t* result_var_type = ASRUtils::expr_type(result_var);
            LCOMPILERS_ASSERT_MSG(ASRUtils::extract_n_dims_from_ttype(result_var_type) == 1,
                                "Initialisation using ArrayConstructor is "
                                "supported only for single dimensional arrays, found: " +
                                std::to_string(ASRUtils::extract_n_dims_from_ttype(result_var_type)))
            Vec<ASR::expr_t*> idx_vars;
            PassUtils::create_idx_vars(idx_vars, 1, loc, al, current_scope, "__libasr_index_");
            ASR::expr_t* idx_var = idx_vars[0];
            ASR::expr_t* lb = PassUtils::get_bound(result_var, 1, "lbound", al);
            ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al,
                                            loc, idx_var, lb, nullptr, false, false));
            result_vec->push_back(al, assign_stmt);
            visit_ArrayConstructor(x, al, result_var, result_vec,
                idx_var, current_scope, perform_cast, cast_kind, casted_type);
        }

        template <typename T>
        static inline void replace_ArrayConstructor(ASR::ArrayConstructor_t* x, T* replacer,
            bool& remove_original_statement, Vec<ASR::stmt_t*>* result_vec,
            bool perform_cast=false,
            ASR::cast_kindType cast_kind=ASR::cast_kindType::IntegerToInteger,
            ASR::ttype_t* casted_type=nullptr) {
            LCOMPILERS_ASSERT(replacer->result_var != nullptr);
            if( x->n_args == 0 ) {
                remove_original_statement = true;
                return ;
            }

            const Location& loc = x->base.base.loc;
            if( ASR::is_a<ASR::Var_t>(*replacer->result_var) ) {
                [[maybe_unused]] ASR::ttype_t* result_var_type = ASRUtils::expr_type(replacer->result_var);
                LCOMPILERS_ASSERT_MSG(ASRUtils::extract_n_dims_from_ttype(result_var_type) == 1,
                                    "Initialisation using ArrayConstructor is "
                                    "supported only for single dimensional arrays, found: " +
                                    std::to_string(ASRUtils::extract_n_dims_from_ttype(result_var_type)))
                Vec<ASR::expr_t*> idx_vars;
                PassUtils::create_idx_vars(idx_vars, 1, loc, replacer->al, replacer->current_scope);
                ASR::expr_t* idx_var = idx_vars[0];
                ASR::expr_t* lb = PassUtils::get_bound(replacer->result_var, 1, "lbound", replacer->al);
                ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al,
                                                loc, idx_var, lb, nullptr, false, false));
                result_vec->push_back(replacer->al, assign_stmt);
                visit_ArrayConstructor(x, replacer->al, replacer->result_var, result_vec,
                                    idx_var, replacer->current_scope,
                                    perform_cast, cast_kind, casted_type);
            } else if( ASR::is_a<ASR::ArraySection_t>(*replacer->result_var) ) {
                ASR::ArraySection_t* target_section = ASR::down_cast<ASR::ArraySection_t>(replacer->result_var);
                int sliced_dims_count = 0;
                size_t sliced_dim_index = 0;
                for( size_t i = 0; i < target_section->n_args; i++ ) {
                    if( !(target_section->m_args[i].m_left == nullptr &&
                            target_section->m_args[i].m_right != nullptr &&
                            target_section->m_args[i].m_step == nullptr) ) {
                        sliced_dims_count += 1;
                        sliced_dim_index = i + 1;
                    }
                }
                if( sliced_dims_count != 1 ) {
                    throw LCompilersException("Target expressions only having one "
                                            "dimension sliced are supported for now.");
                }

                Vec<ASR::expr_t*> idx_vars;
                PassUtils::create_idx_vars(idx_vars, 1, loc, replacer->al, replacer->current_scope);
                ASR::expr_t* idx_var = idx_vars[0];
                ASR::expr_t* lb = PassUtils::get_bound(target_section->m_v, sliced_dim_index, "lbound", replacer->al);
                ASR::expr_t* const_1 = ASRUtils::make_IntegerConstant_util(replacer->al, loc, 1,
                                            ASRUtils::expr_type(idx_var));
                ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al,
                                                target_section->base.base.loc, idx_var, lb, nullptr, false, false));
                result_vec->push_back(replacer->al, assign_stmt);
                for( size_t k = 0; k < x->n_args; k++ ) {
                    ASR::expr_t* curr_init = x->m_args[k];
                    if( ASR::is_a<ASR::ImpliedDoLoop_t>(*curr_init) ) {
                        throw LCompilersException("Do loops in array initialiser expressions not supported yet.");
                    } else {
                        Vec<ASR::array_index_t> args;
                        args.reserve(replacer->al, target_section->n_args);
                        for( size_t i = 0; i < target_section->n_args; i++ ) {
                            if( i + 1 == sliced_dim_index ) {
                                ASR::array_index_t ai;
                                ai.loc = target_section->base.base.loc;
                                ai.m_left = nullptr;
                                ai.m_step = nullptr;
                                ai.m_right = idx_var;
                                args.push_back(replacer->al, ai);
                            } else {
                                args.push_back(replacer->al, target_section->m_args[i]);
                            }
                        }

                        ASR::ttype_t* array_ref_type = ASRUtils::expr_type(replacer->result_var);
                        Vec<ASR::dimension_t> empty_dims;
                        empty_dims.reserve(replacer->al, 1);
                        array_ref_type = ASRUtils::duplicate_type(replacer->al, array_ref_type, &empty_dims);

                        ASR::expr_t* array_ref = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(replacer->al,
                                                        target_section->base.base.loc,
                                                        target_section->m_v,
                                                        args.p, args.size(),
                                                        ASRUtils::type_get_past_pointer(
                                                            ASRUtils::type_get_past_allocatable(array_ref_type)),
                                                        ASR::arraystorageType::RowMajor, nullptr));
                        ASR::expr_t* x_m_args_k = x->m_args[k];
                        if( perform_cast ) {
                            LCOMPILERS_ASSERT(casted_type != nullptr);
                            x_m_args_k = ASRUtils::EXPR(ASR::make_Cast_t(replacer->al, array_ref->base.loc,
                                x_m_args_k, cast_kind, casted_type, nullptr, nullptr));
                        }
                        ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al, target_section->base.base.loc,
                                                        array_ref, x_m_args_k, nullptr, false, false));
                        result_vec->push_back(replacer->al, assign_stmt);
                        ASR::expr_t* increment = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(replacer->al, target_section->base.base.loc,
                                                    idx_var, ASR::binopType::Add, const_1, ASRUtils::expr_type(idx_var), nullptr));
                        assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(replacer->al, target_section->base.base.loc, idx_var, increment, nullptr, false, false));
                        result_vec->push_back(replacer->al, assign_stmt);
                    }
                }
            }
        }
    }

    static inline bool handle_fn_return_var(Allocator &al, ASR::Function_t *x,
            bool (*is_array_or_struct_or_symbolic)(ASR::expr_t*)) {
        if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindPython ||
                ASRUtils::is_bindc_struct_return_function(x)) return false;

        bool success = false; // Function Transformed INTO Subroutine
        if (x->m_return_var) {
            /*
            * The `return_var` of the function, which is either an array or
            * struct, is set to `null`, and the destination variable will be
            * passed as the last argument to the existing function. This helps
            * in avoiding deep copies and the destination memory directly gets
            * filled inside the function.
            */
            if( is_array_or_struct_or_symbolic(x->m_return_var) || is_symbolic_list_type(x->m_return_var)) {
                ASR::expr_t* return_var = x->m_return_var;
                ASR::symbol_t* return_var_sym = nullptr;
                if ( ASR::is_a<ASR::Var_t>(*return_var) ) {
                    return_var_sym = ASR::down_cast<ASR::Var_t>(return_var)->m_v;
                } else {
                    throw LCompilersException("The return variable of a function should be a variable, but found: " + std::to_string(return_var->type));
                }
                for( auto& s_item: x->m_symtab->get_scope() ) {
                    ASR::symbol_t* curr_sym = s_item.second;
                    if( curr_sym->type == ASR::symbolType::Variable ) {
                        ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(curr_sym);
                        if ( return_var_sym && return_var_sym == curr_sym ){
                            var->m_storage = ASR::storage_typeType::ResultArgument;
                            if( var->m_intent == ASR::intentType::Unspecified ) {
                                var->m_intent = ASR::intentType::In;
                            } else if( var->m_intent == ASR::intentType::ReturnVar ) {
                                var->m_intent = ASR::intentType::Out;
                            }
                        }
                    }
                }
                Vec<ASR::expr_t*> a_args;
                a_args.reserve(al, x->n_args + 1);
                for( size_t i = 0; i < x->n_args; i++ ) {
                    a_args.push_back(al, x->m_args[i]);
                }
                LCOMPILERS_ASSERT(x->m_return_var)
                a_args.push_back(al, x->m_return_var);
                x->m_args = a_args.p;
                x->n_args = a_args.n;
                x->m_return_var = nullptr;
                ASR::FunctionType_t* s_func_type = ASR::down_cast<ASR::FunctionType_t>(
                    x->m_function_signature);
                Vec<ASR::ttype_t*> arg_types;
                arg_types.reserve(al, a_args.n);
                for(auto &e: a_args) {
                    ASRUtils::ReplaceWithFunctionParamVisitor replacer(al, x->m_args, x->n_args);
                    arg_types.push_back(al, replacer.replace_args_with_FunctionParam(
                                                ASRUtils::expr_type(e), x->m_symtab));
                }
                s_func_type->m_arg_types = arg_types.p;
                s_func_type->n_arg_types = arg_types.n;
                s_func_type->m_return_var_type = nullptr;

                success = true; // Transformed
            }
        }
        return success;
    }


    } // namespace PassUtils

} // namespace LCompilers

#endif // LFORTRAN_PASS_UTILS_H
