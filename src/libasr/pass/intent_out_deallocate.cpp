#include <cstring>
#include <map>
#include <set>

#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/intent_out_deallocate.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>


namespace LCompilers {
namespace {

// The derived types of a translation unit, outside of templates.
class ResetTypeCollector : public ASR::BaseWalkVisitor<ResetTypeCollector> {
public:
    std::vector<ASR::Struct_t*> structs;

    void visit_Struct(const ASR::Struct_t &x) {
        structs.push_back(const_cast<ASR::Struct_t*>(&x));
        ASR::BaseWalkVisitor<ResetTypeCollector>::visit_Struct(x);
    }

    // An uninstantiated template has no code of its own.
    void visit_Template(const ASR::Template_t &/*x*/) {}
    void visit_Requirement(const ASR::Requirement_t &/*x*/) {}
};

// The symbols that a default value of a component references, imported into
// `scope` (with `do_import`) or only recorded as needing it, the way
// ASRUtils::ProcedureTypeImporter does for a procedure type. A default can
// name what only the type's own scope sees (`c_null_ptr`, or the `c_funptr`
// that `c_null_funptr` refers to), while a reset binding's procedure can be
// outside that scope. Unlike a procedure type, a default can also be an
// array constant whose elements are expressions.
class DefaultValueImporter
        : public ASR::BaseExprReplacer<DefaultValueImporter> {
    Allocator &al;
    SymbolTable* scope;
    bool do_import;

    ASR::symbol_t* named(ASR::symbol_t* sym) {
        if (ASRUtils::is_named_from(sym, scope)) return sym;
        needed = true;
        return do_import ? ASRUtils::import_symbol(al, sym, scope,
            ASR::accessType::Private, "1_") : sym;
    }

public:
    bool needed = false;

    DefaultValueImporter(Allocator &al_, SymbolTable* scope_,
            bool do_import_)
        : al(al_), scope(scope_), do_import(do_import_) {}

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        ASR::BaseExprReplacer<DefaultValueImporter>::replace_FunctionCall(x);
        x->m_name = named(x->m_name);
        if (x->m_original_name) x->m_original_name = named(x->m_original_name);
    }

    void replace_Var(ASR::Var_t* x) {
        x->m_v = named(x->m_v);
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        ASR::BaseExprReplacer<DefaultValueImporter>::replace_StructInstanceMember(x);
        x->m_m = named(x->m_m);
    }

    // The member types of a derived type belong to its Struct.
    void replace_StructType(ASR::StructType_t* /*x*/) {}

    void replace_ArrayConstant(ASR::ArrayConstant_t* x) {
        ASR::BaseExprReplacer<DefaultValueImporter>::replace_ArrayConstant(x);
        ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(x->m_type);
        if (!ASR::is_a<ASR::StructType_t>(*elem_type) &&
                !ASR::is_a<ASR::CPtr_t>(*elem_type)) {
            return;
        }
        size_t n = x->m_n_data / sizeof(ASR::expr_t*);
        ASR::expr_t** data = (ASR::expr_t**)x->m_data;
        if (!do_import) {
            for (size_t i = 0; i < n; i++) {
                if (data[i] != nullptr) replace_expr(data[i]);
            }
            return;
        }
        // A copied array constant shares its elements with the original.
        ASR::expr_t** new_data = al.allocate<ASR::expr_t*>(n);
        for (size_t i = 0; i < n; i++) {
            new_data[i] = data[i];
            if (data[i] == nullptr) continue;
            new_data[i] = ASRUtils::ExprStmtDuplicator(al)
                .duplicate_expr(data[i]);
            replace_expr(new_data[i]);
        }
        x->m_data = new_data;
    }
};

// Returns `value` if it references only symbols named from `scope`,
// otherwise a copy that references them through imports.
ASR::expr_t* import_expr_references(Allocator &al, ASR::expr_t* value,
        SymbolTable* scope) {
    DefaultValueImporter checker(al, scope, false);
    checker.replace_expr(value);
    if (!checker.needed) return value;
    ASR::expr_t* new_value = ASRUtils::ExprStmtDuplicator(al)
        .duplicate_expr(value);
    DefaultValueImporter(al, scope, true).replace_expr(new_value);
    return new_value;
}

}

ASR::Function_t *select_final_procedure(ASR::Struct_t *st, int rank) {
    if (st == nullptr) return nullptr;
    ASR::Function_t *elemental = nullptr;
    for (size_t i = 0; i < st->n_member_functions; i++) {
        ASR::symbol_t *sym = st->m_symtab->parent->get_symbol(
            st->m_member_functions[i]);
        if (sym == nullptr) continue;
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Function_t>(*sym)) continue;
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(sym);
        if (fn->n_args == 0) continue;
        // The dummy of a final subroutine is of the type itself (C789): a
        // specialization of a parameterized type has the final subroutines
        // of every kind of its template, each for its own kind values.
        ASR::symbol_t *arg_struct = ASRUtils::get_struct_sym_from_struct_expr(fn->m_args[0]);
        if (arg_struct && ASRUtils::symbol_get_past_external(arg_struct) != &st->base) continue;
        if (ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(fn->m_args[0])) == rank) return fn;
        if (ASRUtils::is_elemental(sym)) elemental = fn;
    }
    return elemental;
}

// Deallocate allocatable `intent(out)` dummy arguments at function entry.
//
// Notes / limitations:
//
// - This pass only inserts an explicit `deallocate()` statement guarded by
//   `allocated()` (and additionally by `present()` for optional dummies).
//   Correct finalization / deep deallocation semantics are handled downstream by
//   the runtime/codegen and are currently incomplete in some cases (#9097).
//
// - It only considers dummy arguments that appear as `Var` entries in
//   `Function_t::m_args` and are `allocatable` with `intent(out)`. It does not
//   handle pointers, components, or more complex argument expressions.
//
// - We intentionally skip compiler-generated intrinsic implementations
//   (`deftype == Implementation`) to avoid changing their internal ownership
//   conventions.
//
// - A polymorphic dummy is cleaned up and default-initialized according to
//   its dynamic type, by calling a binding that every derived type gets for
//   it (add_reset_bindings). An array dummy calls it for every element.
//
// - The final subroutines that apply to a polymorphic array dummy itself, not
//   to components of its elements, are not called yet (#14078).
class IntentOutDeallocateVisitor : public ASR::BaseWalkVisitor<IntentOutDeallocateVisitor>
{
    Allocator &al;
    // The binding that resets an object of each type that has one.
    std::map<ASR::Struct_t*, ASR::symbol_t*> reset_bindings;

    // Whether `st` is a specialization of a parameterized type: no ordinary
    // component is a named constant, but its kind parameters are.
    static bool has_kind_param_component(ASR::Struct_t* st) {
        for (auto& m : st->m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*m.second) &&
                    ASR::down_cast<ASR::Variable_t>(m.second)->m_storage ==
                        ASR::storage_typeType::Parameter) {
                return true;
            }
        }
        return false;
    }

    // Whether `st` gets a reset binding. This depends only on the type and
    // its ancestors, so that every translation unit that sees the type
    // agrees on its bindings, and so on the layout of its vtable.
    static bool can_have_reset_binding(SymbolTable* tu_scope,
            ASR::Struct_t* st) {
        // A type declared in a BLOCK or ASSOCIATE construct has its binding's
        // procedure in the scope of that construct, which is implemented by
        // the procedure, program, or interactive cell that contains it.
        SymbolTable* owner_scope = st->m_symtab->parent
            ? ASRUtils::scope_past_constructs(st->m_symtab->parent) : nullptr;
        if (owner_scope == nullptr || owner_scope->asr_owner == nullptr) {
            return false;
        }
        if (!ASRUtils::is_tu_scope(owner_scope)) {
            if (!ASR::is_a<ASR::symbol_t>(*owner_scope->asr_owner)) {
                return false;
            }
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                owner_scope->asr_owner);
            if (ASR::is_a<ASR::Function_t>(*owner)) {
                // Only a procedure this unit defines can hold the procedure
                // that the binding names.
                ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(
                    ASR::down_cast<ASR::Function_t>(owner));
                if (ftype->m_abi == ASR::abiType::ExternalUndefined ||
                        ftype->m_deftype != ASR::deftypeType::Implementation) {
                    return false;
                }
            } else if (!ASR::is_a<ASR::Module_t>(*owner) &&
                    !ASR::is_a<ASR::Program_t>(*owner)) {
                return false;
            }
        }
        for (ASR::Struct_t* s = st; s != nullptr; ) {
            // A parameterized type has a layout only once it is specialized,
            // and its specializations keep the declared-type reset too.
            if (s->n_kind_params > 0 || has_kind_param_component(s) ||
                    ASRUtils::is_unlimited_polymorphic_type(&s->base) ||
                    s->m_abi == ASR::abiType::BindC || s->m_is_sequence ||
                    ASRUtils::is_iso_c_ptr_type_symbol(tu_scope, &s->base) ||
                    ASRUtils::is_iso_c_funptr_type_symbol(tu_scope,
                        &s->base)) {
                return false;
            }
            // The types of an intrinsic module (team_type, ...), which any
            // unit that uses the module sees, keep the declared-type reset.
            ASR::symbol_t* s_owner = ASRUtils::get_asr_owner(&s->base);
            if (s_owner != nullptr && ASR::is_a<ASR::Module_t>(*s_owner) &&
                    ASR::down_cast<ASR::Module_t>(s_owner)->m_intrinsic) {
                return false;
            }
            if (s->m_parent == nullptr) break;
            ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(
                s->m_parent);
            LCOMPILERS_ASSERT(parent != nullptr &&
                ASR::is_a<ASR::Struct_t>(*parent));
            s = ASR::down_cast<ASR::Struct_t>(parent);
        }
        return true;
    }

    // Whether `st` or an ancestor has a final subroutine that can apply to an
    // array of the type: one with an array dummy argument or an elemental one.
    static bool struct_hierarchy_has_array_finalizer(ASR::Struct_t* st) {
        constexpr int max_rank = 15; // F2018 5.4.6
        while (st != nullptr) {
            for (int rank = 1; rank <= max_rank; rank++) {
                if (select_final_procedure(st, rank) != nullptr) return true;
            }
            if (st->m_parent == nullptr) return false;
            st = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(st->m_parent));
        }
        return false;
    }

    static bool struct_hierarchy_has_finalizer(ASR::Struct_t* st) {
        while (st != nullptr) {
            if (st->n_member_functions > 0) return true;
            if (st->m_parent == nullptr) return false;
            st = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(st->m_parent));
        }
        return false;
    }
    // The derived type a scalar component is declared with, or nullptr when
    // the component is not one.  `StructType_t` on its own is not enough:
    // allocatable, pointer and array components wrap the type.
    static ASR::Struct_t* component_struct_type(ASR::Variable_t* m_var) {
        if (ASRUtils::is_array(m_var->m_type)) return nullptr;
        if (!ASR::is_a<ASR::StructType_t>(*m_var->m_type)) return nullptr;
        if (m_var->m_type_declaration == nullptr) return nullptr;
        ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(
            m_var->m_type_declaration);
        if (!ASR::is_a<ASR::Struct_t>(*decl_sym)) return nullptr;
        return ASR::down_cast<ASR::Struct_t>(decl_sym);
    }

    // The type's components in the order a struct constant's arguments follow
    // them, which is the inherited ones first.  A name that does not resolve
    // is still recorded, so that the position of every later component stays
    // right; placing a value on it is refused later.  `visited` guards
    // against a malformed cyclic parent chain.
    static void flatten_members(ASR::Struct_t* dt,
            std::vector<ASR::symbol_t*>& members,
            std::set<ASR::Struct_t*>& visited) {
        if (visited.find(dt) != visited.end()) {
            return;
        }
        visited.insert(dt);
        if (dt->m_parent != nullptr) {
            ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(
                dt->m_parent);
            if (ASR::is_a<ASR::Struct_t>(*parent)) {
                flatten_members(ASR::down_cast<ASR::Struct_t>(parent), members,
                    visited);
            }
        }
        for (size_t i = 0; i < dt->n_members; i++) {
            members.push_back(dt->m_symtab->get_symbol(dt->m_members[i]));
        }
    }

    // The one value every element of the array constant `value` has, or
    // nullptr unless `value` is such a constant of an intrinsic type whose
    // elements all have the same bit pattern.  A default initialization
    // `t(1001) = 0d0` folds to an array constant of 1001 equal elements;
    // assigning it element by element emits one store per element, whereas
    // assigning the element broadcasts it in a loop.
    ASR::expr_t* uniform_array_constant_element(ASR::expr_t* value) {
        if (!ASR::is_a<ASR::ArrayConstant_t>(*value)) return nullptr;
        ASR::ArrayConstant_t* ac = ASR::down_cast<ASR::ArrayConstant_t>(
            value);
        ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(ac->m_type));
        switch (elem_type->type) {
            case ASR::ttypeType::Integer:
            case ASR::ttypeType::UnsignedInteger:
            case ASR::ttypeType::Real:
            case ASR::ttypeType::Complex:
            case ASR::ttypeType::Logical:
                break;
            default:
                return nullptr;
        }
        int64_t size = ASRUtils::get_fixed_size_of_array(ac->m_type);
        if (size < 2 || ac->m_n_data % size != 0) return nullptr;
        int64_t elem_bytes = ac->m_n_data / size;
        const uint8_t* data = static_cast<const uint8_t*>(ac->m_data);
        for (int64_t i = 1; i < size; i++) {
            if (std::memcmp(data, data + i * elem_bytes, elem_bytes) != 0) {
                return nullptr;
            }
        }
        return ASRUtils::fetch_ArrayConstant_value(al, ac, 0);
    }

    // Assign `value` to `target`, returning false when it cannot be done here.
    // A struct constant is assigned member by member: this pass runs after the
    // passes that would have lowered such a node, so a whole-struct assignment
    // reaches a backend that never sees one otherwise.  The assignment is by
    // position, so it is only emitted when the arguments really do line up
    // with the components, which they do not for every spelling an extended
    // type can be written with (see #13302).  Nothing at all is emitted then,
    // which leaves the component as the caller left it rather than emitting a
    // node no backend can lower.
    bool emit_value_assignment(
            ASR::expr_t* target,
            ASR::expr_t* value,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        if (ASRUtils::is_pointer(ASRUtils::expr_type(target))) {
            // A pointer component is associated, not assigned.  Only a null
            // default is handled, as elsewhere in this pass; the
            // PointerNullConstant is rebuilt around the component, and of
            // its type, so that codegen can resolve what it points at.
            if (!ASR::is_a<ASR::PointerNullConstant_t>(*value)) {
                return false;
            }
            ASR::expr_t* null_value = ASRUtils::EXPR(
                ASR::make_PointerNullConstant_t(al, loc,
                    ASRUtils::expr_type(target), target));
            out_stmts.push_back(al, ASRUtils::STMT(
                ASRUtils::make_Associate_t_util(al, loc, target, null_value)));
            return true;
        }
        if (!ASR::is_a<ASR::StructConstant_t>(*value)) {
            // An array constant whose elements are all equal is assigned
            // as that one element.
            if (ASR::expr_t* elem = uniform_array_constant_element(value)) {
                value = elem;
            }
            out_stmts.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                al, loc, target,
                import_expr_references(al, value, current_scope), nullptr,
                false, false, false, false)));
            return true;
        }
        ASR::StructConstant_t* sc = ASR::down_cast<ASR::StructConstant_t>(
            value);
        ASR::symbol_t* dt_sym = ASRUtils::symbol_get_past_external(
            sc->m_dt_sym);
        if (!ASR::is_a<ASR::Struct_t>(*dt_sym)) {
            return false;
        }
        std::vector<ASR::symbol_t*> members;
        std::set<ASR::Struct_t*> visited;
        flatten_members(ASR::down_cast<ASR::Struct_t>(dt_sym), members,
            visited);
        // asr_verify requires the same equality of a struct constant, so this
        // only rejects ASR that would not verify anyway.
        if (members.size() != sc->n_args) {
            return false;
        }
        // Built separately so that a partial expansion is discarded rather
        // than left behind when a later argument cannot be placed.
        // A hint only: an argument that is itself a struct constant expands
        // to more than one statement, and `Vec` grows on its own.
        Vec<ASR::stmt_t*> expanded;
        expanded.reserve(al, sc->n_args);
        for (size_t i = 0; i < sc->n_args; i++) {
            ASR::expr_t* arg = sc->m_args[i].m_value;
            if (members[i] == nullptr ||
                    !ASR::is_a<ASR::Variable_t>(*members[i])) {
                return false;
            }
            ASR::ttype_t* member_type = ASRUtils::symbol_type(members[i]);
            if (arg == nullptr) {
                // A constructor may leave out an allocatable component, or
                // give it `null()`; either way it is unallocated, which the
                // deallocation emit_struct_cleanup_stmts emits for every
                // allocatable component already ensures, so nothing is
                // assigned to it.  Any other component left without a value
                // refuses the whole constant rather than placing the rest of
                // it: a partial expansion is what this is built to avoid.
                if (ASRUtils::is_allocatable(member_type)) continue;
                return false;
            }
            // `check_equal_type` compares the element types, so the ranks are
            // compared here: an array component given a scalar would otherwise
            // be assigned element-wise after the array passes have run.
            if (ASRUtils::extract_n_dims_from_ttype(member_type) !=
                    ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::expr_type(arg))) {
                return false;
            }
            if (!ASRUtils::check_equal_type(member_type,
                    ASRUtils::expr_type(arg), nullptr, arg)) {
                return false;
            }
            ASR::expr_t* member_expr = ASRUtils::EXPR(
                ASRUtils::getStructInstanceMember_t(al, loc,
                    (ASR::asr_t*)target, members[i], members[i],
                    current_scope));
            if (!emit_value_assignment(member_expr, arg, current_scope, loc,
                    expanded)) {
                return false;
            }
        }
        for (size_t i = 0; i < expanded.size(); i++) {
            out_stmts.push_back(al, expanded[i]);
        }
        return true;
    }

    // The derived type of the elements of an array component, or nullptr
    // when the component is not an array of a (non-polymorphic) derived type.
    // An allocatable or pointer component is not one either: it has no
    // elements to initialize until it is allocated or associated.
    static ASR::Struct_t* array_component_struct_type(ASR::Variable_t* m_var) {
        if (ASRUtils::is_allocatable(m_var->m_type) ||
                ASRUtils::is_pointer(m_var->m_type)) return nullptr;
        if (!ASRUtils::is_array(m_var->m_type)) return nullptr;
        ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(
            m_var->m_type);
        if (!ASR::is_a<ASR::StructType_t>(*elem_type) ||
                ASRUtils::is_class_type(elem_type)) return nullptr;
        if (m_var->m_type_declaration == nullptr) return nullptr;
        ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(
            m_var->m_type_declaration);
        if (!ASR::is_a<ASR::Struct_t>(*decl_sym)) return nullptr;
        return ASR::down_cast<ASR::Struct_t>(decl_sym);
    }

    // Whether `value` is a structure constant all of whose arguments are
    // constants, so that it can be assigned wherever the type is visible.
    static bool is_constant_struct_value(ASR::expr_t* value) {
        if (value == nullptr || !ASR::is_a<ASR::StructConstant_t>(*value)) {
            return false;
        }
        ASR::StructConstant_t* sc = ASR::down_cast<ASR::StructConstant_t>(
            value);
        for (size_t i = 0; i < sc->n_args; i++) {
            ASR::expr_t* arg = sc->m_args[i].m_value;
            // An allocatable component left out of the constructor, or given
            // `null()`, has no argument; emit_value_assignment refuses one
            // for any other component.
            if (arg == nullptr) continue;
            if (ASR::is_a<ASR::StructConstant_t>(*arg)) {
                if (!is_constant_struct_value(arg)) return false;
            } else if (!ASRUtils::is_value_constant(arg)) {
                return false;
            }
        }
        return true;
    }

    // The structure constant that the default `default_value` of an array
    // component gives every one of its elements, or nullptr when it is not a
    // broadcast of a single constant structure constructor.
    static ASR::expr_t* broadcast_struct_value(ASR::expr_t* default_value) {
        if (default_value == nullptr ||
                !ASR::is_a<ASR::ArrayBroadcast_t>(*default_value)) {
            return nullptr;
        }
        ASR::expr_t* elem = ASR::down_cast<ASR::ArrayBroadcast_t>(
            default_value)->m_array;
        if (!ASR::is_a<ASR::StructConstant_t>(*elem)) {
            elem = ASRUtils::expr_value(elem);
        }
        if (!is_constant_struct_value(elem)) return nullptr;
        return elem;
    }

    // Default-initialize every element of the array component `arr_expr`,
    // whose elements are of type `elem_struct`: assign `elem_value` to each
    // one when it is given, and apply the type's own default initialization
    // otherwise.  Nothing is emitted when there is nothing to apply.
    void emit_array_component_default_init_stmts(
            ASR::expr_t* arr_expr,
            ASR::Struct_t* elem_struct,
            ASR::expr_t* elem_value,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        emit_per_element_stmts(arr_expr, "_intent_out_init_idx_",
            current_scope, loc, out_stmts,
            [&](ASR::expr_t* elem_ref, Vec<ASR::stmt_t*>& body) {
                if (elem_value != nullptr) {
                    // Nothing is pushed when this returns false.
                    (void)emit_value_assignment(elem_ref, elem_value,
                        current_scope, loc, body);
                } else {
                    emit_struct_default_init_stmts(elem_ref, elem_struct,
                        current_scope, loc, body);
                }
            });
    }

    // Run the statements that `emit_body` emits for one element of
    // `arr_expr` (given a reference to it) once for every element.  Nothing
    // is emitted, and no index variable is left behind, when it emits
    // nothing.
    template <typename F>
    void emit_per_element_stmts(
            ASR::expr_t* arr_expr,
            const std::string& idx_prefix,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts,
            F emit_body) {
        int n_dims = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::expr_type(arr_expr));
        Vec<ASR::expr_t*> idx_vars;
        PassUtils::create_idx_vars(idx_vars, n_dims, loc, al, current_scope,
            idx_prefix);
        ASR::expr_t* elem_ref = PassUtils::create_array_ref(arr_expr,
            idx_vars, al, current_scope);
        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        emit_body(elem_ref, body);
        if (body.size() == 0) {
            // The index variables are not used after all.
            for (size_t d = 0; d < idx_vars.size(); d++) {
                current_scope->erase_symbol(ASRUtils::symbol_name(
                    ASR::down_cast<ASR::Var_t>(idx_vars[d])->m_v));
            }
            return;
        }
        emit_array_loops(arr_expr, idx_vars, body, loc, out_stmts);
    }

    // Run `body` once for every element of `arr_expr`, with `idx_vars` (one
    // per dimension, first dimension innermost) running over its bounds.
    // Nothing is emitted for an empty body.
    void emit_array_loops(
            ASR::expr_t* arr_expr,
            Vec<ASR::expr_t*>& idx_vars,
            Vec<ASR::stmt_t*>& body,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        if (body.size() == 0) return;

        Vec<ASR::stmt_t*> current_body = body;
        for (size_t d = 0; d < idx_vars.size(); d++) {
            ASR::do_loop_head_t head;
            head.m_v = idx_vars[d];
            head.m_start = PassUtils::get_bound(arr_expr, d + 1, "lbound",
                al, 4);
            head.m_end = PassUtils::get_bound(arr_expr, d + 1, "ubound",
                al, 4);
            head.m_increment = ASRUtils::make_IntegerConstant_util(al,
                loc, 1, ASRUtils::expr_type(idx_vars[d]));
            head.loc = loc;

            ASR::stmt_t* doloop = ASRUtils::STMT(
                ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head, current_body.p,
                    current_body.size(), nullptr, 0));
            // The loop keeps the buffer of current_body as its body.
            Vec<ASR::stmt_t*> loop;
            loop.reserve(al, 1);
            loop.push_back(al, doloop);
            current_body = loop;
        }

        for (size_t i = 0; i < current_body.size(); i++) {
            out_stmts.push_back(al, current_body[i]);
        }
    }

    void emit_struct_default_init_stmts(
            ASR::expr_t* struct_expr,
            ASR::Struct_t* struct_type,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        ASR::Struct_t* st = struct_type;
        while (st != nullptr) {
            for (auto& m : st->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
                ASR::Variable_t* m_var = ASR::down_cast<ASR::Variable_t>(
                    m.second);
                if (m_var->m_symbolic_value == nullptr) {
                    // A component of a derived type carries its own type's
                    // default initialization even when the component itself
                    // has no default.  The dynamic type of a polymorphic
                    // component decides its initialization, which is not
                    // known here.
                    ASR::Struct_t* m_struct = component_struct_type(m_var);
                    if (m_struct != nullptr &&
                            !ASRUtils::is_class_type(m_var->m_type)) {
                        ASR::expr_t* nested_expr = ASRUtils::EXPR(
                            ASRUtils::getStructInstanceMember_t(al, loc,
                                (ASR::asr_t*)struct_expr, m.second,
                                m.second, current_scope));
                        emit_struct_default_init_stmts(nested_expr, m_struct,
                            current_scope, loc, out_stmts);
                        continue;
                    }
                    // The same holds for every element of an array
                    // component of a derived type.
                    ASR::Struct_t* elem_struct =
                        array_component_struct_type(m_var);
                    if (elem_struct != nullptr) {
                        ASR::expr_t* arr_expr = ASRUtils::EXPR(
                            ASRUtils::getStructInstanceMember_t(al, loc,
                                (ASR::asr_t*)struct_expr, m.second,
                                m.second, current_scope));
                        emit_array_component_default_init_stmts(arr_expr,
                            elem_struct, nullptr, current_scope, loc,
                            out_stmts);
                    }
                    continue;
                }
                if (ASRUtils::is_allocatable(m_var->m_type)) continue;

                ASR::expr_t* member_expr = ASRUtils::EXPR(
                    ASRUtils::getStructInstanceMember_t(al, loc,
                        (ASR::asr_t*)struct_expr, m.second,
                        m.second, current_scope));

                ASR::stmt_t* init_stmt = nullptr;
                if (ASRUtils::is_pointer(m_var->m_type)) {
                    if (!ASR::is_a<ASR::PointerNullConstant_t>(
                            *m_var->m_symbolic_value)) {
                        // A pointer with a default target is associated with
                        // that target again. The target can name what only
                        // the type's own scope sees, so it is imported.
                        init_stmt = ASRUtils::STMT(
                            ASRUtils::make_Associate_t_util(al, loc,
                                member_expr, import_expr_references(al,
                                    m_var->m_symbolic_value,
                                    current_scope)));
                        out_stmts.push_back(al, init_stmt);
                        continue;
                    }
                    // A null default is rebuilt as a PointerNullConstant
                    // using `member_expr` as its `var_expr`, and its type, so
                    // codegen can resolve the underlying procedure interface
                    // (when the pointer targets a procedure) without relying
                    // on a symbol from the declaring module's scope. The
                    // type of the default itself can be the interface as a
                    // template declares it.
                    ASR::expr_t* null_value = ASRUtils::EXPR(
                        ASR::make_PointerNullConstant_t(al, loc,
                            ASRUtils::expr_type(member_expr), member_expr));
                    init_stmt = ASRUtils::STMT(
                        ASRUtils::make_Associate_t_util(al, loc,
                            member_expr, null_value));
                } else {
                    // Use the folded value, not `m_symbolic_value`: the
                    // symbolic form may name a constant declared in the type's
                    // own module, which is not in scope where these statements
                    // are emitted.
                    if (m_var->m_value == nullptr) {
                        // An array of a derived type whose default is one
                        // structure constructor, `parts(2) = t(4, 2.5)`, does
                        // not fold: the default is an `ArrayBroadcast` of
                        // that constructor.  Assigning the broadcast itself
                        // produces a node the backends cannot lower, so the
                        // constructor is assigned to every element instead.
                        ASR::Struct_t* elem_struct =
                            array_component_struct_type(m_var);
                        ASR::expr_t* elem_value = broadcast_struct_value(
                            m_var->m_symbolic_value);
                        if (elem_struct != nullptr && elem_value != nullptr) {
                            emit_array_component_default_init_stmts(
                                member_expr, elem_struct, elem_value,
                                current_scope, loc, out_stmts);
                        }
                        continue;
                    }
                    // Nothing is pushed when this returns false, so there is
                    // nothing for the caller to undo.
                    (void)emit_value_assignment(member_expr, m_var->m_value,
                        current_scope, loc, out_stmts);
                    continue;
                }
                out_stmts.push_back(al, init_stmt);
            }
            if (st->m_parent != nullptr) {
                st = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(st->m_parent));
            } else {
                st = nullptr;
            }
        }
    }

    // Default-initialize the elements of derived-type array components (that
    // have no default of their own) of `struct_expr` and of its derived-type
    // components: what the code generator's entry initialization of a scalar
    // `intent(out)` dummy leaves out.
    void emit_array_element_default_init_stmts(
            ASR::expr_t* struct_expr,
            ASR::Struct_t* struct_type,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        for (ASR::Struct_t* st = struct_type; st != nullptr;
                st = st->m_parent ? ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(st->m_parent))
                    : nullptr) {
            for (auto& m : st->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
                ASR::Variable_t* m_var = ASR::down_cast<ASR::Variable_t>(
                    m.second);
                if (m_var->m_symbolic_value != nullptr) continue;
                ASR::Struct_t* m_struct = component_struct_type(m_var);
                if (m_struct != nullptr &&
                        !ASRUtils::is_class_type(m_var->m_type)) {
                    ASR::expr_t* nested_expr = ASRUtils::EXPR(
                        ASRUtils::getStructInstanceMember_t(al, loc,
                            (ASR::asr_t*)struct_expr, m.second, m.second,
                            current_scope));
                    emit_array_element_default_init_stmts(nested_expr,
                        m_struct, current_scope, loc, out_stmts);
                    continue;
                }
                ASR::Struct_t* elem_struct = array_component_struct_type(m_var);
                if (elem_struct != nullptr) {
                    ASR::expr_t* arr_expr = ASRUtils::EXPR(
                        ASRUtils::getStructInstanceMember_t(al, loc,
                            (ASR::asr_t*)struct_expr, m.second, m.second,
                            current_scope));
                    emit_array_component_default_init_stmts(arr_expr,
                        elem_struct, nullptr, current_scope, loc, out_stmts);
                }
            }
        }
    }

    // Whether finalizing an entity of this type emits anything: the type has
    // a final subroutine, or one of its components (or a component it
    // inherits) is of a type for which this holds.  A component whose type
    // has nothing to finalize is left alone, so that a program that has no
    // finalization to do is unchanged by this pass.  `visited` guards against
    // a malformed cyclic type or parent chain.
    static bool struct_needs_finalization(ASR::Struct_t* st,
            std::set<ASR::Struct_t*>& visited) {
        if (st == nullptr || visited.find(st) != visited.end()) {
            return false;
        }
        visited.insert(st);
        ASR::Struct_t* level = st;
        while (level != nullptr) {
            if (level->n_member_functions > 0) return true;
            for (auto& m : level->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
                ASR::Variable_t* m_var = ASR::down_cast<ASR::Variable_t>(
                    m.second);
                if (struct_needs_finalization(
                        finalizable_component_struct_type(m_var), visited)) {
                    return true;
                }
            }
            if (level->m_parent != nullptr) {
                level = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(level->m_parent));
            } else {
                level = nullptr;
            }
        }
        return false;
    }

    // The derived type of a component this pass finalizes on entry, or of
    // the elements of such an array component; nullptr for any other
    // component.  An allocatable one is finalized when it is deallocated
    // (emit_struct_cleanup_stmts emits that deallocation); a pointer one is
    // never finalized; and the dynamic type of a polymorphic one, which
    // decides what applies to it, is not known here.
    static ASR::Struct_t* finalizable_component_struct_type(
            ASR::Variable_t* m_var) {
        if (ASRUtils::is_allocatable(m_var->m_type) ||
                ASRUtils::is_pointer(m_var->m_type)) return nullptr;
        if (ASRUtils::is_class_type(m_var->m_type)) return nullptr;
        ASR::Struct_t* st = component_struct_type(m_var);
        if (st != nullptr) return st;
        return array_component_struct_type(m_var);
    }

    // Call the final subroutines of `st` itself with `entity_expr` as the
    // entity being finalized (F2018 7.5.6.2, step 1).
    void emit_final_calls(
            ASR::expr_t* entity_expr,
            ASR::Struct_t* st,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        ASR::Function_t *selected = select_final_procedure(st,
            ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(entity_expr)));
        if (selected != nullptr) {
            std::string final_proc_name = selected->m_name;
            ASR::symbol_t* final_sym = &selected->base;

            ASR::symbol_t* local_final_sym =
                current_scope->resolve_symbol(final_proc_name);
            std::string local_name = final_proc_name;
            if (local_final_sym != nullptr &&
                    ASRUtils::symbol_get_past_external(local_final_sym) !=
                        final_sym) {
                // Another symbol of that name is visible here, so the final
                // subroutine is brought in under a name of its own rather
                // than calling whatever the name resolves to.
                local_final_sym = nullptr;
                local_name = current_scope->get_unique_name(final_proc_name);
            }
            if (local_final_sym == nullptr) {
                std::string module_name = "";
                ASR::asr_t* owner = st->m_symtab->parent->asr_owner;
                if (owner && ASR::is_a<ASR::symbol_t>(*owner)) {
                    module_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::symbol_t>(owner));
                }
                ASR::asr_t* ext = ASR::make_ExternalSymbol_t(al, loc,
                    current_scope, s2c(al, local_name), final_sym,
                    s2c(al, module_name), nullptr, 0,
                    s2c(al, final_proc_name), ASR::accessType::Private);
                current_scope->add_symbol(local_name,
                    ASR::down_cast<ASR::symbol_t>(ext));
                local_final_sym = ASR::down_cast<ASR::symbol_t>(ext);
            }

            Vec<ASR::call_arg_t> call_args;
            call_args.reserve(al, 1);
            ASR::call_arg_t call_arg;
            call_arg.loc = loc;
            call_arg.m_value = entity_expr;
            call_args.push_back(al, call_arg);

            out_stmts.push_back(al, ASRUtils::STMT(
                ASR::make_SubroutineCall_t(al, loc, local_final_sym,
                    local_final_sym, call_args.p, call_args.n, nullptr,
                    false)));
        }
    }

    // Finalize the array `arr_expr`, whose elements are of type `st`
    // (F2018 7.5.6.2).  Step 1 calls the final subroutine whose dummy argument
    // has the rank of the array with the whole array, or else an elemental
    // one for every element; a nonelemental one of any other rank is not
    // called.  Step 2 then finalizes the components of every element.
    void emit_array_finalize_stmts(
            ASR::expr_t* arr_expr,
            ASR::Struct_t* st,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts) {
        int rank = ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::expr_type(arr_expr));
        ASR::Function_t* final_proc = select_final_procedure(st, rank);
        if (final_proc != nullptr) {
            ASR::ttype_t* dummy_type = ASRUtils::expr_type(
                final_proc->m_args[0]);
            if (ASRUtils::extract_n_dims_from_ttype(dummy_type) == rank) {
                ASR::array_physical_typeType arg_phys =
                    ASRUtils::extract_physical_type(
                        ASRUtils::expr_type(arr_expr));
                ASR::array_physical_typeType dummy_phys =
                    ASRUtils::extract_physical_type(dummy_type);
                ASR::expr_t* arg = arr_expr;
                if (arg_phys != dummy_phys) {
                    arg = ASRUtils::EXPR(
                        ASRUtils::make_ArrayPhysicalCast_t_util(al, loc,
                            arr_expr, arg_phys, dummy_phys,
                            ASRUtils::duplicate_type(al,
                                ASRUtils::expr_type(arr_expr), nullptr,
                                dummy_phys, true),
                            nullptr));
                }
                emit_final_calls(arg, st, current_scope, loc, out_stmts);
            } else {
                emit_per_element_stmts(arr_expr, "_intent_out_final_idx_",
                    current_scope, loc, out_stmts,
                    [&](ASR::expr_t* elem_ref, Vec<ASR::stmt_t*>& body) {
                        emit_final_calls(elem_ref, st, current_scope, loc,
                            body);
                    });
            }
        }
        emit_per_element_stmts(arr_expr, "_intent_out_final_idx_",
            current_scope, loc, out_stmts,
            [&](ASR::expr_t* elem_ref, Vec<ASR::stmt_t*>& body) {
                emit_struct_component_finalize_stmts(elem_ref, st,
                    current_scope, loc, body);
            });
    }

    // Finalize the finalizable components of `struct_expr` (F2018 7.5.6.2,
    // step 2).  A component of derived type is an entity in its own right, so
    // the same sequence applies to it: its type's final subroutines first,
    // then its own components.  `finalizable_component_struct_type` says
    // which components this covers.
    //
    // For a scalar entity, `parent_component` also finalizes the parent
    // component afterwards (step 3): an entity of the parent type, whose
    // final subroutines run with it, followed by its own components and its
    // own parent component.  Without it, as for the elements of an array
    // entity, whose parent component is an array that this pass does not
    // form, the inherited components are finalized with the entity's own
    // and no final subroutine of a parent type is called.
    void emit_struct_component_finalize_stmts(
            ASR::expr_t* struct_expr,
            ASR::Struct_t* struct_type,
            SymbolTable* current_scope,
            const Location& loc,
            Vec<ASR::stmt_t*>& out_stmts,
            bool parent_component = false) {
        ASR::Struct_t* st = struct_type;
        while (st != nullptr) {
            for (auto& m : st->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
                ASR::Variable_t* m_var = ASR::down_cast<ASR::Variable_t>(
                    m.second);
                ASR::Struct_t* m_struct =
                    finalizable_component_struct_type(m_var);
                if (m_struct == nullptr) continue;
                std::set<ASR::Struct_t*> visited;
                if (!struct_needs_finalization(m_struct, visited)) continue;

                ASR::expr_t* member_expr = ASRUtils::EXPR(
                    ASRUtils::getStructInstanceMember_t(al, loc,
                        (ASR::asr_t*)struct_expr, m.second, m.second,
                        current_scope));
                if (ASRUtils::is_array(m_var->m_type)) {
                    emit_array_finalize_stmts(member_expr, m_struct,
                        current_scope, loc, out_stmts);
                    continue;
                }
                emit_final_calls(member_expr, m_struct, current_scope, loc,
                    out_stmts);
                emit_struct_component_finalize_stmts(member_expr, m_struct,
                    current_scope, loc, out_stmts, true);
            }
            ASR::Struct_t* parent = st->m_parent == nullptr ? nullptr
                : ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(st->m_parent));
            if (parent_component && parent != nullptr) {
                std::set<ASR::Struct_t*> visited;
                if (struct_needs_finalization(parent, visited)) {
                    ASR::expr_t* parent_expr = ASRUtils::EXPR(
                        ASRUtils::getStructInstanceMember_t(al, loc,
                            (ASR::asr_t*)struct_expr, &parent->base,
                            &parent->base, current_scope));
                    emit_final_calls(parent_expr, parent, current_scope, loc,
                        out_stmts);
                    emit_struct_component_finalize_stmts(parent_expr, parent,
                        current_scope, loc, out_stmts, true);
                }
                break;
            }
            st = parent;
        }
    }

    void emit_struct_cleanup_stmts(
            ASR::expr_t* struct_expr,
            ASR::Struct_t* struct_type,
            SymbolTable* current_scope,
            const Location& loc,
            ASR::ttype_t* logical_type,
            Vec<ASR::stmt_t*>& out_stmts) {
        ASR::Struct_t* st = struct_type;
        while (st != nullptr) {
            for (auto& m : st->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
                ASR::Variable_t* m_var = ASR::down_cast<ASR::Variable_t>(
                    m.second);
                ASR::ttype_t* m_type = m_var->m_type;

                ASR::expr_t* member_expr = ASRUtils::EXPR(
                    ASRUtils::getStructInstanceMember_t(al, loc,
                        (ASR::asr_t*)struct_expr, m.second,
                        m.second, current_scope));

                if (ASRUtils::is_allocatable(m_type)) {
                    Vec<ASR::expr_t*> alloc_args;
                    alloc_args.reserve(al, 1);
                    alloc_args.push_back(al, member_expr);
                    ASR::expr_t* is_alloc = ASRUtils::EXPR(
                        ASR::make_IntrinsicImpureFunction_t(al, loc,
                            static_cast<int64_t>(
                                ASRUtils::IntrinsicImpureFunctions::Allocated),
                            alloc_args.p, alloc_args.n, 0, logical_type,
                            nullptr));

                    Vec<ASR::expr_t*> dealloc_args;
                    dealloc_args.reserve(al, 1);
                    dealloc_args.push_back(al, member_expr);
                    ASR::stmt_t* dealloc_stmt = ASRUtils::STMT(
                        ASR::make_ExplicitDeallocate_t(al, loc,
                            dealloc_args.p, dealloc_args.n, nullptr, nullptr));

                    Vec<ASR::stmt_t*> if_body;
                    if_body.reserve(al, 1);
                    if_body.push_back(al, dealloc_stmt);
                    ASR::stmt_t* if_stmt = ASRUtils::STMT(ASR::make_If_t(
                        al, loc, nullptr, is_alloc, if_body.p, if_body.n,
                        nullptr, 0));
                    out_stmts.push_back(al, if_stmt);
                    continue;
                }

                ASR::Struct_t* m_struct = component_struct_type(m_var);
                if (m_struct != nullptr) {
                    emit_struct_cleanup_stmts(member_expr, m_struct,
                        current_scope, loc, logical_type, out_stmts);
                    continue;
                }

                // Every element of an array component of a derived type has
                // its allocatable components deallocated as well.
                ASR::Struct_t* elem_struct =
                    array_component_struct_type(m_var);
                if (elem_struct == nullptr) continue;
                emit_per_element_stmts(member_expr,
                    "_intent_out_dealloc_idx_", current_scope, loc,
                    out_stmts,
                    [&](ASR::expr_t* elem_ref, Vec<ASR::stmt_t*>& body) {
                        emit_struct_cleanup_stmts(elem_ref, elem_struct,
                            current_scope, loc, logical_type, body);
                    });
            }
            if (st->m_parent != nullptr) {
                st = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(st->m_parent));
            } else {
                st = nullptr;
            }
        }
    }
    
    void emit_array_of_struct_entry_stmts(
            ASR::expr_t* arr_expr,
            ASR::Struct_t* struct_type,
            int n_dims,
            SymbolTable* current_scope,
            const Location& loc,
            ASR::ttype_t* logical_type,
            bool is_polymorphic,
            Vec<ASR::stmt_t*>& out_stmts) {
        Vec<ASR::expr_t*> idx_vars;
        PassUtils::create_idx_vars(idx_vars, n_dims, loc, al, current_scope,
            "_intent_out_dealloc_idx_");

        ASR::expr_t* arr_ref = PassUtils::create_array_ref(arr_expr,
            idx_vars, al, current_scope);

        Vec<ASR::stmt_t*> innermost_body;
        innermost_body.reserve(al, 1);
        if (!is_polymorphic) {
            emit_struct_component_finalize_stmts(arr_ref, struct_type,
                current_scope, loc, innermost_body);
        }
        emit_struct_cleanup_stmts(arr_ref, struct_type, current_scope,
            loc, logical_type, innermost_body);
        emit_struct_default_init_stmts(arr_ref, struct_type,
            current_scope, loc, innermost_body);

        emit_array_loops(arr_expr, idx_vars, innermost_body, loc, out_stmts);
    }

    // Helper: Wrap statement in optional presence check if needed
    ASR::stmt_t* wrap_optional_check(Location loc, ASR::expr_t* var_expr,
                                      ASR::presenceType presence, ASR::stmt_t* stmt_to_wrap) {
        if (presence != ASR::presenceType::Optional) {
            return stmt_to_wrap;
        }

        // Create present(var_expr) check
        ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));  // 4 = default logical kind
        Vec<ASR::expr_t*> present_args;
        present_args.reserve(al, 1);
        present_args.push_back(al, var_expr);

        ASR::expr_t* is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
            al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present),
            present_args.p, present_args.n, 0, logical_type, nullptr));

        // Wrap stmt_to_wrap in: if (present(var_expr)) then stmt_to_wrap end if
        Vec<ASR::stmt_t*> present_body;
        present_body.reserve(al, 1);
        present_body.push_back(al, stmt_to_wrap);

        return ASRUtils::STMT(ASR::make_If_t(
            al, loc, nullptr, is_present, present_body.p, present_body.n, nullptr, 0));
    }

    // The body of the reset procedure of `st`; see add_reset_bindings.
    void emit_reset_body(
            ASR::Struct_t* st,
            ASR::expr_t* self,
            ASR::expr_t* is_element,
            SymbolTable* scope,
            const Location& loc,
            ASR::ttype_t* logical_type,
            Vec<ASR::stmt_t*>& out_stmts) {
        if (struct_hierarchy_has_array_finalizer(st)) {
            Vec<ASR::stmt_t*> return_body;
            return_body.reserve(al, 1);
            return_body.push_back(al, ASRUtils::STMT(
                ASR::make_Return_t(al, loc)));
            out_stmts.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc,
                nullptr, is_element, return_body.p, return_body.n, nullptr,
                0)));
        }
        if (!st->m_is_abstract) {
            Vec<ASR::stmt_t*> object_body;
            object_body.reserve(al, 1);
            if (struct_hierarchy_has_finalizer(st)) {
                emit_final_calls(self, st, scope, loc, object_body);
            }
            emit_struct_component_finalize_stmts(self, st, scope, loc,
                object_body, true);
            Vec<ASR::stmt_t*> element_body;
            element_body.reserve(al, 1);
            emit_struct_component_finalize_stmts(self, st, scope, loc,
                element_body);
            if (object_body.size() > 0 || element_body.size() > 0) {
                out_stmts.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc,
                    nullptr, is_element, element_body.p, element_body.n,
                    object_body.p, object_body.n)));
            }
        }
        emit_struct_cleanup_stmts(self, st, scope, loc, logical_type,
            out_stmts);
        emit_struct_default_init_stmts(self, st, scope, loc, out_stmts);
    }

    // Call the reset binding `binding` of the declared type of the polymorphic
    // `object`, which dispatches on its dynamic type; see add_reset_bindings.
    ASR::stmt_t* make_reset_call(
            ASR::symbol_t* binding,
            ASR::expr_t* object,
            bool is_element,
            SymbolTable* scope,
            const Location& loc,
            ASR::ttype_t* logical_type) {
        ASR::symbol_t* local_binding = ASRUtils::import_symbol(al, binding,
            scope, ASR::accessType::Private, "1_");
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 2);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = object;
        args.push_back(al, arg);
        arg.m_value = ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc,
            is_element, logical_type));
        args.push_back(al, arg);
        return ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
            local_binding, local_binding, args.p, args.n, object, false));
    }

public:
    IntentOutDeallocateVisitor(Allocator& al_) : al(al_) {}

    // Give every derived type of `unit` a binding to a procedure that
    // finalizes an object of that type (its own final subroutines, its
    // finalizable components and its parent component), deallocates its
    // allocatable components and applies its default initialization. Each
    // type's binding overrides its parent's, so a call through a polymorphic
    // object reaches the one of its dynamic type.
    //
    // The second argument of the procedure tells whether the object is an
    // element of an array that is being reset. The final subroutines of the
    // type then apply to the array, not to the element (F2018 7.5.6.2), so
    // only the finalizable components of the element are finalized. If the
    // type has a final subroutine that can apply to an array, nothing is done:
    // it has to run before the components are reset, and it is not called yet
    // (#14078).
    //
    // A type gets the binding in every unit that sees it, whether or not the
    // unit has a polymorphic entity or an intent(out) dummy: any unit can
    // lay out the type's vtable (to copy an object of the type, say), and
    // all of them have to lay out the same one.
    //
    // Under separate compilation, each non-runtime module owns the reset
    // procedures of its own types: the translation unit that compiles the
    // module defines and exports them in the module's scope, while any unit
    // that loads the module from its `.mod` file emits only external
    // declarations in the loaded module's scope so that no duplicate private
    // bodies are emitted into importing object files. The same ownership
    // applies to modules defined in a unit built with `export_public_symbols`
    // (such as a shared library), whose consumers load the module with
    // `m_host_only_object` set and reference the exported reset procedures.
    // Otherwise, outside separate compilation, module files are written before
    // this pass and a module's own object file is empty, so each unit keeps a
    // private procedure in its translation unit scope.
    void add_reset_bindings(ASR::TranslationUnit_t &unit,
            bool separate_compilation, bool export_public_symbols) {
        ResetTypeCollector collector;
        collector.visit_TranslationUnit(unit);
        // An interactive cell extends earlier cells whose snapshotted types
        // do not carry pass-synthesized reset bindings yet.
        for (SymbolTable *earlier = unit.m_symtab->parent; earlier != nullptr;
                earlier = earlier->parent) {
            if (!ASRUtils::is_tu_scope(earlier)) {
                continue;
            }
            for (const auto &entry : earlier->get_scope()) {
                if (ASR::is_a<ASR::Struct_t>(*entry.second)) {
                    collector.structs.push_back(ASR::down_cast<ASR::Struct_t>(entry.second));
                    continue;
                }
                if (!ASR::is_a<ASR::Module_t>(*entry.second)) continue;
                auto *module = ASR::down_cast<ASR::Module_t>(entry.second);
                for (const auto &item : module->m_symtab->get_scope()) {
                    if (ASR::is_a<ASR::Struct_t>(*item.second)) {
                        collector.structs.push_back(ASR::down_cast<ASR::Struct_t>(item.second));
                    }
                }
            }
        }
        auto is_in_unit = [&](SymbolTable *s) {
            for (; s != nullptr; s = s->parent) {
                if (s == unit.m_symtab) return true;
            }
            return false;
        };
        std::set<ASR::Struct_t*> seen;
        // The parent of a type can be loaded from a module without being
        // in this unit's scope.
        for (size_t i = 0; i < collector.structs.size(); i++) {
            ASR::Struct_t* st = collector.structs[i];
            if (!seen.insert(st).second || st->m_parent == nullptr) continue;
            ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(
                st->m_parent);
            LCOMPILERS_ASSERT(parent != nullptr &&
                ASR::is_a<ASR::Struct_t>(*parent));
            collector.structs.push_back(ASR::down_cast<ASR::Struct_t>(parent));
        }
        seen.clear();
        for (ASR::Struct_t* st : collector.structs) {
            if (!seen.insert(st).second ||
                    !can_have_reset_binding(unit.m_symtab, st)) {
                continue;
            }
            // A type of an earlier unit of an interactive session may have
            // its binding already; refresh its procedure if it belonged to a
            // previous cell's pass-only scope that is no longer in this unit.
            ASR::symbol_t* existing = st->m_symtab->get_symbol(
                intent_out_reset_binding_name);
            if (existing != nullptr) {
                LCOMPILERS_ASSERT(
                    ASR::is_a<ASR::StructMethodDeclaration_t>(*existing));
                auto *existing_md = ASR::down_cast<ASR::StructMethodDeclaration_t>(existing);
                LCOMPILERS_ASSERT(existing_md->m_proc != nullptr);
                SymbolTable *existing_proc_scope =
                    ASRUtils::symbol_parent_symtab(existing_md->m_proc);
                if (is_in_unit(existing_proc_scope)) {
                    reset_bindings[st] = existing;
                    continue;
                }
            }
            ASR::symbol_t* owner = ASRUtils::get_asr_owner(&st->base);
            ASR::Module_t* owner_mod =
                (owner != nullptr && ASR::is_a<ASR::Module_t>(*owner))
                ? ASR::down_cast<ASR::Module_t>(owner) : nullptr;
            bool is_separate_mod = owner_mod != nullptr
                && is_in_unit(owner_mod->m_symtab)
                && !ASRUtils::is_header_only_runtime_module(*owner_mod)
                && (separate_compilation || owner_mod->m_host_only_object
                    || (export_public_symbols && !owner_mod->m_loaded_from_mod));
            bool defined_elsewhere = is_separate_mod
                && owner_mod->m_loaded_from_mod;
            SymbolTable* proc_scope = is_separate_mod
                ? owner_mod->m_symtab
                : ((owner_mod != nullptr || !is_in_unit(st->m_symtab->parent))
                    ? unit.m_symtab : st->m_symtab->parent);
            const Location &loc = st->base.base.loc;
            std::string base_proc_name =
                std::string(intent_out_reset_binding_name) + "_" + st->m_name;
            std::string proc_name = is_separate_mod
                ? base_proc_name
                : proc_scope->get_unique_name(base_proc_name, false);
            SymbolTable* fn_scope = al.make_new<SymbolTable>(proc_scope);
            ASR::symbol_t* type_decl = ASRUtils::import_type_declaration(al,
                &st->base, fn_scope);
            ASR::symbol_t* self = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, fn_scope,
                    s2c(al, "self"), nullptr, 0, ASR::intentType::InOut,
                    nullptr, nullptr, ASR::storage_typeType::Default,
                    ASRUtils::make_StructType_t_util(al, loc, type_decl,
                        false),
                    type_decl, ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            fn_scope->add_symbol("self", self);
            ASR::expr_t* self_expr = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, self));
            ASR::ttype_t* logical_type = ASRUtils::TYPE(
                ASR::make_Logical_t(al, loc, 4));
            ASR::symbol_t* is_element = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, fn_scope,
                    s2c(al, "is_element"), nullptr, 0, ASR::intentType::In,
                    nullptr, nullptr, ASR::storage_typeType::Default,
                    logical_type, nullptr, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::presenceType::Required,
                    false));
            fn_scope->add_symbol("is_element", is_element);
            ASR::expr_t* is_element_expr = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, is_element));
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 1);
            if (!defined_elsewhere) {
                emit_reset_body(st, self_expr, is_element_expr, fn_scope,
                    loc, logical_type, body);
            }
            Vec<ASR::expr_t*> args;
            args.reserve(al, 2);
            args.push_back(al, self_expr);
            args.push_back(al, is_element_expr);
            ASR::abiType proc_abi = defined_elsewhere
                ? ASR::abiType::ExternalUndefined : ASR::abiType::Source;
            ASR::accessType proc_access = is_separate_mod
                ? ASR::accessType::Public : ASR::accessType::Private;
            ASR::symbol_t* proc = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Function_t_util(al, loc, fn_scope,
                    s2c(al, proc_name), nullptr, 0, args.p, args.n,
                    body.p, body.n, nullptr, proc_abi,
                    proc_access, ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0, false,
                    false, false));
            proc_scope->add_symbol(proc_name, proc);
            if (existing != nullptr) {
                auto *existing_md = ASR::down_cast<ASR::StructMethodDeclaration_t>(existing);
                existing_md->m_proc = proc;
                existing_md->m_proc_name = s2c(al, proc_name);
                reset_bindings[st] = existing;
            } else {
                // Public, so that the binding of an extension declared in
                // another module overrides it.
                ASR::symbol_t* binding = ASR::down_cast<ASR::symbol_t>(
                    ASR::make_StructMethodDeclaration_t(al, loc, st->m_symtab,
                        s2c(al, intent_out_reset_binding_name), nullptr,
                        s2c(al, proc_name), proc, ASR::abiType::Source, false,
                        false, ASR::accessType::Public));
                st->m_symtab->add_symbol(intent_out_reset_binding_name, binding);
                reset_bindings[st] = binding;
            }
        }
    }

    // What an intent(out) dummy of derived type gets on entry, less the
    // finalization; see initialize_function_result_on_entry.
    void emit_function_result_entry_stmts(ASR::Function_t &fn,
            ASR::expr_t *result, Vec<ASR::stmt_t*> &out_stmts) {
        ASR::Variable_t* result_var = ASRUtils::EXPR2VAR(result);
        ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(
            result_var->m_type_declaration);
        LCOMPILERS_ASSERT(decl_sym != nullptr &&
            ASR::is_a<ASR::Struct_t>(*decl_sym));
        ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(decl_sym);
        Location loc = result_var->base.base.loc;
        ASR::ttype_t* logical_type = ASRUtils::TYPE(
            ASR::make_Logical_t(al, loc, 4));
        if (ASRUtils::is_array(result_var->m_type)) {
            emit_per_element_stmts(result, "_result_init_idx_", fn.m_symtab,
                loc, out_stmts,
                [&](ASR::expr_t* elem_ref, Vec<ASR::stmt_t*>& body) {
                    emit_struct_cleanup_stmts(elem_ref, struct_type,
                        fn.m_symtab, loc, logical_type, body);
                    emit_struct_default_init_stmts(elem_ref, struct_type,
                        fn.m_symtab, loc, body);
                });
            return;
        }
        emit_struct_default_init_stmts(result, struct_type, fn.m_symtab, loc,
            out_stmts);
        emit_struct_cleanup_stmts(result, struct_type, fn.m_symtab, loc,
            logical_type, out_stmts);
    }

    // See apply_intent_out_on_entry.
    void emit_intent_out_dummy_entry(ASR::Function_t &fn, size_t i) {
        if (is_compiler_generated(fn)) {
            return;
        }
        Vec<ASR::stmt_t*> stmts;
        stmts.reserve(al, 1);
        emit_intent_out_arg_entry_stmts(fn, i, stmts);
        prepend_stmts(fn, stmts);
    }

    // See finalize_entity.
    void emit_entity_finalization(ASR::expr_t *entity, SymbolTable *scope,
            Vec<ASR::stmt_t*> &out_stmts) {
        ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(entity));
        LCOMPILERS_ASSERT(decl_sym != nullptr &&
            ASR::is_a<ASR::Struct_t>(*decl_sym));
        ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(decl_sym);
        const Location &loc = entity->base.loc;
        if (struct_hierarchy_has_finalizer(struct_type)) {
            emit_final_calls(entity, struct_type, scope, loc, out_stmts);
        }
        emit_struct_component_finalize_stmts(entity, struct_type, scope, loc,
            out_stmts, !ASRUtils::is_array(ASRUtils::expr_type(entity)));
    }

    void emit_entity_default_init(ASR::expr_t *entity, SymbolTable *scope,
            Vec<ASR::stmt_t*> &out_stmts) {
        ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(entity));
        LCOMPILERS_ASSERT(decl_sym != nullptr &&
            ASR::is_a<ASR::Struct_t>(*decl_sym));
        ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(decl_sym);
        const Location &loc = entity->base.loc;
        if (ASRUtils::is_array(ASRUtils::expr_type(entity))) {
            emit_array_component_default_init_stmts(entity, struct_type,
                nullptr, scope, loc, out_stmts);
        } else {
            emit_struct_default_init_stmts(entity, struct_type, scope, loc,
                out_stmts);
        }
    }

    // Compiler-generated intrinsic implementations handle their own
    // intent(out) dummies.  They are recognized by a compiler-generated
    // name, or as an implementation in a lfortran_intrinsic_* module.
    static bool is_compiler_generated(const ASR::Function_t &x) {
        ASR::FunctionType_t* func_type = ASRUtils::get_FunctionType(&x);
        std::string func_name = x.m_name;
        bool is_compiler_generated = ASRUtils::is_compiler_generated_name(func_name);
        if (!is_compiler_generated && func_type->m_deftype == ASR::deftypeType::Implementation) {
            ASR::asr_t* parent = x.m_symtab->parent->asr_owner;
            if (parent && ASR::is_a<ASR::symbol_t>(*parent) &&
                    ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(parent))) {
                std::string mod_name = ASR::down_cast<ASR::Module_t>(
                    ASR::down_cast<ASR::symbol_t>(parent))->m_name;
                if (mod_name.rfind("lfortran_intrinsic_", 0) == 0) {
                    is_compiler_generated = true;
                }
            }
        }
        return is_compiler_generated;
    }

    // Append to `dealloc_stmts` what the dummy `xx.m_args[i]` gets on entry
    // to `xx` when it is intent(out): its finalization, the deallocation of
    // it or of its allocatable components, and its default initialization.
    void emit_intent_out_arg_entry_stmts(ASR::Function_t &xx, size_t i,
            Vec<ASR::stmt_t*> &dealloc_stmts) {
        ASR::expr_t* arg_expr = xx.m_args[i];
        if (!ASR::is_a<ASR::Var_t>(*arg_expr)) return;

        ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(arg_expr)->m_v;
        ASR::symbol_t* arg_sym_deref = ASRUtils::symbol_get_past_external(arg_sym);
        if (!ASR::is_a<ASR::Variable_t>(*arg_sym_deref)) return;
        ASR::Variable_t* arg_var = ASR::down_cast<ASR::Variable_t>(arg_sym_deref);

        // Check if intent(out) and (allocatable or struct with allocatable components)
        if (arg_var->m_intent != ASR::intentType::Out) return;
        bool is_array_of_struct =
            !ASRUtils::is_allocatable(arg_var->m_type) &&
            ASRUtils::is_array(arg_var->m_type) &&
            ASR::is_a<ASR::StructType_t>(
                *ASRUtils::type_get_past_array(arg_var->m_type));
        if (!ASRUtils::is_allocatable(arg_var->m_type) &&
            !ASR::is_a<ASR::StructType_t>(*arg_var->m_type) &&
            !is_array_of_struct) return;

        // Skip if this is the function's return variable (used in intrinsic implementations)
        if (xx.m_return_var && ASR::is_a<ASR::Var_t>(*xx.m_return_var)) {
            ASR::symbol_t* return_sym = ASR::down_cast<ASR::Var_t>(xx.m_return_var)->m_v;
            if (arg_sym == return_sym) return;
        }

        Location loc = arg_var->base.base.loc;
        ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));  // 4 = default logical kind

        // Handle allocatable arguments (scalars, arrays, or structs)
        // CRITICAL: If the struct itself is allocatable, deallocate it as a whole.
        // Deep deallocation of nested components is handled by runtime/codegen.
        // DO NOT manually deallocate components here - that would be use-after-free!
        if (ASRUtils::is_allocatable(arg_var->m_type)) {
            // Create: if (allocated(arg)) deallocate(arg)
            ASR::expr_t* var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, arg_sym));

            // Create Allocated check
            Vec<ASR::expr_t*> allocated_args;
            allocated_args.reserve(al, 1);
            allocated_args.push_back(al, var_expr);

            ASR::expr_t* is_allocated = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
                al, loc,
                static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                allocated_args.p, allocated_args.n, 0, logical_type, nullptr));

            // Create Deallocate statement
            Vec<ASR::expr_t*> dealloc_args;
            dealloc_args.reserve(al, 1);
            dealloc_args.push_back(al, var_expr);
            ASR::stmt_t* dealloc_stmt = ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, dealloc_args.p, dealloc_args.n, nullptr, nullptr));

            // Create If statement: if (allocated(arg)) deallocate(arg)
            Vec<ASR::stmt_t*> if_body;
            if_body.reserve(al, 1);
            if_body.push_back(al, dealloc_stmt);
            ASR::stmt_t* if_stmt = ASRUtils::STMT(ASR::make_If_t(
                al, loc, nullptr, is_allocated, if_body.p, if_body.n, nullptr, 0));

            // Wrap in optional presence check if needed
            ASR::stmt_t* wrapped_stmt = wrap_optional_check(loc, var_expr, arg_var->m_presence, if_stmt);
            dealloc_stmts.push_back(al, wrapped_stmt);
        } else if (ASR::is_a<ASR::StructType_t>(*arg_var->m_type)) {
            // Handle non-allocatable StructType arguments with allocatable components
            // (If the struct itself is allocatable, we already handled it above)
            ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(arg_var->m_type_declaration));

            // Fortran 2018 7.5.6.3 p7: an actual argument corresponding
            // to a nonpointer, nonallocatable `intent(out)` dummy is
            // finalized when the procedure is invoked.  7.5.6.2 defines
            // that as calling the type's own final subroutines and then
            // finalizing its finalizable components, so a type without a
            // final subroutine of its own still has work to do here.
            bool is_polymorphic = ASRUtils::is_class_type(
                arg_var->m_type);
            ASR::expr_t* var_expr = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, arg_sym));
            // For a polymorphic dummy whose declared type has a reset binding,
            // dispatching through that binding finalizes, cleans up and
            // default-initializes the object by its dynamic type.
            auto reset_binding = is_polymorphic
                ? reset_bindings.find(struct_type) : reset_bindings.end();
            Vec<ASR::stmt_t*> entry_stmts;
            entry_stmts.reserve(al, 1);
            Vec<ASR::stmt_t*> cleanup;
            cleanup.reserve(al, 1);
            if (reset_binding != reset_bindings.end()) {
                cleanup.push_back(al, make_reset_call(reset_binding->second,
                    var_expr, false, xx.m_symtab, loc, logical_type));
            } else {
                bool has_finalizer =
                    struct_hierarchy_has_finalizer(struct_type);
                if (has_finalizer) {
                    emit_final_calls(var_expr, struct_type, xx.m_symtab, loc,
                        entry_stmts);
                }
                if (!is_polymorphic) {
                    emit_struct_component_finalize_stmts(var_expr,
                        struct_type, xx.m_symtab, loc, entry_stmts, true);
                }
                bool default_init = has_finalizer || entry_stmts.size() > 0;
                if (default_init) {
                    // Finalization leaves the dummy with whatever its final
                    // subroutines left behind, so its default initialization
                    // is applied afterwards (F2018 8.5.10).  A component that
                    // was finalized needs this as much as a dummy that was.
                    emit_struct_default_init_stmts(var_expr, struct_type,
                        xx.m_symtab, loc, entry_stmts);
                }
                emit_struct_cleanup_stmts(var_expr, struct_type, xx.m_symtab,
                    loc, logical_type, cleanup);
                if (!default_init) {
                    emit_array_element_default_init_stmts(var_expr,
                        struct_type, xx.m_symtab, loc, cleanup);
                }
            }
            for (size_t k = 0; k < entry_stmts.size(); k++) {
                ASR::stmt_t* wrapped_stmt = wrap_optional_check(loc,
                    var_expr, arg_var->m_presence, entry_stmts[k]);
                dealloc_stmts.push_back(al, wrapped_stmt);
            }
            for (size_t k = 0; k < cleanup.size(); k++) {
                ASR::stmt_t* wrapped_stmt = wrap_optional_check(loc,
                    var_expr, arg_var->m_presence, cleanup[k]);
                dealloc_stmts.push_back(al, wrapped_stmt);
            }
        } else if (is_array_of_struct) {
            // An unlimited polymorphic dummy has no declared derived
            // type, so it has neither components to clean up nor
            // defaults to apply.
            ASR::symbol_t* decl_sym = ASRUtils::symbol_get_past_external(
                arg_var->m_type_declaration);
            if (decl_sym == nullptr ||
                    !ASR::is_a<ASR::Struct_t>(*decl_sym)) return;
            ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(
                decl_sym);

            int n_dims = ASRUtils::extract_n_dims_from_ttype(arg_var->m_type);

            ASR::expr_t* var_expr_full = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, arg_sym));

            // Fortran 2018 8.5.10: an `intent(out)` dummy of a type with
            // default initialization is default-initialized on entry,
            // element by element for an array dummy.  7.5.6.3 requires it
            // to be finalized before that.
            //
            // For a polymorphic dummy, both are decided by the dynamic
            // type, so its reset binding does them.  The binding does
            // nothing if the type has a final subroutine for arrays
            // (see add_reset_bindings), so the components of the declared
            // type are reset here in any case, which has no further effect
            // on an element that the binding has reset.
            bool is_polymorphic = ASRUtils::is_class_type(
                ASRUtils::type_get_past_array(arg_var->m_type));

            Vec<ASR::stmt_t*> cleanup;
            cleanup.reserve(al, 1);
            auto reset_binding = is_polymorphic
                ? reset_bindings.find(struct_type) : reset_bindings.end();
            // An assumed-size dummy cannot be polymorphic (C839), and an
            // assumed-rank one cannot be indexed.
            ASR::array_physical_typeType phys =
                ASRUtils::extract_physical_type(arg_var->m_type);
            if (reset_binding != reset_bindings.end() &&
                    !struct_hierarchy_has_array_finalizer(struct_type) &&
                    phys != ASR::array_physical_typeType::
                        UnboundedPointerArray &&
                    phys != ASR::array_physical_typeType::AssumedRankArray) {
                emit_per_element_stmts(var_expr_full, "_intent_out_reset_idx_",
                    xx.m_symtab, loc, cleanup,
                    [&](ASR::expr_t* elem_ref, Vec<ASR::stmt_t*>& body) {
                        body.push_back(al, make_reset_call(
                            reset_binding->second, elem_ref, true,
                            xx.m_symtab, loc, logical_type));
                    });
            }
            emit_array_of_struct_entry_stmts(var_expr_full, struct_type,
                n_dims, xx.m_symtab, loc, logical_type, is_polymorphic,
                cleanup);

            if (cleanup.size() > 0) {
                ASR::stmt_t* wrapper_block = nullptr;
                if (cleanup.size() == 1) {
                    wrapper_block = cleanup[0];
                } else {
                    ASR::expr_t* true_cond = ASRUtils::EXPR(
                        ASR::make_LogicalConstant_t(al, loc, true,
                            logical_type));
                    wrapper_block = ASRUtils::STMT(ASR::make_If_t(al, loc,
                        nullptr, true_cond, cleanup.p, cleanup.size(),
                        nullptr, 0));
                }

                ASR::stmt_t* wrapped_stmt = wrap_optional_check(
                    loc, var_expr_full, arg_var->m_presence, wrapper_block);
                dealloc_stmts.push_back(al, wrapped_stmt);
            }
        }
    }

    // Put `stmts` at the start of the body of `xx`.
    void prepend_stmts(ASR::Function_t &xx, const Vec<ASR::stmt_t*> &stmts) {
        if (stmts.size() == 0) {
            return;
        }
        Vec<ASR::stmt_t*> new_body;
        new_body.reserve(al, stmts.size() + xx.n_body);
        for (size_t i = 0; i < stmts.size(); i++) {
            new_body.push_back(al, stmts[i]);
        }
        for (size_t i = 0; i < xx.n_body; i++) {
            new_body.push_back(al, xx.m_body[i]);
        }
        xx.m_body = new_body.p;
        xx.n_body = new_body.size();
    }

    void visit_Function(const ASR::Function_t &x) {
        ASR::FunctionType_t* func_type = ASRUtils::get_FunctionType(&x);
        if (func_type->m_abi == ASR::abiType::ExternalUndefined ||
                func_type->m_deftype == ASR::deftypeType::Interface) {
            return;
        }
        if (is_compiler_generated(x)) {
            for (auto &a : x.m_symtab->get_scope()) {
                visit_symbol(*a.second);
            }
            return;
        }
        ASR::Function_t &xx = const_cast<ASR::Function_t&>(x);

        // Collect intent(out) allocatable arguments
        Vec<ASR::stmt_t*> dealloc_stmts;
        dealloc_stmts.reserve(al, 1);

        for (size_t i = 0; i < xx.n_args; i++) {
            emit_intent_out_arg_entry_stmts(xx, i, dealloc_stmts);
        }

        prepend_stmts(xx, dealloc_stmts);

        // Continue visiting nested functions
        for (auto &a : x.m_symtab->get_scope()) {
            visit_symbol(*a.second);
        }
    }
};


void pass_intent_out_deallocate(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options) {
    // Deallocate intent(out) allocatable arguments at function entry
    IntentOutDeallocateVisitor iod(al);
    iod.add_reset_bindings(unit, pass_options.separate_compilation,
        pass_options.export_public_symbols);
    iod.visit_TranslationUnit(unit);

    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

void finalize_entity(Allocator &al, ASR::expr_t *entity, SymbolTable *scope,
                     Vec<ASR::stmt_t*> &out) {
    IntentOutDeallocateVisitor iod(al);
    iod.emit_entity_finalization(entity, scope, out);
}

void default_initialize_entity(Allocator &al, ASR::expr_t *entity,
                               SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
    IntentOutDeallocateVisitor iod(al);
    iod.emit_entity_default_init(entity, scope, out);
}

void apply_intent_out_on_entry(Allocator &al, ASR::Function_t &fn,
                               size_t i) {
    IntentOutDeallocateVisitor iod(al);
    iod.emit_intent_out_dummy_entry(fn, i);
}

void initialize_function_result_on_entry(Allocator &al, ASR::Function_t &fn,
                                         ASR::expr_t *result) {
    IntentOutDeallocateVisitor iod(al);
    Vec<ASR::stmt_t*> body;
    body.reserve(al, fn.n_body + 1);
    iod.emit_function_result_entry_stmts(fn, result, body);
    if (body.size() == 0) {
        return;
    }
    for (size_t i = 0; i < fn.n_body; i++) {
        body.push_back(al, fn.m_body[i]);
    }
    fn.m_body = body.p;
    fn.n_body = body.size();
}


} // namespace LCompilers
