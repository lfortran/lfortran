#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_builder.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/pdt_len_checks.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>

namespace LCompilers {

/*
The run-time requirements on the length type parameters of derived types
(F2023 7.5.3): an object has the values of its length type parameters in its
own storage, so where the standard requires two of them to agree, a
RuntimeCheck compares them before the statement:

* an actual argument and a dummy argument whose length is neither assumed nor
  deferred (15.5.2.5);
* the variable and the expression of an intrinsic assignment, unless the
  variable is allocatable with a deferred length (10.2.1.2 (10), 10.2.1.3);
* a pointer and its target, unless the length of the pointer is deferred
  (10.2.2.3);
* the ac-values of an array constructor (7.8), TSOURCE and FSOURCE of MERGE
  (16.9.139), and ARRAY and BOUNDARY of EOSHIFT (16.9.77).

These checks are omitted without bounds checking (--fast). A type-spec or a
SOURCE= of ALLOCATE whose length differs from a length the allocate-object
declares is an error condition instead (9.7.1.2): it is always detected, and
with STAT= the statement sets STAT= (and ERRMSG=) and allocates nothing.

Only values that can be read without side effects and without referencing an
unallocated or disassociated object are compared: designators, whose
subscripts are variables or constants, of objects that are neither optional
nor (except where the statement requires them to be allocated) allocatable or
pointers. A check never makes a program fail that would otherwise run.
*/

namespace {

using ASRUtils::EXPR;
using ASRUtils::STMT;

// Whether every symbol `e` references is visible as itself in `scope`, so
// that `e` can be evaluated there.
class ScopeChecker : public ASR::BaseWalkVisitor<ScopeChecker> {
public:
    SymbolTable* scope;
    bool ok = true;
    explicit ScopeChecker(SymbolTable* scope) : scope(scope) {}
    void check_symbol(ASR::symbol_t* s) {
        ASR::symbol_t* found = scope->resolve_symbol(ASRUtils::symbol_name(s));
        if (!found || ASRUtils::symbol_get_past_external(found)
                != ASRUtils::symbol_get_past_external(s)) {
            ok = false;
        }
    }
    void visit_Var(const ASR::Var_t &x) { check_symbol(x.m_v); }
    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        check_symbol(x.m_name);
        ASR::BaseWalkVisitor<ScopeChecker>::visit_FunctionCall(x);
    }
    void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
        visit_expr(*x.m_v);
    }
    void visit_ttype(const ASR::ttype_t &) {}
};

bool usable_in_scope(ASR::expr_t* e, SymbolTable* scope) {
    ScopeChecker c(scope);
    c.visit_expr(*e);
    return c.ok;
}

// `e`, which `usable_in_scope` accepts, with each variable named by the
// symbol that `scope` sees it as (an expression of a callee's declaration
// can name a module variable by the callee's own external symbol).
ASR::expr_t* rebind_in_scope(Allocator &al, ASR::expr_t* e, SymbolTable* scope) {
    class Collector : public ASR::BaseWalkVisitor<Collector> {
    public:
        std::vector<ASR::symbol_t*> syms;
        void visit_Var(const ASR::Var_t &x) { syms.push_back(x.m_v); }
        void visit_ttype(const ASR::ttype_t &) {}
    } c;
    c.visit_expr(*e);
    std::map<ASR::symbol_t*, ASR::expr_t*> subs;
    for (ASR::symbol_t* s : c.syms) {
        ASR::symbol_t* found = scope->resolve_symbol(ASRUtils::symbol_name(s));
        if (found && found != s) {
            subs[ASRUtils::symbol_get_past_external(s)] =
                EXPR(ASR::make_Var_t(al, e->base.loc, found));
        }
    }
    return subs.empty() ? e : ASRUtils::substitute_vars(al, e, subs);
}

bool is_simple_value(ASR::expr_t* e) {
    if (ASRUtils::expr_value(e)) return true;
    if (ASR::is_a<ASR::Var_t>(*e)) {
        ASR::symbol_t* s = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(e)->m_v);
        if (!ASR::is_a<ASR::Variable_t>(*s)) return false;
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(s);
        return v->m_presence != ASR::presenceType::Optional
            && !ASRUtils::is_allocatable_or_pointer(v->m_type)
            && !ASRUtils::is_array(v->m_type);
    }
    return false;
}

// Whether `e` is a designator that can be read without side effects. With
// `allow_alloc`, its parts may be allocatable or pointers (which the
// statement requires to be allocated or associated).
bool is_safe_designator(ASR::expr_t* e, bool allow_alloc) {
    switch (e->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*s)) return false;
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(s);
            if (v->m_presence == ASR::presenceType::Optional) return false;
            if (ASRUtils::is_pointer(v->m_type)) return false;
            if (!allow_alloc && ASRUtils::is_allocatable(v->m_type)) return false;
            return true;
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* m = ASR::down_cast<ASR::StructInstanceMember_t>(e);
            ASR::symbol_t* ms = ASRUtils::symbol_get_past_external(m->m_m);
            if (!ASR::is_a<ASR::Variable_t>(*ms)) return false;
            ASR::ttype_t* mt = ASR::down_cast<ASR::Variable_t>(ms)->m_type;
            if (ASRUtils::is_pointer(mt)) return false;
            if (!allow_alloc && ASRUtils::is_allocatable(mt)
                    && !ASRUtils::is_struct(*ASRUtils::type_get_past_allocatable(mt))) {
                return false;
            }
            return is_safe_designator(m->m_v, allow_alloc);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* a = ASR::down_cast<ASR::ArrayItem_t>(e);
            for (size_t i = 0; i < a->n_args; i++) {
                if (a->m_args[i].m_left || a->m_args[i].m_step) return false;
                ASR::expr_t* idx = a->m_args[i].m_right;
                if (!idx || !is_simple_value(idx)) return false;
            }
            return is_safe_designator(a->m_v, allow_alloc);
        }
        default:
            return false;
    }
}

std::string designator_name(ASR::expr_t* e) {
    switch (e->type) {
        case ASR::exprType::Var:
            return ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(e)->m_v);
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* m = ASR::down_cast<ASR::StructInstanceMember_t>(e);
            return designator_name(m->m_v) + "%"
                + ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(m->m_m));
        }
        case ASR::exprType::ArrayItem:
            return designator_name(ASR::down_cast<ASR::ArrayItem_t>(e)->m_v) + "(...)";
        default:
            return "";
    }
}

// `s` as text of a printf-style format.
std::string format_text(const std::string &s) {
    std::string result;
    for (char c : s) {
        if (c == '%') result += '%';
        result += c;
    }
    return result;
}

// The derived type with length type parameters of the nonpolymorphic
// object `e`, or nullptr.
ASR::Struct_t* len_pdt_of(ASR::expr_t* e) {
    ASR::ttype_t* t = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(e)));
    if (!ASR::is_a<ASR::StructType_t>(*t) || ASRUtils::is_class_type(t)) return nullptr;
    ASR::symbol_t* s = ASRUtils::get_struct_sym_from_struct_expr(e);
    if (!s) return nullptr;
    s = ASRUtils::symbol_get_past_external(s);
    if (!ASR::is_a<ASR::Struct_t>(*s)) return nullptr;
    ASR::Struct_t* st = ASR::down_cast<ASR::Struct_t>(s);
    return ASRUtils::has_len_type_params(st) ? st : nullptr;
}

// The values of the length type parameters that the type `t` gives
// explicitly (nullptr for an assumed or deferred one), or an empty vector.
std::vector<ASR::expr_t*> declared_len_values(ASR::ttype_t* t, size_t n_params) {
    std::vector<ASR::expr_t*> result;
    t = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable_pointer(t));
    if (!ASR::is_a<ASR::StructType_t>(*t)) return result;
    ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(t);
    if (st->n_len_values != n_params) return result;
    for (size_t i = 0; i < n_params; i++) {
        if (st->m_len_values[i].m_kind == ASR::string_length_kindType::ExpressionLength) {
            result.push_back(st->m_len_values[i].m_value);
        } else {
            result.push_back(nullptr);
        }
    }
    return result;
}

class PdtLenChecksVisitor : public PassUtils::PassVisitor<PdtLenChecksVisitor> {
public:
    const PassOptions &po;

    PdtLenChecksVisitor(Allocator &al, const PassOptions &po)
        : PassVisitor(al, nullptr), po(po) {}

    // Only statements are transformed; their expressions are inspected
    // by `ExprChecks`.
    void visit_expr(const ASR::expr_t &) {}
    void visit_ttype(const ASR::ttype_t &) {}

    ASR::expr_t* to_i64(ASR::expr_t* e) {
        ASR::ttype_t* t = ASRUtils::expr_type(e);
        if (ASRUtils::extract_kind_from_ttype_t(t) == 8) return e;
        ASR::ttype_t* i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, e->base.loc, 8));
        ASR::expr_t* value = nullptr;
        int64_t c = 0;
        if (ASRUtils::extract_value(ASRUtils::expr_value(e), c)) {
            value = EXPR(ASR::make_IntegerConstant_t(al, e->base.loc, c, i64));
        }
        return EXPR(ASR::make_Cast_t(al, e->base.loc, e,
            ASR::cast_kindType::IntegerToInteger, i64, value, nullptr));
    }

    ASR::expr_t* member(ASR::expr_t* obj, ASR::Variable_t* param) {
        return EXPR(ASR::make_StructInstanceMember_t(al, obj->base.loc, obj,
            (ASR::symbol_t*) param, param->m_type, nullptr));
    }

    // A scalar of the object `e`: `e` itself, or the first element of the
    // array `e`, which exists when `guard` (set then) is true.
    ASR::expr_t* scalar_of(ASR::expr_t* e, ASR::expr_t*& guard) {
        guard = nullptr;
        ASR::ttype_t* t = ASRUtils::expr_type(e);
        if (!ASRUtils::is_array(t)) return e;
        if (ASRUtils::is_assumed_rank_array(t)) return nullptr;
        const Location &loc = e->base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        size_t rank = ASRUtils::extract_n_dims_from_ttype(t);
        Vec<ASR::expr_t*> idx;
        idx.reserve(al, rank);
        for (size_t i = 0; i < rank; i++) {
            idx.push_back(al, b.ArrayLBound(e, i + 1));
        }
        ASR::ttype_t* i32 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        guard = b.Gt(b.ArraySize(e, nullptr, i32), b.i32(0));
        return PassUtils::create_array_ref(e, idx, al, current_scope);
    }

    ASR::stmt_t* make_check(const Location &loc, ASR::expr_t* a, ASR::expr_t* b,
            const std::string &message, const std::string &label, ASR::expr_t* guard) {
        a = to_i64(a);
        b = to_i64(b);
        ASRUtils::ASRBuilder builder(al, loc);
        Vec<ASR::expr_t*> args;
        args.reserve(al, 2);
        args.push_back(al, a);
        args.push_back(al, b);
        ASR::stmt_t* check = STMT(ASR::make_RuntimeCheck_t(al, loc, builder.NotEq(a, b),
            s2c(al, message), s2c(al, label), args.p, args.size()));
        if (guard) {
            check = builder.If(guard, {check}, {});
        }
        return check;
    }

    // Checks that the scalars `x` and `y` (with guards) of the type `s` have
    // equal length type parameters.
    void check_objects(const Location &loc, ASR::Struct_t* s,
            ASR::expr_t* x, ASR::expr_t* x_guard, ASR::expr_t* y, ASR::expr_t* y_guard,
            const std::string &prefix, const std::string &x_what, const std::string &y_what,
            const std::string &label, Vec<ASR::stmt_t*> &out) {
        ASR::expr_t* guard = x_guard;
        if (y_guard) {
            guard = guard ? ASRUtils::ASRBuilder(al, loc).And(guard, y_guard) : y_guard;
        }
        for (auto &p : ASRUtils::get_len_type_params(s)) {
            std::string n = p.second->m_name;
            out.push_back(al, make_check(loc, member(x, p.second), member(y, p.second),
                prefix + x_what + " has " + n + " = %lld, but " + y_what + " has "
                + n + " = %lld", label, guard));
        }
    }

    // Checks that the scalar `x` of the type `s` has the length type
    // parameter values `values` (nullptr: not checked).
    void check_values(const Location &loc, ASR::Struct_t* s, ASR::expr_t* x,
            ASR::expr_t* guard, const std::vector<ASR::expr_t*> &values,
            const std::string &prefix, const std::string &x_what,
            const std::string &v_what, const std::string &label, Vec<ASR::stmt_t*> &out) {
        auto params = ASRUtils::get_len_type_params(s);
        for (size_t i = 0; i < params.size() && i < values.size(); i++) {
            if (!values[i] || !usable_in_scope(values[i], current_scope)) continue;
            std::string n = params[i].second->m_name;
            out.push_back(al, make_check(loc, member(x, params[i].second),
                rebind_in_scope(al, values[i], current_scope),
                prefix + x_what + " has " + n + " = %lld, but " + v_what + " "
                + n + " = %lld", label, guard));
        }
    }

    void check_call(ASR::symbol_t* name, ASR::call_arg_t* args, size_t n_args,
            ASR::expr_t* dt, Vec<ASR::stmt_t*> &out) {
        if (dt) return;
        ASR::symbol_t* fs = ASRUtils::symbol_get_past_external(name);
        if (!ASR::is_a<ASR::Function_t>(*fs)) return;
        ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(fs);
        if (f->n_args != n_args) return;
        std::map<ASR::symbol_t*, ASR::expr_t*> subs;
        for (size_t i = 0; i < n_args; i++) {
            if (!ASR::is_a<ASR::Var_t>(*f->m_args[i]) || !args[i].m_value) continue;
            ASR::symbol_t* d = ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v;
            if (is_simple_value(args[i].m_value)) {
                subs[ASRUtils::symbol_get_past_external(d)] = args[i].m_value;
            }
        }
        for (size_t i = 0; i < n_args; i++) {
            ASR::expr_t* actual = args[i].m_value;
            if (!actual || !ASR::is_a<ASR::Var_t>(*f->m_args[i])) continue;
            actual = ASRUtils::get_past_array_physical_cast(actual);
            ASR::symbol_t* ds = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*ds)) continue;
            ASR::Variable_t* dummy = ASR::down_cast<ASR::Variable_t>(ds);
            if (ASRUtils::is_allocatable_or_pointer(dummy->m_type)
                    || ASRUtils::is_class_type(ASRUtils::extract_type(dummy->m_type))) {
                continue;
            }
            ASR::Struct_t* s = len_pdt_of(actual);
            if (!s || !dummy->m_type_declaration || !is_safe_designator(actual, true)) continue;
            auto params = ASRUtils::get_len_type_params(s);
            std::vector<ASR::expr_t*> values = declared_len_values(dummy->m_type, params.size());
            if (values.empty()) continue;
            for (auto &v : values) {
                if (v) v = ASRUtils::substitute_vars(al, v, subs);
            }
            ASR::expr_t* guard;
            ASR::expr_t* x = scalar_of(actual, guard);
            if (!x) continue;
            check_values(actual->base.loc, s, x, guard, values,
                "length type parameter mismatch in a call to '"
                + std::string(ASRUtils::symbol_name(fs)) + "': ",
                "the actual argument", "dummy argument '" + std::string(dummy->m_name)
                + "' requires", "actual argument for '" + std::string(dummy->m_name) + "'",
                out);
        }
    }

    void check_assignment(const ASR::Assignment_t &x, Vec<ASR::stmt_t*> &out) {
        if (x.m_overloaded || x.m_new_target || x.m_move_allocation) return;
        ASR::Struct_t* s = len_pdt_of(x.m_target);
        if (!s || !is_safe_designator(x.m_value, true)
                || !is_safe_designator(x.m_target, true)) {
            return;
        }
        ASR::expr_t* v_guard;
        ASR::expr_t* v = scalar_of(x.m_value, v_guard);
        if (!v) return;
        const std::string prefix = "length type parameter mismatch in intrinsic assignment: ";
        const std::string label = "the variable and the expression must have equal length type parameters";
        ASR::ttype_t* tt = ASRUtils::expr_type(x.m_target);
        if (ASRUtils::is_allocatable(tt)) {
            // A deferred length is reallocated to the expression's; a length
            // that is not deferred is the declared one (10.2.1.3)
            auto params = ASRUtils::get_len_type_params(s);
            std::vector<ASR::expr_t*> values = declared_len_values(tt, params.size());
            if (values.empty() || !ASR::is_a<ASR::Var_t>(*x.m_target)) return;
            check_values(x.base.base.loc, s, v, v_guard, values, prefix,
                "the expression", "variable '" + format_text(designator_name(x.m_target))
                + "' is declared with", label, out);
            return;
        }
        ASR::expr_t* t_guard;
        ASR::expr_t* t = scalar_of(x.m_target, t_guard);
        if (!t) return;
        check_objects(x.base.base.loc, s, t, t_guard, v, v_guard, prefix,
            "the variable", "the expression", label, out);
    }

    void check_associate(const ASR::Associate_t &x, Vec<ASR::stmt_t*> &out) {
        ASR::Struct_t* s = len_pdt_of(x.m_target);
        if (!s || !ASR::is_a<ASR::Var_t>(*x.m_target)
                || !is_safe_designator(x.m_value, true)) {
            return;
        }
        auto params = ASRUtils::get_len_type_params(s);
        std::vector<ASR::expr_t*> values = declared_len_values(
            ASRUtils::expr_type(x.m_target), params.size());
        if (values.empty()) return;
        ASR::expr_t* guard;
        ASR::expr_t* v = scalar_of(x.m_value, guard);
        if (!v) return;
        check_values(x.base.base.loc, s, v, guard, values,
            "length type parameter mismatch in pointer assignment: ", "the target",
            "pointer '" + format_text(designator_name(x.m_target)) + "' is declared with",
            "pointer assignment to '" + format_text(designator_name(x.m_target)) + "'", out);
    }

    // The ALLOCATE error condition of 9.7.1.2: the conditions under which a
    // length of `x` differs from the declared length of its allocate-object.
    // The checks go to `out` and the conditions (with their messages) to
    // `conds`.
    void check_allocate(const ASR::Allocate_t &x, Vec<ASR::stmt_t*> &pre,
            Vec<ASR::stmt_t*> &out, std::vector<std::pair<ASR::expr_t*, std::string>> &conds) {
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::alloc_arg_t &arg = x.m_args[i];
            ASR::Struct_t* s = len_pdt_of(arg.m_a);
            if (!s) continue;
            check_not_allocated(x, arg, out, conds);
            auto params = ASRUtils::get_len_type_params(s);
            std::vector<ASR::expr_t*> declared = declared_len_values(
                ASRUtils::expr_type(arg.m_a), params.size());
            if (declared.empty()) continue;
            std::string obj = designator_name(arg.m_a);
            std::string fobj = format_text(obj);
            std::vector<ASR::expr_t*> given;
            ASR::expr_t* guard = nullptr;
            std::string what;
            if (arg.m_type) {
                given = declared_len_values(arg.m_type, params.size());
                what = "the type-spec";
                hoist_type_spec_values(arg, given, pre);
            } else if (x.m_source && len_pdt_of(x.m_source) == s
                    && is_safe_designator(x.m_source, true)) {
                ASR::expr_t* src = scalar_of(x.m_source, guard);
                if (!src) continue;
                for (auto &p : params) given.push_back(member(src, p.second));
                what = "the source";
            }
            for (size_t j = 0; j < params.size() && j < given.size(); j++) {
                if (!given[j] || !declared[j]
                        || !usable_in_scope(declared[j], current_scope)) {
                    continue;
                }
                std::string n = params[j].second->m_name;
                std::string message = "length type parameter mismatch in allocate: "
                    + what + " has " + n + " = %lld, but '" + fobj
                    + "' is declared with " + n + " = %lld";
                ASR::stmt_t* check = make_check(arg.m_a->base.loc, given[j], declared[j],
                    message, "allocation of '" + fobj + "'", guard);
                out.push_back(al, check);
                ASRUtils::ASRBuilder b(al, x.base.base.loc);
                ASR::expr_t* cond = b.NotEq(to_i64(given[j]), to_i64(declared[j]));
                if (guard) cond = b.And(guard, cond);
                conds.push_back({cond, "the length type parameter " + n + " of " + what
                    + " differs from the declared length type parameter of '" + obj + "'"});
            }
        }
    }

    // Allocating an allocated scalar is an error condition (9.7.1.3). The
    // allocation of the other objects checks it.
    void check_not_allocated(const ASR::Allocate_t &x, ASR::alloc_arg_t &arg,
            Vec<ASR::stmt_t*> &out, std::vector<std::pair<ASR::expr_t*, std::string>> &conds) {
        ASR::ttype_t* t = ASRUtils::expr_type(arg.m_a);
        if (!ASRUtils::is_allocatable(t) || ASRUtils::is_array(t)
                || !is_safe_designator(arg.m_a, true)) {
            return;
        }
        const Location &loc = arg.m_a->base.loc;
        std::string obj = designator_name(arg.m_a);
        std::string fobj = format_text(obj);
        Vec<ASR::expr_t*> allocated_args;
        allocated_args.reserve(al, 1);
        allocated_args.push_back(al, arg.m_a);
        ASR::expr_t* is_allocated = EXPR(ASR::make_IntrinsicImpureFunction_t(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
            allocated_args.p, allocated_args.n, 0,
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
        if (x.m_stat || po.bounds_checking) {
            out.push_back(al, STMT(ASR::make_RuntimeCheck_t(al, loc, is_allocated,
                s2c(al, "attempting to allocate already allocated variable '" + fobj + "'"),
                s2c(al, "cannot allocate '" + fobj + "' because it is already allocated"),
                nullptr, 0)));
            conds.push_back({is_allocated, "'" + obj + "' is already allocated"});
        }
    }

    // Evaluates the length values of a type-spec that are not constants or
    // variables once, into temporaries, which the check and the allocation
    // both use.
    void hoist_type_spec_values(ASR::alloc_arg_t &arg, std::vector<ASR::expr_t*> &given,
            Vec<ASR::stmt_t*> &pre) {
        ASR::ttype_t* t = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(arg.m_type));
        if (!ASR::is_a<ASR::StructType_t>(*t)) return;
        ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(t);
        for (size_t j = 0; j < given.size() && j < st->n_len_values; j++) {
            ASR::expr_t* v = given[j];
            if (!v || ASRUtils::expr_value(v) || ASR::is_a<ASR::Var_t>(*v)) continue;
            const Location &loc = v->base.loc;
            ASR::ttype_t* vt = ASRUtils::expr_type(v);
            std::string name = current_scope->get_unique_name("__libasr_pdt_len_value");
            ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                al, loc, current_scope, s2c(al, name), nullptr, 0, ASR::intentType::Local,
                nullptr, nullptr, ASR::storage_typeType::Default, ASRUtils::duplicate_type(al, vt),
                nullptr, ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false));
            current_scope->add_symbol(name, sym);
            ASR::expr_t* var = EXPR(ASR::make_Var_t(al, loc, sym));
            pre.push_back(al, STMT(ASRUtils::make_Assignment_t_util(al, loc, var, v,
                nullptr, false, false)));
            st->m_len_values[j].m_value = var;
            given[j] = var;
        }
    }

    // Replaces the ALLOCATE `x`, which has STAT=, by an IF that sets STAT=
    // and ERRMSG= when one of `conds` holds and allocates otherwise.
    ASR::stmt_t* allocate_with_stat(const ASR::Allocate_t &x,
            const std::vector<std::pair<ASR::expr_t*, std::string>> &conds) {
        const Location &loc = x.base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::expr_t* cond = conds[0].first;
        for (size_t i = 1; i < conds.size(); i++) cond = b.Or(cond, conds[i].first);
        std::vector<ASR::stmt_t*> error;
        ASR::ttype_t* stat_type = ASRUtils::expr_type(x.m_stat);
        error.push_back(STMT(ASRUtils::make_Assignment_t_util(al, loc, x.m_stat,
            EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
                ASRUtils::type_get_past_allocatable_pointer(stat_type))),
            nullptr, false, false)));
        if (x.m_errmsg) {
            std::string msg = conds[0].second;
            ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 1,
                EXPR(ASR::make_IntegerConstant_t(al, loc, msg.size(),
                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
            error.push_back(STMT(ASRUtils::make_Assignment_t_util(al, loc, x.m_errmsg,
                EXPR(ASR::make_StringConstant_t(al, loc, s2c(al, msg), str_type)),
                nullptr, ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_errmsg)), false)));
        }
        return b.If(cond, error, {(ASR::stmt_t*) &x});
    }

    void visit_stmt(const ASR::stmt_t &x);
};

// The checks of the expressions of one statement (not of the statements it
// contains). Checks of an expression that is evaluated only under a
// condition (the right operand of a logical operator, an arm of a
// conditional expression, the test of a DO WHILE) are omitted.
class ExprChecks : public ASR::BaseWalkVisitor<ExprChecks> {
public:
    PdtLenChecksVisitor &v;
    Vec<ASR::stmt_t*> &out;
    bool top = true;
    int conditional = 0;

    ExprChecks(PdtLenChecksVisitor &v, Vec<ASR::stmt_t*> &out) : v(v), out(out) {}

    void visit_stmt(const ASR::stmt_t &x) {
        if (!top) return;
        top = false;
        ASR::BaseWalkVisitor<ExprChecks>::visit_stmt(x);
    }
    void visit_ttype(const ASR::ttype_t &) {}
    void visit_WhileLoop(const ASR::WhileLoop_t &) {}
    void visit_LogicalBinOp(const ASR::LogicalBinOp_t &x) {
        visit_expr(*x.m_left);
        conditional++;
        visit_expr(*x.m_right);
        conditional--;
    }
    void visit_IfExp(const ASR::IfExp_t &x) {
        visit_expr(*x.m_test);
        conditional++;
        visit_expr(*x.m_body);
        visit_expr(*x.m_orelse);
        conditional--;
    }
    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        if (!conditional) {
            v.check_call(x.m_name, x.m_args, x.n_args, x.m_dt, out);
        }
        ASR::BaseWalkVisitor<ExprChecks>::visit_FunctionCall(x);
    }
    void visit_ArrayConstructor(const ASR::ArrayConstructor_t &x) {
        if (!conditional && x.n_args > 1) {
            ASR::Struct_t* s = nullptr;
            ASR::expr_t* first = x.m_args[0];
            if (is_safe_designator(first, false)) s = len_pdt_of(first);
            ASR::expr_t* f_guard = nullptr;
            ASR::expr_t* f = s ? v.scalar_of(first, f_guard) : nullptr;
            for (size_t i = 1; f && i < x.n_args; i++) {
                ASR::expr_t* e = x.m_args[i];
                if (!is_safe_designator(e, false) || len_pdt_of(e) != s) continue;
                ASR::expr_t* e_guard;
                ASR::expr_t* es = v.scalar_of(e, e_guard);
                if (!es) continue;
                v.check_objects(e->base.loc, s, es, e_guard, f, f_guard,
                    "length type parameter mismatch in an array constructor: ",
                    "ac-value " + std::to_string(i + 1), "ac-value 1",
                    "ac-values must have equal length type parameters", out);
            }
        }
        ASR::BaseWalkVisitor<ExprChecks>::visit_ArrayConstructor(x);
    }
    void check_pair(const Location &loc, ASR::expr_t* a, ASR::expr_t* b,
            const std::string &intrinsic, const std::string &a_name,
            const std::string &b_name) {
        if (!a || !b) return;
        a = ASRUtils::get_past_array_physical_cast(a);
        b = ASRUtils::get_past_array_physical_cast(b);
        if (!is_safe_designator(a, false) || !is_safe_designator(b, false)) return;
        ASR::Struct_t* s = len_pdt_of(a);
        if (!s || len_pdt_of(b) != s) return;
        ASR::expr_t *a_guard, *b_guard;
        ASR::expr_t* as = v.scalar_of(a, a_guard);
        ASR::expr_t* bs = v.scalar_of(b, b_guard);
        if (!as || !bs) return;
        v.check_objects(loc, s, bs, b_guard, as, a_guard,
            "length type parameter mismatch in " + intrinsic + ": ", b_name, a_name,
            b_name + " must have the length type parameters of " + a_name, out);
    }
    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t &x) {
        if (!conditional && x.m_intrinsic_id == static_cast<int64_t>(
                ASRUtils::IntrinsicElementalFunctions::Merge) && x.n_args >= 2) {
            check_pair(x.base.base.loc, x.m_args[0], x.m_args[1], "merge", "tsource", "fsource");
        }
        ASR::BaseWalkVisitor<ExprChecks>::visit_IntrinsicElementalFunction(x);
    }
    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t &x) {
        if (!conditional && x.m_arr_intrinsic_id == static_cast<int64_t>(
                ASRUtils::IntrinsicArrayFunctions::Eoshift) && x.n_args >= 3) {
            check_pair(x.base.base.loc, x.m_args[0], x.m_args[2], "eoshift", "array", "boundary");
        }
        ASR::BaseWalkVisitor<ExprChecks>::visit_IntrinsicArrayFunction(x);
    }
};

void PdtLenChecksVisitor::visit_stmt(const ASR::stmt_t &x) {
    PassVisitor::visit_stmt(x);
    Vec<ASR::stmt_t*> pre;
    pre.reserve(al, 0);
    Vec<ASR::stmt_t*> checks;
    checks.reserve(al, 0);
    ASR::stmt_t* replacement = nullptr;
    if (po.bounds_checking) {
        ExprChecks e(*this, checks);
        e.visit_stmt(x);
        if (ASR::is_a<ASR::Assignment_t>(x)) {
            check_assignment(*ASR::down_cast<ASR::Assignment_t>(&x), checks);
        } else if (ASR::is_a<ASR::Associate_t>(x)) {
            check_associate(*ASR::down_cast<ASR::Associate_t>(&x), checks);
        } else if (ASR::is_a<ASR::SubroutineCall_t>(x)) {
            const ASR::SubroutineCall_t &c = *ASR::down_cast<ASR::SubroutineCall_t>(&x);
            check_call(c.m_name, c.m_args, c.n_args, c.m_dt, checks);
        }
    }
    if (ASR::is_a<ASR::Allocate_t>(x)) {
        const ASR::Allocate_t &a = *ASR::down_cast<ASR::Allocate_t>(&x);
        Vec<ASR::stmt_t*> alloc_checks;
        alloc_checks.reserve(al, 0);
        std::vector<std::pair<ASR::expr_t*, std::string>> conds;
        check_allocate(a, pre, alloc_checks, conds);
        if (!conds.empty()) {
            if (a.m_stat) {
                replacement = allocate_with_stat(a, conds);
            } else {
                for (auto &c : alloc_checks) checks.push_back(al, c);
            }
        }
    }
    if (pre.size() == 0 && checks.size() == 0 && !replacement) return;
    Vec<ASR::stmt_t*> result;
    result.reserve(al, pre.size() + checks.size() + 1);
    for (auto &s : pre) result.push_back(al, s);
    for (auto &s : checks) result.push_back(al, s);
    if (replacement) {
        result.push_back(al, replacement);
        retain_original_stmt = false;
    } else {
        retain_original_stmt = true;
    }
    pass_result = result;
}

} // namespace

void pass_pdt_len_checks(Allocator &al, ASR::TranslationUnit_t &unit,
                         const PassOptions &pass_options) {
    PdtLenChecksVisitor v(al, pass_options);
    v.visit_TranslationUnit(unit);
}

} // namespace LCompilers
