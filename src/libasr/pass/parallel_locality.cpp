#include <algorithm>
#include <functional>
#include <map>
#include <set>
#include <string>
#include <utility>
#include <vector>

#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_pass_walk_visitor.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/pass/access_paths.h>
#include <libasr/pass/gpu_offload_collect.h>
#include <libasr/pass/parallel_canonicalize.h>
#include <libasr/pass/parallel_locality.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/replace_openmp.h>
#include <libasr/pass/symbol_expr_substitution.h>

namespace LCompilers {

// --- what a statement defines ------------------------------------------

namespace {

// parallel_call_dummy for a call to `name` with `n_args` actual arguments and
// the object `dt` of a type-bound call.
ASR::Variable_t *parallel_call_dummy_of(ASR::symbol_t *name, size_t n_args,
        ASR::expr_t *dt, size_t i, bool *not_passed) {
    if (not_passed != nullptr) *not_passed = false;
    ASR::symbol_t *callee = ASRUtils::symbol_get_past_external(name);
    // A type-bound call passes its object as the dummy argument the
    // binding names, the first one unless PASS names another.
    bool passes = false, nopass = false;
    const char *self_name = nullptr;
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*callee)) {
        ASR::StructMethodDeclaration_t *m =
            ASR::down_cast<ASR::StructMethodDeclaration_t>(callee);
        passes = dt != nullptr && !m->m_is_nopass;
        nopass = m->m_is_nopass;
        self_name = m->m_self_argument;
        callee = ASRUtils::symbol_get_past_external(m->m_proc);
    }
    if (callee == nullptr || !ASR::is_a<ASR::Function_t>(*callee)) {
        return nullptr;
    }
    ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(callee);
    size_t self = 0;
    if (passes && self_name != nullptr) {
        for (size_t j = 0; j < f->n_args; j++) {
            if (ASR::is_a<ASR::Var_t>(*f->m_args[j]) && std::string(
                    ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(
                        f->m_args[j])->m_v)) == self_name) {
                self = j;
            }
        }
    }
    size_t k;
    if (i == n_args) {
        if (!passes) {
            // The object of a NOPASS binding is not an argument.
            if (not_passed != nullptr && nopass && dt != nullptr) {
                *not_passed = true;
            }
            return nullptr;
        }
        k = self;
    } else if (n_args == f->n_args) {
        // The actual arguments include the passed object.
        k = i;
    } else if (passes && n_args + 1 == f->n_args) {
        k = i < self ? i : i + 1;
    } else {
        return nullptr;
    }
    if (k >= f->n_args || !ASR::is_a<ASR::Var_t>(*f->m_args[k])) {
        return nullptr;
    }
    ASR::symbol_t *dummy = ASRUtils::symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(f->m_args[k])->m_v);
    return ASR::is_a<ASR::Variable_t>(*dummy)
        ? ASR::down_cast<ASR::Variable_t>(dummy) : nullptr;
}

} // namespace

ASR::Variable_t *parallel_call_dummy(const ASR::SubroutineCall_t &x, size_t i,
        bool *not_passed) {
    return parallel_call_dummy_of(x.m_name, x.n_args, x.m_dt, i, not_passed);
}

ASR::Variable_t *parallel_call_dummy(const ASR::FunctionCall_t &x, size_t i,
        bool *not_passed) {
    return parallel_call_dummy_of(x.m_name, x.n_args, x.m_dt, i, not_passed);
}

bool parallel_call_object_is_argument(const ASR::SubroutineCall_t &x) {
    if (x.m_dt == nullptr) return false;
    ASR::symbol_t *callee = ASRUtils::symbol_get_past_external(x.m_name);
    if (!ASR::is_a<ASR::StructMethodDeclaration_t>(*callee)) return false;
    ASR::StructMethodDeclaration_t *m =
        ASR::down_cast<ASR::StructMethodDeclaration_t>(callee);
    ASR::symbol_t *proc = ASRUtils::symbol_get_past_external(m->m_proc);
    return !m->m_is_nopass && proc != nullptr
        && ASR::is_a<ASR::Function_t>(*proc)
        && ASR::down_cast<ASR::Function_t>(proc)->n_args == x.n_args;
}

bool parallel_call_may_define(const ASR::SubroutineCall_t &x, size_t i) {
    bool not_passed;
    ASR::Variable_t *v = parallel_call_dummy(x, i, &not_passed);
    if (not_passed) return false;
    if (v == nullptr) return true;
    return v->m_intent != ASR::intentType::In && !v->m_value_attr;
}

bool parallel_call_defines(const ASR::SubroutineCall_t &x, size_t i) {
    ASR::Variable_t *v = parallel_call_dummy(x, i);
    return v != nullptr && v->m_intent == ASR::intentType::Out;
}

bool parallel_call_may_define(const ASR::FunctionCall_t &x, size_t i) {
    bool not_passed;
    ASR::Variable_t *v = parallel_call_dummy(x, i, &not_passed);
    if (not_passed) return false;
    if (v == nullptr) return true;
    return v->m_intent != ASR::intentType::In && !v->m_value_attr;
}

ASR::symbol_t *parallel_defined_variable(ASR::expr_t *e,
        const std::map<ASR::symbol_t*, ASR::expr_t*> *associates) {
    // An associate name stands for what it is associated with. A name an
    // outer construct gives may be associated with an inner one's, hence
    // the loop, bounded in case a map ever relates a name to itself.
    auto resolve = [&](ASR::expr_t *d) {
        for (int depth = 0; depth < 16; depth++) {
            while (true) {
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*d)) {
                    d = ASR::down_cast<ASR::ArrayPhysicalCast_t>(d)->m_arg;
                } else if (ASR::is_a<ASR::StringPhysicalCast_t>(*d)) {
                    d = ASR::down_cast<ASR::StringPhysicalCast_t>(d)->m_arg;
                } else {
                    break;
                }
            }
            if (associates == nullptr || !ASR::is_a<ASR::Var_t>(*d)) break;
            auto it = associates->find(ASR::down_cast<ASR::Var_t>(d)->m_v);
            if (it == associates->end()) break;
            d = it->second;
        }
        return d;
    };
    e = resolve(e);
    // An allocatable or pointer array component handed over whole: what
    // is defined is its elements.
    if (!ASR::is_a<ASR::Var_t>(*e) && ASRUtils::is_array(
            ASRUtils::expr_type(e)) && ASRUtils::is_allocatable_or_pointer(
                ASRUtils::expr_type(e))) {
        return nullptr;
    }
    while (true) {
        ASR::expr_t *base = nullptr;
        if (ASR::is_a<ASR::Var_t>(*e)) {
            if (ASRUtils::is_array(ASRUtils::expr_type(e))) return nullptr;
            return ASR::down_cast<ASR::Var_t>(e)->m_v;
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            base = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
        } else if (ASR::is_a<ASR::UnionInstanceMember_t>(*e)) {
            base = ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
            base = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ArraySection_t>(*e)) {
            base = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ComplexRe_t>(*e)) {
            base = ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::ComplexIm_t>(*e)) {
            base = ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::StringItem_t>(*e)) {
            base = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::StringSection_t>(*e)) {
            base = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
        } else {
            return nullptr;
        }
        base = resolve(base);
        // A part of what an allocatable or a pointer designates is not
        // stored in the variable.
        if (!ASR::is_a<ASR::Var_t>(*base) &&
                ASRUtils::is_allocatable_or_pointer(
                    ASRUtils::expr_type(base))) {
            return nullptr;
        }
        if (ASR::is_a<ASR::Var_t>(*base) && ASRUtils::is_array(
                ASRUtils::expr_type(base))) {
            return nullptr;
        }
        e = base;
    }
}

namespace {

// The variable a designator is a part of, as the designator names it, or
// nullptr when it is not a part of a variable (a function result).
ASR::symbol_t *parallel_designator_root(ASR::expr_t *e) {
    while (true) {
        if (ASR::is_a<ASR::Var_t>(*e)) {
            return ASR::down_cast<ASR::Var_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*e)) {
            e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::StringPhysicalCast_t>(*e)) {
            e = ASR::down_cast<ASR::StringPhysicalCast_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
        } else if (ASR::is_a<ASR::UnionInstanceMember_t>(*e)) {
            e = ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
            e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ArraySection_t>(*e)) {
            e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
        } else if (ASR::is_a<ASR::ComplexRe_t>(*e)) {
            e = ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::ComplexIm_t>(*e)) {
            e = ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::StringItem_t>(*e)) {
            e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
        } else if (ASR::is_a<ASR::StringSection_t>(*e)) {
            e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
        } else {
            return nullptr;
        }
    }
}

// Whether `scope` is part of a submodule, which may define the protected
// variables of its ancestor modules.
bool parallel_in_submodule(SymbolTable *scope) {
    for (SymbolTable *t = scope; t; t = t->parent) {
        if (t->asr_owner && ASR::is_a<ASR::symbol_t>(*t->asr_owner)) {
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
                t->asr_owner);
            if (ASR::is_a<ASR::Module_t>(*owner)) {
                return ASR::down_cast<ASR::Module_t>(owner)->m_parent_module
                    != nullptr;
            }
        }
    }
    return false;
}

// Whether the program may define the designator `d` at all. A part of an
// intent(in) dummy argument, of a named constant or of a protected module
// variable used outside its module (and its submodules) it may not, unless
// a pointer on the way designates the storage of another variable.
bool parallel_definable(ASR::expr_t *d) {
    while (true) {
        if (ASRUtils::is_pointer(ASRUtils::expr_type(d))) return true;
        if (ASR::is_a<ASR::Var_t>(*d)) break;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*d)) {
            d = ASR::down_cast<ASR::ArrayPhysicalCast_t>(d)->m_arg;
        } else if (ASR::is_a<ASR::StringPhysicalCast_t>(*d)) {
            d = ASR::down_cast<ASR::StringPhysicalCast_t>(d)->m_arg;
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*d)) {
            d = ASR::down_cast<ASR::StructInstanceMember_t>(d)->m_v;
        } else if (ASR::is_a<ASR::UnionInstanceMember_t>(*d)) {
            d = ASR::down_cast<ASR::UnionInstanceMember_t>(d)->m_v;
        } else if (ASR::is_a<ASR::ArrayItem_t>(*d)) {
            d = ASR::down_cast<ASR::ArrayItem_t>(d)->m_v;
        } else if (ASR::is_a<ASR::ArraySection_t>(*d)) {
            d = ASR::down_cast<ASR::ArraySection_t>(d)->m_v;
        } else if (ASR::is_a<ASR::ComplexRe_t>(*d)) {
            d = ASR::down_cast<ASR::ComplexRe_t>(d)->m_arg;
        } else if (ASR::is_a<ASR::ComplexIm_t>(*d)) {
            d = ASR::down_cast<ASR::ComplexIm_t>(d)->m_arg;
        } else if (ASR::is_a<ASR::StringItem_t>(*d)) {
            d = ASR::down_cast<ASR::StringItem_t>(d)->m_arg;
        } else if (ASR::is_a<ASR::StringSection_t>(*d)) {
            d = ASR::down_cast<ASR::StringSection_t>(d)->m_arg;
        } else {
            return true;
        }
    }
    ASR::symbol_t *named = ASR::down_cast<ASR::Var_t>(d)->m_v;
    ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(named);
    if (!ASR::is_a<ASR::Variable_t>(*sym)) return true;
    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
    if (v->m_intent == ASR::intentType::In
            || v->m_storage == ASR::storage_typeType::Parameter) {
        return false;
    }
    return !(v->m_is_protected && ASR::is_a<ASR::ExternalSymbol_t>(*named)
        && !parallel_in_submodule(ASR::down_cast<ASR::ExternalSymbol_t>(
            named)->m_parent_symtab));
}

// The variables the expressions and statements walked name. Types are not
// walked: an expression in a type (a bound of a function result) names the
// dummy arguments of another procedure.
class ParallelNamedVariables
        : public ASRUtils::BlockBodyWalkVisitor<ParallelNamedVariables> {
public:
    std::set<ASR::symbol_t*> found;
    void visit_Var(const ASR::Var_t &x) {
        if (ASR::is_a<ASR::Variable_t>(
                *ASRUtils::symbol_get_past_external(x.m_v))) {
            found.insert(x.m_v);
        }
    }
    void visit_ttype(const ASR::ttype_t &) {}
};

// The actual arguments, in the expressions of one statement (`root`), of
// the function references that may define them; the statements nested in
// `root` are not walked, nor are types (see ParallelNamedVariables).
class ParallelFunctionActuals
        : public ASR::BaseWalkVisitor<ParallelFunctionActuals> {
public:
    const ASR::stmt_t *root;
    // The actual argument, and whether it may stand for a sequence of
    // elements (ParallelDefinitionSite::sequence).
    std::vector<std::pair<ASR::expr_t*, bool>> found;

    explicit ParallelFunctionActuals(const ASR::stmt_t *root_) : root(root_) {}

    void visit_stmt(const ASR::stmt_t &x) {
        if (&x == root) ASR::BaseWalkVisitor<ParallelFunctionActuals>::visit_stmt(x);
    }
    void visit_ttype(const ASR::ttype_t &) {}

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_value && parallel_call_may_define(x, i)) {
                ASR::Variable_t *dummy = parallel_call_dummy(x, i);
                found.push_back({x.m_args[i].m_value, dummy == nullptr
                    || ASRUtils::is_array(dummy->m_type)});
            }
        }
        // The passed object of a type-bound reference, unless it is one of
        // the actual arguments already (parallel_call_object_is_argument).
        ASR::symbol_t *callee = ASRUtils::symbol_get_past_external(x.m_name);
        bool object_is_argument = false;
        if (x.m_dt && ASR::is_a<ASR::StructMethodDeclaration_t>(*callee)) {
            ASR::StructMethodDeclaration_t *m =
                ASR::down_cast<ASR::StructMethodDeclaration_t>(callee);
            ASR::symbol_t *proc = ASRUtils::symbol_get_past_external(
                m->m_proc);
            object_is_argument = !m->m_is_nopass && proc != nullptr
                && ASR::is_a<ASR::Function_t>(*proc)
                && ASR::down_cast<ASR::Function_t>(proc)->n_args == x.n_args;
        }
        if (x.m_dt && !object_is_argument
                && parallel_call_may_define(x, x.n_args)) {
            found.push_back({x.m_dt, true});
        }
        ASR::BaseWalkVisitor<ParallelFunctionActuals>::visit_FunctionCall(x);
    }
};

} // namespace

void parallel_stmt_definitions(const ASR::stmt_t &s,
        const std::function<void(const ParallelDefinitionSite&)> &note) {
    using How = ParallelDefinition;
    auto untracked_variable = [&](ASR::symbol_t *v) {
        note({How::Untracked, nullptr, v, false, ParallelIndex::None});
    };
    // Every variable `e` names.
    auto untracked_names = [&](ASR::expr_t *e) {
        if (e == nullptr) return;
        ParallelNamedVariables named;
        named.visit_expr(*e);
        for (ASR::symbol_t *v : named.found) untracked_variable(v);
    };
    // The variable a designator defined in an untracked way is a part of;
    // every variable it names when it is not a part of one. What the
    // program cannot define (parallel_definable) no statement defines: an
    // intent(in) dummy argument handed to a procedure whose dummy argument
    // has no intent is left alone by it.
    auto untracked_designator = [&](ASR::expr_t *d) {
        if (d == nullptr || !parallel_definable(d)) return;
        if (ASR::symbol_t *v = parallel_designator_root(d)) {
            untracked_variable(v);
        } else {
            untracked_names(d);
        }
    };
    auto define = [&](ASR::expr_t *d, How how, bool sequence = false) {
        if (d == nullptr || !parallel_definable(d)) return;
        if (how == How::Untracked) {
            untracked_designator(d);
        } else if (ASR::is_a<ASR::ImpliedDoLoop_t>(*d)) {
            // `(a(k), k = 1, n)`: what each trip defines is not one
            // designator, and the implied DO defines its own index too.
            untracked_names(d);
        } else {
            note({how, d, nullptr, sequence, ParallelIndex::None});
        }
    };
    // The actual arguments of the function references in the expressions
    // of the statement. After a statement that runs on to the next one,
    // what they define is stored back like what the statement defines;
    // one that decides which statements run next (the condition of an IF,
    // the bounds of a loop) is followed by no single place to store it.
    auto function_actuals = [&](How how) {
        ParallelFunctionActuals actuals(&s);
        actuals.visit_stmt(s);
        for (auto &a : actuals.found) define(a.first, how, a.second);
    };
    // The specifiers of an input/output statement: with `err=` an error
    // jumps to a label, past any store after the statement.
    auto specifiers = [&](ASR::expr_t *err, std::initializer_list<ASR::expr_t*>
            defined, std::initializer_list<ASR::expr_t*> may_define) {
        for (ASR::expr_t *e : defined) {
            define(e, err ? How::Untracked : How::Defined);
        }
        for (ASR::expr_t *e : may_define) {
            define(e, err ? How::Untracked : How::MayDefine);
        }
    };
    switch (s.type) {
        case ASR::stmtType::Assignment: {
            const ASR::Assignment_t &x = *ASR::down_cast<ASR::Assignment_t>(&s);
            define(x.m_target, How::Assigned);
            if (x.m_overloaded) parallel_stmt_definitions(*x.m_overloaded, note);
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::SubroutineCall: {
            const ASR::SubroutineCall_t &x =
                *ASR::down_cast<ASR::SubroutineCall_t>(&s);
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::expr_t *a = x.m_args[i].m_value;
                if (a == nullptr || !parallel_call_may_define(x, i)) continue;
                ASR::Variable_t *dummy = parallel_call_dummy(x, i);
                define(a, parallel_call_defines(x, i) ? How::Defined
                    : How::MayDefine, dummy == nullptr
                    || ASRUtils::is_array(dummy->m_type));
            }
            if (x.m_dt && !parallel_call_object_is_argument(x)
                    && parallel_call_may_define(x, x.n_args)) {
                define(x.m_dt, How::MayDefine, true);
            }
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::IntrinsicImpureSubroutine: {
            // Which arguments an intrinsic subroutine defines depends on
            // the subroutine: every one may be.
            const ASR::IntrinsicImpureSubroutine_t &x =
                *ASR::down_cast<ASR::IntrinsicImpureSubroutine_t>(&s);
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i] && parallel_designator_root(x.m_args[i])) {
                    define(x.m_args[i], How::MayDefine);
                }
            }
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::DoLoop: {
            const ASR::DoLoop_t &x = *ASR::down_cast<ASR::DoLoop_t>(&s);
            if (x.m_head.m_v) {
                note({How::Assigned, x.m_head.m_v, nullptr, false,
                    ParallelIndex::Loop});
            }
            function_actuals(How::Untracked);
            return;
        }
        case ASR::stmtType::DoConcurrentLoop: {
            const ASR::DoConcurrentLoop_t &x =
                *ASR::down_cast<ASR::DoConcurrentLoop_t>(&s);
            for (size_t i = 0; i < x.n_head; i++) {
                if (x.m_head[i].m_v) {
                    note({How::Assigned, x.m_head[i].m_v, nullptr, false,
                        ParallelIndex::Construct});
                }
            }
            function_actuals(How::Untracked);
            return;
        }
        case ASR::stmtType::ForAllSingle: {
            // One assignment, run for each value of the index, which is a
            // construct entity (Fortran 2018, 19.4) like that of a DO
            // CONCURRENT.
            const ASR::ForAllSingle_t &x =
                *ASR::down_cast<ASR::ForAllSingle_t>(&s);
            if (x.m_head.m_v) {
                note({How::Assigned, x.m_head.m_v, nullptr, false,
                    ParallelIndex::Construct});
            }
            parallel_stmt_definitions(*x.m_assign_stmt, note);
            function_actuals(How::Untracked);
            return;
        }
        case ASR::stmtType::If:
        case ASR::stmtType::WhileLoop:
        case ASR::stmtType::Select:
        case ASR::stmtType::SelectType:
        case ASR::stmtType::SelectRank:
        case ASR::stmtType::Where:
        case ASR::stmtType::IfArithmetic:
        case ASR::stmtType::OMPRegion:
        case ASR::stmtType::Stop:
        case ASR::stmtType::ErrorStop: {
            function_actuals(How::Untracked);
            return;
        }
        case ASR::stmtType::BlockCall:
        case ASR::stmtType::AssociateBlockCall:
        case ASR::stmtType::Exit:
        case ASR::stmtType::Cycle:
        case ASR::stmtType::Return:
        case ASR::stmtType::GoTo:
        case ASR::stmtType::GoToTarget: {
            return;
        }
        case ASR::stmtType::Print:
        case ASR::stmtType::Assert:
        case ASR::stmtType::Expr:
        case ASR::stmtType::DebugCheckArrayBounds: {
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::FileRead: {
            const ASR::FileRead_t &x = *ASR::down_cast<ASR::FileRead_t>(&s);
            for (size_t i = 0; i < x.n_values; i++) {
                define(x.m_values[i], How::Defined);
            }
            specifiers(nullptr, {x.m_iostat, x.m_size, x.m_id}, {x.m_iomsg});
            if (x.m_nml) {
                ASR::symbol_t *n = ASRUtils::symbol_get_past_external(
                    x.m_nml);
                if (ASR::is_a<ASR::Namelist_t>(*n)) {
                    ASR::Namelist_t *group = ASR::down_cast<ASR::Namelist_t>(
                        n);
                    for (size_t i = 0; i < group->n_var_list; i++) {
                        untracked_variable(group->m_var_list[i]);
                    }
                }
            }
            if (x.m_overloaded) parallel_stmt_definitions(*x.m_overloaded, note);
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::FileWrite: {
            const ASR::FileWrite_t &x = *ASR::down_cast<ASR::FileWrite_t>(&s);
            // An internal file is a character variable the statement
            // writes its records to.
            if (x.m_unit && ASRUtils::is_character(*ASRUtils::expr_type(
                    x.m_unit))) {
                define(x.m_unit, How::Defined);
            }
            specifiers(nullptr, {x.m_iostat, x.m_id}, {x.m_iomsg});
            if (x.m_overloaded) parallel_stmt_definitions(*x.m_overloaded, note);
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::FileOpen: {
            const ASR::FileOpen_t &x = *ASR::down_cast<ASR::FileOpen_t>(&s);
            specifiers(nullptr, {x.m_newunit, x.m_iostat}, {x.m_iomsg});
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::FileClose: {
            const ASR::FileClose_t &x = *ASR::down_cast<ASR::FileClose_t>(&s);
            specifiers(x.m_err, {x.m_iostat}, {x.m_iomsg});
            function_actuals(x.m_err ? How::Untracked : How::MayDefine);
            return;
        }
        case ASR::stmtType::FileBackspace: {
            const ASR::FileBackspace_t &x =
                *ASR::down_cast<ASR::FileBackspace_t>(&s);
            specifiers(x.m_err, {x.m_iostat}, {x.m_iomsg});
            function_actuals(x.m_err ? How::Untracked : How::MayDefine);
            return;
        }
        case ASR::stmtType::FileRewind: {
            const ASR::FileRewind_t &x = *ASR::down_cast<ASR::FileRewind_t>(&s);
            specifiers(x.m_err, {x.m_iostat}, {x.m_iomsg});
            function_actuals(x.m_err ? How::Untracked : How::MayDefine);
            return;
        }
        case ASR::stmtType::FileEndfile: {
            const ASR::FileEndfile_t &x =
                *ASR::down_cast<ASR::FileEndfile_t>(&s);
            specifiers(x.m_err, {x.m_iostat}, {x.m_iomsg});
            function_actuals(x.m_err ? How::Untracked : How::MayDefine);
            return;
        }
        case ASR::stmtType::Flush: {
            const ASR::Flush_t &x = *ASR::down_cast<ASR::Flush_t>(&s);
            specifiers(x.m_err, {x.m_iostat}, {x.m_iomsg});
            function_actuals(x.m_err ? How::Untracked : How::MayDefine);
            return;
        }
        case ASR::stmtType::FileInquire: {
            const ASR::FileInquire_t &x =
                *ASR::down_cast<ASR::FileInquire_t>(&s);
            specifiers(x.m_err, {x.m_iostat, x.m_exist, x.m_opened,
                x.m_number, x.m_named, x.m_name, x.m_access, x.m_sequential,
                x.m_direct, x.m_form, x.m_formatted, x.m_unformatted,
                x.m_recl, x.m_nextrec, x.m_blank, x.m_position, x.m_action,
                x.m_read, x.m_write, x.m_readwrite, x.m_delim, x.m_pad,
                x.m_flen, x.m_blocksize, x.m_convert, x.m_carriagecontrol,
                x.m_size, x.m_pos, x.m_iolength, x.m_decimal, x.m_sign,
                x.m_encoding, x.m_stream, x.m_round, x.m_pending,
                x.m_asynchronous}, {x.m_iomsg});
            function_actuals(x.m_err ? How::Untracked : How::MayDefine);
            return;
        }
        case ASR::stmtType::Allocate: {
            // Allocating an object changes what it designates, which a
            // copy of the variable holding it would not follow.
            const ASR::Allocate_t &x = *ASR::down_cast<ASR::Allocate_t>(&s);
            for (size_t i = 0; i < x.n_args; i++) {
                untracked_designator(x.m_args[i].m_a);
            }
            specifiers(nullptr, {x.m_stat}, {x.m_errmsg});
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::ExplicitDeallocate: {
            const ASR::ExplicitDeallocate_t &x =
                *ASR::down_cast<ASR::ExplicitDeallocate_t>(&s);
            for (size_t i = 0; i < x.n_vars; i++) {
                untracked_designator(x.m_vars[i]);
            }
            specifiers(nullptr, {x.m_stat}, {x.m_errmsg});
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::ImplicitDeallocate: {
            const ASR::ImplicitDeallocate_t &x =
                *ASR::down_cast<ASR::ImplicitDeallocate_t>(&s);
            for (size_t i = 0; i < x.n_vars; i++) {
                untracked_designator(x.m_vars[i]);
            }
            return;
        }
        case ASR::stmtType::ReAlloc: {
            const ASR::ReAlloc_t &x = *ASR::down_cast<ASR::ReAlloc_t>(&s);
            for (size_t i = 0; i < x.n_args; i++) {
                untracked_designator(x.m_args[i].m_a);
            }
            function_actuals(How::MayDefine);
            return;
        }
        case ASR::stmtType::Associate: {
            // The pointer, and what it is associated with, which a
            // definition through the pointer defines.
            const ASR::Associate_t &x = *ASR::down_cast<ASR::Associate_t>(&s);
            untracked_designator(x.m_target);
            untracked_designator(x.m_value);
            function_actuals(How::Untracked);
            return;
        }
        case ASR::stmtType::Nullify: {
            const ASR::Nullify_t &x = *ASR::down_cast<ASR::Nullify_t>(&s);
            for (size_t i = 0; i < x.n_vars; i++) {
                untracked_designator(x.m_vars[i]);
            }
            return;
        }
        case ASR::stmtType::CPtrToPointer: {
            const ASR::CPtrToPointer_t &x =
                *ASR::down_cast<ASR::CPtrToPointer_t>(&s);
            untracked_designator(x.m_ptr);
            untracked_names(x.m_cptr);
            function_actuals(How::Untracked);
            return;
        }
        default: {
            // A kind of statement this function does not know: everything
            // it names may be defined, in a way nothing follows.
            ParallelNamedVariables named;
            named.visit_stmt(s);
            for (ASR::symbol_t *v : named.found) untracked_variable(v);
            return;
        }
    }
}

ASR::expr_t *parallel_value_changed(Allocator &al, const Location &loc,
        ASR::expr_t *after, ASR::expr_t *before) {
    ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(after));
    ASR::ttype_t *logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc,
        4));
    ASRUtils::ExprStmtDuplicator dup(al);
    auto compare = [&](ASR::expr_t *x, ASR::cmpopType op, ASR::expr_t *y) {
        x = dup.duplicate_expr(x);
        y = dup.duplicate_expr(y);
        if (ASR::is_a<ASR::Complex_t>(*t)) {
            return ASRUtils::EXPR(ASR::make_ComplexCompare_t(al, loc, x, op,
                y, logical_type, nullptr));
        }
        return ASRUtils::EXPR(ASR::make_RealCompare_t(al, loc, x, op, y,
            logical_type, nullptr));
    };
    ASR::cmpopType ne = ASR::cmpopType::NotEq;
    switch (t->type) {
        case ASR::ttypeType::Integer:
            return ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, loc,
                dup.duplicate_expr(after), ne, dup.duplicate_expr(before),
                logical_type, nullptr));
        case ASR::ttypeType::Logical:
            return ASRUtils::EXPR(ASR::make_LogicalCompare_t(al, loc,
                dup.duplicate_expr(after), ne, dup.duplicate_expr(before),
                logical_type, nullptr));
        default: {
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*t)
                || ASR::is_a<ASR::Complex_t>(*t));
            // after /= before .and. (after == after .or. before == before)
            ASR::expr_t *not_both_nan = ASRUtils::EXPR(
                ASR::make_LogicalBinOp_t(al, loc,
                    compare(after, ASR::cmpopType::Eq, after),
                    ASR::logicalbinopType::Or,
                    compare(before, ASR::cmpopType::Eq, before),
                    logical_type, nullptr));
            return ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, loc,
                compare(after, ne, before), ASR::logicalbinopType::And,
                not_both_nan, logical_type, nullptr));
        }
    }
}

std::set<ASR::symbol_t*> parallel_storage_associated(SymbolTable *scope) {
    std::set<ASR::symbol_t*> found;
    // What a `GetPointer` points into, and the pointer an EQUIVALENCE
    // makes of the other variable.
    struct Equivalences
            : public ASRUtils::BlockBodyWalkVisitor<Equivalences> {
        std::set<ASR::symbol_t*> &found;
        explicit Equivalences(std::set<ASR::symbol_t*> &found_)
            : found(found_) {}
        void visit_GetPointer(const ASR::GetPointer_t &x) {
            ParallelNamedVariables named;
            named.visit_expr(*x.m_arg);
            for (ASR::symbol_t *v : named.found) {
                found.insert(ASRUtils::symbol_get_past_external(v));
            }
        }
        void visit_CPtrToPointer(const ASR::CPtrToPointer_t &x) {
            if (ASR::symbol_t *v = parallel_designator_root(x.m_ptr)) {
                found.insert(ASRUtils::symbol_get_past_external(v));
            }
            ASRUtils::BlockBodyWalkVisitor<Equivalences>
                ::visit_CPtrToPointer(x);
        }
    } c(found);
    // The statements of the procedures (or main program) around `scope`:
    // the variables of a host are those of the procedures it contains.
    std::set<SymbolTable*> tables;
    for (SymbolTable *t = scope; t; t = t->parent) {
        tables.insert(t);
        if (t->asr_owner == nullptr
                || !ASR::is_a<ASR::symbol_t>(*t->asr_owner)) {
            continue;
        }
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(t->asr_owner);
        if (ASR::is_a<ASR::Program_t>(*owner)) {
            ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(owner);
            for (size_t i = 0; i < p->n_body; i++) c.visit_stmt(*p->m_body[i]);
        } else if (ASR::is_a<ASR::Function_t>(*owner)) {
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(owner);
            for (size_t i = 0; i < f->n_body; i++) c.visit_stmt(*f->m_body[i]);
        }
    }
    // A module variable EQUIVALENCEd with another is a pointer whose value
    // points into the other, which may be the one the loop names. A
    // variable reaches the loop from its module by use.
    for (SymbolTable *t = scope; t; t = t->parent) {
        for (auto &item : t->get_scope()) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                item.second);
            if (sym != nullptr && ASR::is_a<ASR::Variable_t>(*sym)) {
                tables.insert(
                    ASR::down_cast<ASR::Variable_t>(sym)->m_parent_symtab);
            }
        }
    }
    for (SymbolTable *t : tables) {
        for (auto &item : t->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            std::set<ASR::symbol_t*> into;
            Equivalences pointee(into);
            for (ASR::expr_t *e : {v->m_symbolic_value, v->m_value}) {
                if (e) pointee.visit_expr(*e);
            }
            if (into.empty()) continue;
            found.insert(into.begin(), into.end());
            found.insert(item.second);
        }
    }
    return found;
}

// --- what may be read once the loop has run ------------------------------

namespace {

// The procedure or main program whose body holds the statements of
// `scope`, past the BLOCK and ASSOCIATE constructs around them.
ASR::symbol_t *parallel_procedure_of(SymbolTable *scope) {
    for (; scope && scope->asr_owner; scope = scope->parent) {
        if (scope->asr_owner->type != ASR::asrType::symbol) return nullptr;
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
            scope->asr_owner);
        if (ASR::is_a<ASR::Program_t>(*owner)
                || ASR::is_a<ASR::Function_t>(*owner)) {
            return owner;
        }
        if (!ASR::is_a<ASR::Block_t>(*owner)
                && !ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
            return nullptr;
        }
    }
    return nullptr;
}

class ParallelLoopFinder : public ASRUtils::BlockBodyWalkVisitor<ParallelLoopFinder> {
public:
    const ASR::OMPRegion_t *loop;
    bool found = false;
    ParallelLoopFinder(const ASR::OMPRegion_t *loop_) : loop(loop_) {}
    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        if (&x == loop) {
            found = true;
            return;
        }
        ASR::BaseWalkVisitor<ParallelLoopFinder>::visit_OMPRegion(x);
    }
};

// Adds to `names` what may be referenced once `loop` has run, when one of
// `stmts` holds it, and says whether one does.
bool parallel_collect_after_loop(ASR::stmt_t **stmts, size_t n,
        const ASR::OMPRegion_t &loop, std::set<std::string> &names) {
    for (size_t i = 0; i < n; i++) {
        ParallelLoopFinder finder(&loop);
        finder.visit_stmt(*stmts[i]);
        if (!finder.found) continue;
        ASR::stmt_t *s = stmts[i];
        if (s != &loop.base) {
            // Only the branch of an IF or the body of a BLOCK or ASSOCIATE
            // holding the loop is followed into; any other construct, a
            // loop around it in particular, can run its statements again
            // after the loop, so all of them count -- the loop's own
            // among them, which may read what it left the time before.
            bool inner = false;
            if (ASR::is_a<ASR::If_t>(*s)) {
                ASR::If_t *x = ASR::down_cast<ASR::If_t>(s);
                inner = parallel_collect_after_loop(x->m_body, x->n_body, loop,
                        names)
                    || parallel_collect_after_loop(x->m_orelse, x->n_orelse,
                        loop, names);
            } else if (ASR::is_a<ASR::BlockCall_t>(*s)) {
                ASR::symbol_t *m = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::BlockCall_t>(s)->m_m);
                if (ASR::is_a<ASR::Block_t>(*m)) {
                    ASR::Block_t *b = ASR::down_cast<ASR::Block_t>(m);
                    inner = parallel_collect_after_loop(b->m_body, b->n_body,
                        loop, names);
                }
            } else if (ASR::is_a<ASR::AssociateBlockCall_t>(*s)) {
                ASR::symbol_t *m = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::AssociateBlockCall_t>(s)->m_m);
                if (ASR::is_a<ASR::AssociateBlock_t>(*m)) {
                    ASR::AssociateBlock_t *b =
                        ASR::down_cast<ASR::AssociateBlock_t>(m);
                    inner = parallel_collect_after_loop(b->m_body, b->n_body,
                        loop, names);
                }
            }
            if (!inner) {
                PostLoopVarCollector c(names);
                c.visit_stmt(*s);
            }
        }
        PostLoopVarCollector c(names, &loop);
        for (size_t j = i + 1; j < n; j++) {
            c.visit_stmt(*stmts[j]);
        }
        return true;
    }
    return false;
}

class ParallelGoToFinder : public ASRUtils::BlockBodyWalkVisitor<ParallelGoToFinder> {
public:
    bool found = false;
    void visit_GoTo(const ASR::GoTo_t &) { found = true; }
};

// Adds to `names` what the procedures contained in `scope` reference,
// any of which a statement after a loop may call: in their statements and
// in their declarations (the bounds of a local array, the length of a
// dummy, the result's), and in those of the procedures and constructs
// they contain in turn. An interface body has no access to its host.
void parallel_collect_contained(SymbolTable *scope, std::set<std::string> &names) {
    for (auto &item : scope->get_scope()) {
        if (!ASR::is_a<ASR::Function_t>(*item.second)) continue;
        ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(item.second);
        if (ASRUtils::get_FunctionType(f)->m_deftype
                == ASR::deftypeType::Interface) {
            continue;
        }
        PostLoopVarCollector c(names);
        c.visit_symbol(*item.second);
    }
}

// Adds to `names` what the associate names that the ASSOCIATE constructs
// around the statements of `scope` give, out to `proc_scope`, stand for,
// when `names` holds the name: the loop may define the variable, and a
// statement after it read it through that name. A name an inner
// construct gives may stand for one an outer construct gives, hence from
// the innermost out. A name given to the value of an expression holds a
// copy made on entry, and reading it reads nothing the loop defines.
void parallel_collect_associated(SymbolTable *scope, SymbolTable *proc_scope,
        std::set<std::string> &names) {
    for (SymbolTable *t = scope; t && t != proc_scope; t = t->parent) {
        if (t->asr_owner == nullptr
                || t->asr_owner->type != ASR::asrType::symbol) {
            return;
        }
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(t->asr_owner);
        if (!ASR::is_a<ASR::AssociateBlock_t>(*owner)) continue;
        ASR::AssociateBlock_t *ab = ASR::down_cast<ASR::AssociateBlock_t>(
            owner);
        for (size_t i = 0; i < ab->n_body; i++) {
            if (!ASR::is_a<ASR::Associate_t>(*ab->m_body[i])) continue;
            ASR::Associate_t *a = ASR::down_cast<ASR::Associate_t>(
                ab->m_body[i]);
            if (!ASR::is_a<ASR::Var_t>(*a->m_target) || names.count(
                    ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(
                        a->m_target)->m_v)) == 0) {
                continue;
            }
            PostLoopVarCollector c(names);
            c.visit_expr(*a->m_value);
        }
    }
}

} // namespace

std::set<std::string> parallel_names_referenced_after_loop(
        const ASR::OMPRegion_t &loop, SymbolTable *scope, bool &everything) {
    std::set<std::string> names;
    everything = false;
    ASR::symbol_t *proc = parallel_procedure_of(scope);
    if (proc == nullptr) return names;
    ASR::stmt_t **body;
    size_t n_body;
    if (ASR::is_a<ASR::Program_t>(*proc)) {
        ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(proc);
        body = p->m_body;
        n_body = p->n_body;
    } else {
        ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(proc);
        body = f->m_body;
        n_body = f->n_body;
    }
    ParallelGoToFinder jumps;
    for (size_t i = 0; i < n_body && !jumps.found; i++) {
        jumps.visit_stmt(*body[i]);
    }
    if (jumps.found) {
        everything = true;
        return names;
    }
    parallel_collect_after_loop(body, n_body, loop, names);
    parallel_collect_contained(ASRUtils::symbol_symtab(proc), names);
    parallel_collect_associated(scope, ASRUtils::symbol_symtab(proc), names);
    return names;
}

bool parallel_visible_outside_procedure(ASR::symbol_t *sym, SymbolTable *scope) {
    if (sym == nullptr) return false;
    if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) return true;
    if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
    if (v->m_intent != ASR::intentType::Local) return true;
    // A pointer associated with a target reads it under another name, in
    // this procedure or in any other. A volatile or asynchronous variable
    // may be read by means the program does not show. A local pointer
    // itself is not: what reads its target under another name after the
    // loop is not known, and taking every pointer the loop defines through
    // for live would turn the temporaries of an iteration that the
    // consumers keep in a copy of each thread into values the device cannot
    // carry back.
    if (v->m_target_attr || v->m_is_volatile || v->m_is_asynchronous) {
        return true;
    }
    // Every procedure that declares the common block reads its storage.
    if (v->m_common_block != nullptr) return true;
    ASR::symbol_t *proc = parallel_procedure_of(scope);
    if (proc == nullptr) return true;
    if (v->m_storage == ASR::storage_typeType::Save
            && ASR::is_a<ASR::Function_t>(*proc)) {
        return true;
    }
    SymbolTable *proc_scope = ASRUtils::symbol_symtab(proc);
    for (SymbolTable *t = v->m_parent_symtab; t != proc_scope;
            t = t->parent) {
        if (t == nullptr || t->asr_owner == nullptr
                || t->asr_owner->type != ASR::asrType::symbol) {
            return true;
        }
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(t->asr_owner);
        if (!ASR::is_a<ASR::Block_t>(*owner)
                && !ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
            return true;
        }
    }
    return false;
}

// --- how the body defines a variable --------------------------------------

namespace {

// Whether the statements walked name the variable `v`.
class ParallelNamesVariable
        : public ASRUtils::BlockBodyWalkVisitor<ParallelNamesVariable> {
public:
    ASR::symbol_t *v;
    bool found = false;
    ParallelNamesVariable(ASR::symbol_t *v_) : v(v_) {}
    void visit_Var(const ASR::Var_t &x) {
        if (ASRUtils::symbol_get_past_external(x.m_v) == v) found = true;
    }
};

} // namespace

bool parallel_assigned_whole_first(ASR::symbol_t *v, ASR::stmt_t **body,
        size_t n_body) {
    for (size_t i = 0; i < n_body; i++) {
        if (ASR::is_a<ASR::Assignment_t>(*body[i])) {
            ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(body[i]);
            if (ASR::is_a<ASR::Var_t>(*a->m_target)
                    && ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v) == v) {
                ParallelNamesVariable value(v);
                value.visit_expr(*a->m_value);
                return !value.found;
            }
        }
        ParallelNamesVariable names(v);
        names.visit_stmt(*body[i]);
        if (names.found) return false;
    }
    return false;
}


// --- reading the statements in the order they run -------------------------

namespace {

using namespace AccessPaths;

// Whether statements and expressions of a procedure may access the values
// of one of its arrays (access_paths.h). Asking about its shape does not.
// The array is one `privatize_iteration_arrays` may make local: no pointer
// may point to it, and no procedure but this one names it. So what
// access_paths.h takes a call of a contained procedure, or a pointer it
// cannot resolve, to access -- anything -- includes the array only where
// the same statement names it as well (an associate name).
class ParallelArrayAccess {
public:
    ParallelArrayAccess(ASR::symbol_t *sym, SymbolTable *routine_,
            const PointerTargets &pointers_,
            std::map<ASR::Function_t*, bool> &outside_)
        : routine(routine_), pointers(pointers_), outside(outside_) {
        path.root = sym;
    }

    bool stmt(ASR::stmt_t *s) {
        return accesses([&](auto &v) { v.visit_stmt(*s); });
    }

    bool expr(ASR::expr_t *e) {
        return e != nullptr
            && accesses([&](auto &v) { v.visit_expr(*e); });
    }

    bool head(const ASR::do_loop_head_t &h) {
        return expr(h.m_v) || expr(h.m_start) || expr(h.m_end)
            || expr(h.m_increment);
    }

    bool clause(ASR::omp_clause_t *x) {
        return accesses([&](auto &v) { v.visit_omp_clause(*x); });
    }

    // What the declarations of a BLOCK evaluate on entry.
    bool declarations(SymbolTable *scope) {
        Accesses acc;
        AccessCollector c(acc, routine, pointers, outside);
        c.declarations(scope);
        if (acc.everything) {
            std::set<ASR::symbol_t*> names;
            VarSymbolCollector n(names);
            for (auto &item : scope->get_scope()) n.visit_symbol(*item.second);
            acc.everything = names.count(path.root) > 0;
        }
        return conflicts(acc, path, routine);
    }

    SymbolTable *procedure() const { return routine; }

private:
    SymbolTable *routine;
    const PointerTargets &pointers;
    std::map<ASR::Function_t*, bool> &outside;
    Path path;

    template <typename Visit>
    bool accesses(const Visit &visit) {
        Accesses acc;
        AccessCollector c(acc, routine, pointers, outside);
        visit(c);
        if (acc.everything) {
            std::set<ASR::symbol_t*> names;
            VarSymbolCollector n(names);
            visit(n);
            acc.everything = names.count(path.root) > 0;
        }
        return conflicts(acc, path, routine);
    }
};

// Whether an ASSOCIATE construct around a loop names the variable `access`
// asks about (parallel_named_by_associates).
bool parallel_associates_access(ParallelArrayAccess &access,
        ASR::symbol_t *sym,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    for (auto &assoc : enclosing_assoc_map) {
        if (assoc.first == sym || access.expr(assoc.second)) return true;
    }
    return false;
}

// Whether a procedure has a label a jump may enter a list of statements
// at, in its middle, which the reading below, from the start of each list,
// does not follow. Jumps out of a statement are `Leaves` (access_paths.h).
class ParallelJumpFinder : public ASRUtils::BlockBodyWalkVisitor<ParallelJumpFinder> {
public:
    bool found = false;
    void visit_GoTo(const ASR::GoTo_t &) { found = true; }
    void visit_GoToTarget(const ASR::GoToTarget_t &) { found = true; }
    void visit_IfArithmetic(const ASR::IfArithmetic_t &) { found = true; }
};

// What a run of statements does with the value an array (or a scalar,
// see `parallel_scalars_read_after_region`) held when the run was entered.
//   Untouched -- never reads it: the array is not accessed, or it is first
//                accessed by a definition of all of it on every path
//                that accesses it.
//   Defined   -- every path that goes on past the run defines all of it
//                before anything reads it.
//   Read      -- may read it, or this reading cannot tell.
// A path that leaves the run elsewhere -- `exit`, `cycle`, `return` -- is
// not one that goes on past it, and is reported apart (see `run`).
enum class ParallelFlow { Untouched, Defined, Read };

// Reads statements in the order they run, to find whether they may read
// the value `sym` held when they were entered. Every shape it does not
// know is taken to read it. A scalar `sym` (`arr` null) is defined only by
// `sym = v`.
class ParallelFlowReader {
public:
    ASR::symbol_t *sym;
    ASR::Array_t *arr;
    ParallelArrayAccess &access;

    ParallelFlowReader(ASR::symbol_t *sym_, ParallelArrayAccess &access_,
            const std::set<ASR::symbol_t*> &host_associated_)
        : sym(sym_), arr(ASR::is_a<ASR::Array_t>(*ASRUtils::symbol_type(sym_))
            ? ASR::down_cast<ASR::Array_t>(ASRUtils::symbol_type(sym_))
            : nullptr), access(access_),
            host_associated(host_associated_),
            structure(arr == nullptr && ASR::is_a<ASR::StructType_t>(
                *ASRUtils::extract_type(ASRUtils::symbol_type(sym_)))
                && !ASRUtils::is_class_type(ASRUtils::symbol_type(sym_))) {}

    // `escaped` is set when a path may leave the run elsewhere than past
    // its end, by a jump out of one of its statements, wherever that
    // statement nests it. Such a path skips what the rest of the run
    // defines.
    ParallelFlow run(ASR::stmt_t **body, size_t n_body, bool &escaped) {
        counters.clear();
        elements.clear();
        components.clear();
        for (size_t i = 0; i < n_body; i++) {
            Leaves leaves;
            leaves.visit_stmt(*body[i]);
            if (leaves.found) escaped = true;
            ParallelFlow f = stmt(body[i]);
            if (f != ParallelFlow::Untouched) return f;
            count(body[i]);
        }
        return ParallelFlow::Untouched;
    }

private:
    const std::set<ASR::symbol_t*> &host_associated;
    // Whether the variable is a scalar of a derived type.
    bool structure;

    // What the statements of the run read so far tell: the values of
    // integer locals known at this point of it, and the elements of the
    // array, by their offset in array element order, it has defined.
    // A run that defines every element one by one -- the array
    // constructor lowering `k = 1; t(k) = a; k = k + 1; t(k) = b; ...`,
    // or `t(1) = a; t(2) = b` -- defines all of it.
    std::map<ASR::symbol_t*, int64_t> counters;
    std::set<int64_t> elements;
    // The components of a derived-type scalar the run has defined whole
    // (`y%c = v`), which a statement may then read: each component is a
    // variable of its own (Fortran 2018, 9.4.2).
    std::set<ASR::symbol_t*> components;

    // An integer local that only a statement that names it can change.
    bool trackable(ASR::symbol_t *s) {
        if (s == sym || !ASR::is_a<ASR::Variable_t>(*s)) return false;
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
        return ASR::is_a<ASR::Integer_t>(*v->m_type)
            && v->m_intent == ASR::intentType::Local
            && !v->m_is_volatile && !v->m_is_asynchronous
            && v->m_common_block == nullptr
            && !reachable_elsewhere(s, access.procedure())
            && host_associated.count(s) == 0;
    }

    bool evaluate(ASR::expr_t *e, int64_t &v) {
        if (e == nullptr) return false;
        if (constant(e, v)) return true;
        switch (e->type) {
            case ASR::exprType::Var: {
                auto it = counters.find(ASR::down_cast<ASR::Var_t>(e)->m_v);
                if (it == counters.end()) return false;
                v = it->second;
                return true;
            }
            case ASR::exprType::ArrayBound: {
                // `lbound(t, d)` of a dimension with constant bounds, as
                // the array constructor lowering starts its counter.
                ASR::ArrayBound_t *b = ASR::down_cast<ASR::ArrayBound_t>(e);
                int64_t dim = 0, start = 0, length = 0;
                if (arr == nullptr || !ASR::is_a<ASR::Var_t>(*b->m_v) ||
                        ASR::down_cast<ASR::Var_t>(b->m_v)->m_v != sym ||
                        !constant(b->m_dim, dim) || dim < 1 ||
                        dim > (int64_t)arr->n_dims ||
                        !constant(arr->m_dims[dim - 1].m_start, start) ||
                        !constant(arr->m_dims[dim - 1].m_length, length)) {
                    return false;
                }
                v = b->m_bound == ASR::arrayboundType::LBound
                    ? start : start + length - 1;
                return true;
            }
            case ASR::exprType::Cast: {
                ASR::Cast_t *c = ASR::down_cast<ASR::Cast_t>(e);
                return c->m_kind == ASR::cast_kindType::IntegerToInteger
                    && evaluate(c->m_arg, v);
            }
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t *b = ASR::down_cast<ASR::IntegerBinOp_t>(
                    e);
                int64_t l = 0, r = 0;
                if (!evaluate(b->m_left, l) || !evaluate(b->m_right, r)) {
                    return false;
                }
                if (b->m_op == ASR::binopType::Add) v = l + r;
                else if (b->m_op == ASR::binopType::Sub) v = l - r;
                else return false;
                return true;
            }
            default: return false;
        }
    }

    // Follows the integer locals a statement the run went on past
    // assigns. Only two kinds of statement keep what is known: `k = e`
    // where `k` is such a local and `e` a value `evaluate` knows, which
    // calls nothing; and the definition of an element (`element`), which
    // calls no procedure that is not pure, and so changes no local but
    // its target. Every other statement -- an assignment to anything
    // else (an associate name of a local among them), a call, a loop,
    // an input statement -- may change one in ways not followed here,
    // and forgets them all.
    void count(ASR::stmt_t *s) {
        if (ASR::is_a<ASR::Assignment_t>(*s)) {
            ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(s);
            if (a->m_overloaded == nullptr && ASR::is_a<ASR::Var_t>(
                    *a->m_target)) {
                ASR::symbol_t *t = ASR::down_cast<ASR::Var_t>(
                    a->m_target)->m_v;
                int64_t v = 0;
                if (trackable(t) && evaluate(a->m_value, v)) {
                    counters[t] = v;
                    return;
                }
            } else if (element(s, nullptr)) {
                return;
            }
        }
        counters.clear();
    }

    // Whether `e` may call a procedure that is not pure, which may change
    // a local passed to it or reached through a pointer. A pure function
    // changes neither its arguments nor anything outside it (F2018
    // 15.7, C1583, C1594).
    static bool calls_impure(ASR::expr_t *e) {
        struct Calls : public ASR::BaseWalkVisitor<Calls> {
            bool found = false;
            void visit_FunctionCall(const ASR::FunctionCall_t &x) {
                ASR::symbol_t *f = ASRUtils::symbol_get_past_external(
                    x.m_name);
                if (!ASR::is_a<ASR::Function_t>(*f) ||
                        !ASRUtils::get_FunctionType(
                            ASR::down_cast<ASR::Function_t>(f))->m_pure) {
                    found = true;
                }
                ASR::BaseWalkVisitor<Calls>::visit_FunctionCall(x);
            }
        } calls;
        calls.visit_expr(*e);
        return calls.found;
    }

    // Whether an element of the array, its subscripts values known here,
    // is one the run has defined; `offset` is set to its position in
    // array element order.
    bool known_element(const ASR::ArrayItem_t &item, int64_t &offset,
            bool defined) {
        if (arr == nullptr || !ASR::is_a<ASR::Var_t>(*item.m_v) ||
                ASR::down_cast<ASR::Var_t>(item.m_v)->m_v != sym ||
                item.n_args != arr->n_dims) {
            return false;
        }
        int64_t position = 0, stride = 1;
        for (size_t d = 0; d < item.n_args; d++) {
            const ASR::array_index_t &idx = item.m_args[d];
            int64_t start = 0, length = 0, v = 0;
            if (idx.m_left || idx.m_step ||
                    !constant(arr->m_dims[d].m_start, start) ||
                    !constant(arr->m_dims[d].m_length, length) ||
                    !evaluate(idx.m_right, v) ||
                    v < start || v >= start + length) {
                return false;
            }
            position += (v - start) * stride;
            stride *= length;
        }
        offset = position;
        return !defined || elements.count(position) > 0;
    }

    // Whether `e` reads the array only through elements the run has
    // defined, `t(2) + 1.0` after `t(2) = a`.
    bool reads_defined(ASR::expr_t *e) {
        if (!access.expr(e)) return true;
        struct Reads : public ASR::BaseWalkVisitor<Reads> {
            ParallelFlowReader &r;
            bool ok = true;
            explicit Reads(ParallelFlowReader &r_) : r(r_) {}
            void visit_ArrayItem(const ASR::ArrayItem_t &x) {
                int64_t offset = 0;
                if (ASR::is_a<ASR::Var_t>(*x.m_v) &&
                        ASR::down_cast<ASR::Var_t>(x.m_v)->m_v == r.sym) {
                    ok = ok && r.known_element(x, offset, true);
                    return;
                }
                ASR::BaseWalkVisitor<Reads>::visit_ArrayItem(x);
            }
            void visit_Var(const ASR::Var_t &x) {
                if (x.m_v == r.sym) ok = false;
            }
        } reads(*this);
        reads.visit_expr(*e);
        return reads.ok;
    }

    // Whether `e` reads the derived-type scalar only through components
    // the run has defined whole, `y%c(2) + 1.0` after `y%c = a`.
    bool reads_defined_components(ASR::expr_t *e) {
        if (!access.expr(e)) return true;
        struct Reads : public ASR::BaseWalkVisitor<Reads> {
            ParallelFlowReader &r;
            bool ok = true;
            explicit Reads(ParallelFlowReader &r_) : r(r_) {}
            void visit_StructInstanceMember(
                    const ASR::StructInstanceMember_t &x) {
                if (ASR::is_a<ASR::Var_t>(*x.m_v) &&
                        ASR::down_cast<ASR::Var_t>(x.m_v)->m_v == r.sym) {
                    ok = ok && r.components.count(
                        ASRUtils::symbol_get_past_external(x.m_m)) > 0;
                    return;
                }
                ASR::BaseWalkVisitor<Reads>::visit_StructInstanceMember(x);
            }
            void visit_Var(const ASR::Var_t &x) {
                if (x.m_v == r.sym) ok = false;
            }
        } reads(*this);
        reads.visit_expr(*e);
        return reads.ok;
    }

    // An assignment that defines a component of the derived-type scalar
    // whole (`y%c = v`), or any other one, when what it reads of the
    // scalar is only components the run has defined: it reads nothing the
    // scalar held when the run was entered. That the run defines all of it
    // this way is not followed.
    ParallelFlow component(ASR::stmt_t *s) {
        ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(s);
        if (a->m_overloaded != nullptr
                || !reads_defined_components(a->m_value)) {
            return ParallelFlow::Read;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*a->m_target)) {
            ASR::StructInstanceMember_t *m =
                ASR::down_cast<ASR::StructInstanceMember_t>(a->m_target);
            if (ASR::is_a<ASR::Var_t>(*m->m_v) &&
                    ASR::down_cast<ASR::Var_t>(m->m_v)->m_v == sym) {
                // Assigning to an allocatable component reads whether it
                // is allocated, and to a pointer component reads where it
                // points.
                ASR::symbol_t *c = ASRUtils::symbol_get_past_external(
                    m->m_m);
                if (ASRUtils::is_allocatable_or_pointer(
                        ASRUtils::symbol_type(c))) {
                    return ParallelFlow::Read;
                }
                components.insert(c);
                return ParallelFlow::Untouched;
            }
        }
        return reads_defined_components(a->m_target)
            ? ParallelFlow::Untouched : ParallelFlow::Read;
    }

    // `t(i1, ..., ir) = v`, each subscript a value known here within the
    // declared bounds of its dimension, where `v` reads `t` only through
    // elements defined before and calls no procedure that is not pure.
    // `offset` is set to the element's position in array element order.
    bool element(ASR::stmt_t *s, int64_t *offset) {
        if (!ASR::is_a<ASR::Assignment_t>(*s)) return false;
        ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(s);
        if (a->m_overloaded != nullptr ||
                !ASR::is_a<ASR::ArrayItem_t>(*a->m_target) ||
                !reads_defined(a->m_value)) {
            return false;
        }
        if (calls_impure(a->m_value)) return false;
        int64_t position = 0;
        if (!known_element(*ASR::down_cast<ASR::ArrayItem_t>(a->m_target),
                position, false)) {
            return false;
        }
        if (offset) *offset = position;
        return true;
    }

    // The number of elements of the array, when it is a constant.
    bool extent(int64_t &n) {
        if (arr == nullptr) return false;
        n = 1;
        for (size_t d = 0; d < arr->n_dims; d++) {
            int64_t length = 0;
            if (!constant(arr->m_dims[d].m_length, length)) return false;
            n *= length;
        }
        return true;
    }

    static bool constant(ASR::expr_t *e, int64_t &v) {
        return e != nullptr
            && ASRUtils::extract_value(ASRUtils::expr_value(e), v);
    }

    // `lbound(t, d)` or `ubound(t, d)` of the array itself is its declared
    // bound in that dimension, whether or not that is a constant (`t(:)` of
    // an automatic array).
    bool is_own_bound(size_t d, ASR::expr_t *e, ASR::arrayboundType bound) {
        if (!ASR::is_a<ASR::ArrayBound_t>(*e)) return false;
        ASR::ArrayBound_t *b = ASR::down_cast<ASR::ArrayBound_t>(e);
        int64_t dim = 0;
        return b->m_bound == bound && ASR::is_a<ASR::Var_t>(*b->m_v)
            && ASR::down_cast<ASR::Var_t>(b->m_v)->m_v == sym
            && constant(b->m_dim, dim) && dim == (int64_t)d + 1;
    }

    bool is_lower_bound(size_t d, ASR::expr_t *e) {
        int64_t s = 0, v = 0;
        if (is_own_bound(d, e, ASR::arrayboundType::LBound)) return true;
        return constant(arr->m_dims[d].m_start, s) && constant(e, v)
            && v == s;
    }

    bool is_upper_bound(size_t d, ASR::expr_t *e) {
        int64_t s = 0, l = 0, v = 0;
        if (is_own_bound(d, e, ASR::arrayboundType::UBound)) return true;
        ASR::expr_t *length = ASRUtils::Max::get_clamped_length(
            arr->m_dims[d].m_length);
        if (length == nullptr) length = arr->m_dims[d].m_length;
        // A dummy that cannot change still has the value used on entry
        // when the automatic array's shape was established. The extent is
        // max(0, length), which a loop from 1 to `length` runs over.
        if (length && ASR::is_a<ASR::Var_t>(*length) &&
                ASR::is_a<ASR::Variable_t>(
                    *ASR::down_cast<ASR::Var_t>(length)->m_v) &&
                !ASRUtils::is_pointer(ASRUtils::symbol_type(
                    ASR::down_cast<ASR::Var_t>(length)->m_v)) &&
                ASR::down_cast<ASR::Variable_t>(
                    ASR::down_cast<ASR::Var_t>(length)->m_v)->m_intent
                    == ASR::intentType::In &&
                constant(arr->m_dims[d].m_start, s) && s == 1 &&
                PassUtils::same_expression(length, e)) {
            return true;
        }
        return constant(arr->m_dims[d].m_start, s)
            && constant(arr->m_dims[d].m_length, l) && constant(e, v)
            && v == s + l - 1;
    }

    static bool unit_step(ASR::expr_t *step) {
        int64_t v = 0;
        return step == nullptr || (ASRUtils::extract_value(
            ASRUtils::expr_value(step), v) && v == 1);
    }

    bool is_whole(ASR::expr_t *e) {
        if (ASR::is_a<ASR::Var_t>(*e)) {
            return ASR::down_cast<ASR::Var_t>(e)->m_v == sym;
        }
        if (arr == nullptr || !ASR::is_a<ASR::ArraySection_t>(*e)) {
            return false;
        }
        ASR::ArraySection_t *s = ASR::down_cast<ASR::ArraySection_t>(e);
        if (!ASR::is_a<ASR::Var_t>(*s->m_v) ||
                ASR::down_cast<ASR::Var_t>(s->m_v)->m_v != sym ||
                s->n_args != arr->n_dims) {
            return false;
        }
        for (size_t d = 0; d < s->n_args; d++) {
            const ASR::array_index_t &a = s->m_args[d];
            if (a.m_left == nullptr && a.m_step == nullptr &&
                    a.m_right != nullptr) {
                return false;
            }
            if ((a.m_left && !is_lower_bound(d, a.m_left)) ||
                    (a.m_right && !is_upper_bound(d, a.m_right)) ||
                    !unit_step(a.m_step)) {
                return false;
            }
        }
        return true;
    }

    // `t = v`, or `t(:, ...) = v` over all of `t`, where `v` does not
    // name `t`.
    bool defines_whole(ASR::stmt_t *s) {
        if (!ASR::is_a<ASR::Assignment_t>(*s)) return false;
        ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(s);
        return a->m_overloaded == nullptr && is_whole(a->m_target)
            && !access.expr(a->m_value);
    }

    // A perfect nest of DO loops, one per dimension, each running with
    // step 1 over the whole extent of its dimension, around one
    // assignment `t(i1, ..., ir) = v` that names each loop's variable as
    // the subscript of its dimension and whose `v` does not name `t`:
    //   do k = 1, m
    //     t(k) = ...
    //   end do
    bool defines_by_loops(ASR::DoLoop_t *outer) {
        if (arr == nullptr) return false;
        std::vector<ASR::DoLoop_t*> loops;
        ASR::stmt_t *s = &outer->base;
        while (ASR::is_a<ASR::DoLoop_t>(*s)) {
            ASR::DoLoop_t *dl = ASR::down_cast<ASR::DoLoop_t>(s);
            if (dl->n_body != 1 || dl->n_orelse != 0 ||
                    dl->m_head.m_v == nullptr ||
                    !ASR::is_a<ASR::Var_t>(*dl->m_head.m_v) ||
                    access.head(dl->m_head) ||
                    !unit_step(dl->m_head.m_increment)) {
                return false;
            }
            loops.push_back(dl);
            s = dl->m_body[0];
        }
        if (!ASR::is_a<ASR::Assignment_t>(*s)) return false;
        ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(s);
        if (a->m_overloaded != nullptr || access.expr(a->m_value) ||
                !ASR::is_a<ASR::ArrayItem_t>(*a->m_target)) {
            return false;
        }
        ASR::ArrayItem_t *item = ASR::down_cast<ASR::ArrayItem_t>(
            a->m_target);
        if (!ASR::is_a<ASR::Var_t>(*item->m_v) ||
                ASR::down_cast<ASR::Var_t>(item->m_v)->m_v != sym ||
                item->n_args != arr->n_dims ||
                loops.size() != arr->n_dims) {
            return false;
        }
        std::vector<bool> covered(loops.size(), false);
        for (size_t d = 0; d < item->n_args; d++) {
            const ASR::array_index_t &idx = item->m_args[d];
            if (idx.m_left || idx.m_step || idx.m_right == nullptr ||
                    !ASR::is_a<ASR::Var_t>(*idx.m_right)) {
                return false;
            }
            ASR::symbol_t *iv = ASR::down_cast<ASR::Var_t>(
                idx.m_right)->m_v;
            bool matched = false;
            for (size_t l = 0; l < loops.size(); l++) {
                ASR::do_loop_head_t &h = loops[l]->m_head;
                if (ASR::down_cast<ASR::Var_t>(h.m_v)->m_v != iv) continue;
                if (covered[l] || !is_lower_bound(d, h.m_start) ||
                        !is_upper_bound(d, h.m_end)) {
                    return false;
                }
                covered[l] = true;
                matched = true;
                break;
            }
            if (!matched) return false;
        }
        return true;
    }

    // A list of statements nested in one of the run: a path that leaves it
    // early may go on past the statement that holds it without having
    // defined the array (`exit` of a BLOCK construct).
    ParallelFlow nested(ASR::stmt_t **body, size_t n_body) {
        // The list is read on its own; what the run around it knows is
        // taken up again after it.
        std::map<ASR::symbol_t*, int64_t> outer_counters;
        std::set<int64_t> outer_elements;
        std::set<ASR::symbol_t*> outer_components;
        std::swap(outer_counters, counters);
        std::swap(outer_elements, elements);
        std::swap(outer_components, components);
        bool escaped = false;
        ParallelFlow f = run(body, n_body, escaped);
        std::swap(outer_counters, counters);
        std::swap(outer_elements, elements);
        std::swap(outer_components, components);
        return escaped && f == ParallelFlow::Defined
            ? ParallelFlow::Untouched : f;
    }

    // Whether a loop whose heads are `heads` has the scalar as its index
    // and evaluates nothing else that names it: the loop defines it before
    // its body runs, even when it runs no iteration (Fortran 2018,
    // 11.1.7.4.1), and the body cannot define it again.
    bool defines_index(const ASR::do_loop_head_t *heads, size_t n_heads) {
        if (arr != nullptr) return false;
        bool index = false;
        for (size_t i = 0; i < n_heads; i++) {
            const ASR::do_loop_head_t &h = heads[i];
            if (h.m_v && ASR::is_a<ASR::Var_t>(*h.m_v)
                    && ASR::down_cast<ASR::Var_t>(h.m_v)->m_v == sym) {
                index = true;
            } else if (access.expr(h.m_v)) {
                return false;
            }
            if (access.expr(h.m_start) || access.expr(h.m_end)
                    || access.expr(h.m_increment)) {
                return false;
            }
        }
        return index;
    }

    // Whether one of `vars` is the variable itself. A loop whose LOCAL
    // (or private) variables include it has a variable of its own of that
    // name, and neither reads nor defines this one.
    bool is_variable_of(ASR::expr_t **vars, size_t n_vars) {
        for (size_t i = 0; i < n_vars; i++) {
            if (ASR::is_a<ASR::Var_t>(*vars[i])
                    && ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(vars[i])->m_v) == sym) {
                return true;
            }
        }
        return false;
    }

    // A loop may run no iteration, so what its body defines is not
    // defined after it; what matters is only whether the body reads.
    ParallelFlow loop(bool head_names, ASR::stmt_t **body, size_t n_body,
            ASR::stmt_t **orelse, size_t n_orelse) {
        if (head_names || nested(body, n_body) == ParallelFlow::Read
                || nested(orelse, n_orelse) == ParallelFlow::Read) {
            return ParallelFlow::Read;
        }
        return ParallelFlow::Untouched;
    }

    ParallelFlow stmt(ASR::stmt_t *s) {
        switch (s->type) {
            case ASR::stmtType::Exit:
            case ASR::stmtType::Cycle:
            case ASR::stmtType::Return:
            case ASR::stmtType::GoTo: {
                // No path goes on past it; `run` notes where it goes.
                return ParallelFlow::Defined;
            }
            case ASR::stmtType::Stop:
            case ASR::stmtType::ErrorStop: {
                // Nothing runs after it that could read the array.
                return access.stmt(s) ? ParallelFlow::Read
                    : ParallelFlow::Defined;
            }
            default: break;
        }
        if (!access.stmt(s)) return ParallelFlow::Untouched;
        switch (s->type) {
            case ASR::stmtType::Assignment: {
                if (defines_whole(s)) return ParallelFlow::Defined;
                if (structure) return component(s);
                int64_t offset = 0, n = 0;
                if (!element(s, &offset)) return ParallelFlow::Read;
                elements.insert(offset);
                return extent(n) && (int64_t)elements.size() == n
                    ? ParallelFlow::Defined : ParallelFlow::Untouched;
            }
            case ASR::stmtType::If: {
                ASR::If_t *x = ASR::down_cast<ASR::If_t>(s);
                if (access.expr(x->m_test)) return ParallelFlow::Read;
                ParallelFlow a = nested(x->m_body, x->n_body);
                ParallelFlow b = nested(x->m_orelse, x->n_orelse);
                if (a == ParallelFlow::Read || b == ParallelFlow::Read) {
                    return ParallelFlow::Read;
                }
                if (a == ParallelFlow::Defined && b == ParallelFlow::Defined) {
                    return ParallelFlow::Defined;
                }
                return ParallelFlow::Untouched;
            }
            case ASR::stmtType::BlockCall: {
                ASR::symbol_t *b = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::BlockCall_t>(s)->m_m);
                if (!ASR::is_a<ASR::Block_t>(*b)) return ParallelFlow::Read;
                ASR::Block_t *blk = ASR::down_cast<ASR::Block_t>(b);
                if (access.declarations(blk->m_symtab)) {
                    return ParallelFlow::Read;
                }
                return nested(blk->m_body, blk->n_body);
            }
            case ASR::stmtType::AssociateBlockCall: {
                // The selectors are bound by the leading statements of
                // the body, which `access` reads like any other: one that
                // names the array is taken to read it.
                ASR::symbol_t *b = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::AssociateBlockCall_t>(s)->m_m);
                if (!ASR::is_a<ASR::AssociateBlock_t>(*b)) {
                    return ParallelFlow::Read;
                }
                ASR::AssociateBlock_t *ab =
                    ASR::down_cast<ASR::AssociateBlock_t>(b);
                if (access.declarations(ab->m_symtab)) {
                    return ParallelFlow::Read;
                }
                return nested(ab->m_body, ab->n_body);
            }
            case ASR::stmtType::DoLoop: {
                ASR::DoLoop_t *x = ASR::down_cast<ASR::DoLoop_t>(s);
                if (defines_by_loops(x) || defines_index(&x->m_head, 1)) {
                    return ParallelFlow::Defined;
                }
                return loop(access.head(x->m_head), x->m_body, x->n_body,
                    x->m_orelse, x->n_orelse);
            }
            case ASR::stmtType::WhileLoop: {
                ASR::WhileLoop_t *x = ASR::down_cast<ASR::WhileLoop_t>(s);
                return loop(access.expr(x->m_test), x->m_body, x->n_body,
                    x->m_orelse, x->n_orelse);
            }
            case ASR::stmtType::DoConcurrentLoop: {
                ASR::DoConcurrentLoop_t *x =
                    ASR::down_cast<ASR::DoConcurrentLoop_t>(s);
                if (is_variable_of(x->m_local, x->n_local)) {
                    return ParallelFlow::Untouched;
                }
                bool clauses_name = false;
                for (size_t i = 0; i < x->n_shared; i++) {
                    clauses_name = clauses_name || access.expr(x->m_shared[i]);
                }
                for (size_t i = 0; i < x->n_local; i++) {
                    clauses_name = clauses_name || access.expr(x->m_local[i]);
                }
                for (size_t i = 0; i < x->n_reduction; i++) {
                    clauses_name = clauses_name
                        || access.expr(x->m_reduction[i].m_arg);
                }
                if (!clauses_name && defines_index(x->m_head, x->n_head)) {
                    return ParallelFlow::Defined;
                }
                bool head_names = clauses_name;
                for (size_t i = 0; i < x->n_head; i++) {
                    head_names = head_names || access.head(x->m_head[i]);
                }
                return loop(head_names, x->m_body, x->n_body, nullptr, 0);
            }
            case ASR::stmtType::OMPRegion: {
                ASR::OMPRegion_t *x = ASR::down_cast<ASR::OMPRegion_t>(s);
                for (size_t i = 0; i < x->n_clauses; i++) {
                    if (ASR::is_a<ASR::OMPPrivate_t>(*x->m_clauses[i])) {
                        ASR::OMPPrivate_t *p = ASR::down_cast<ASR::OMPPrivate_t>(
                            x->m_clauses[i]);
                        if (is_variable_of(p->m_vars, p->n_vars)) {
                            return ParallelFlow::Untouched;
                        }
                    }
                }
                bool head_names = false;
                for (size_t i = 0; i < x->n_clauses; i++) {
                    head_names = head_names || access.clause(x->m_clauses[i]);
                }
                return loop(head_names, x->m_body, x->n_body, nullptr, 0);
            }
            default: return ParallelFlow::Read;
        }
    }
};

// One step of the way from a procedure's statements down to a statement
// nested in them: the statement list that holds the next step, the
// position in it, whether running that list again is possible (it is a
// loop body), and the condition of a `do while` evaluated before it runs
// again.
struct ParallelStmtPathStep {
    ASR::stmt_t **body;
    size_t n_body;
    size_t index;
    bool repeats;
    ASR::expr_t *test;
};

bool find_stmt_path(ASR::stmt_t **body, size_t n_body, bool repeats,
        ASR::expr_t *test, const ASR::stmt_t *target,
        std::vector<ParallelStmtPathStep> &path) {
    for (size_t i = 0; i < n_body; i++) {
        ASR::stmt_t *s = body[i];
        path.push_back({body, n_body, i, repeats, test});
        if (s == target) return true;
        bool found = false;
        switch (s->type) {
            case ASR::stmtType::If: {
                ASR::If_t *x = ASR::down_cast<ASR::If_t>(s);
                found = find_stmt_path(x->m_body, x->n_body, false, nullptr,
                        target, path)
                    || find_stmt_path(x->m_orelse, x->n_orelse, false,
                        nullptr, target, path);
                break;
            }
            case ASR::stmtType::DoLoop: {
                ASR::DoLoop_t *x = ASR::down_cast<ASR::DoLoop_t>(s);
                found = find_stmt_path(x->m_body, x->n_body, true, nullptr,
                    target, path);
                break;
            }
            case ASR::stmtType::WhileLoop: {
                ASR::WhileLoop_t *x = ASR::down_cast<ASR::WhileLoop_t>(s);
                found = find_stmt_path(x->m_body, x->n_body, true, x->m_test,
                    target, path);
                break;
            }
            case ASR::stmtType::DoConcurrentLoop: {
                ASR::DoConcurrentLoop_t *x =
                    ASR::down_cast<ASR::DoConcurrentLoop_t>(s);
                found = find_stmt_path(x->m_body, x->n_body, true, nullptr,
                    target, path);
                break;
            }
            case ASR::stmtType::OMPRegion: {
                ASR::OMPRegion_t *x = ASR::down_cast<ASR::OMPRegion_t>(s);
                found = find_stmt_path(x->m_body, x->n_body, true, nullptr,
                    target, path);
                break;
            }
            case ASR::stmtType::BlockCall: {
                ASR::symbol_t *b = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::BlockCall_t>(s)->m_m);
                if (ASR::is_a<ASR::Block_t>(*b)) {
                    ASR::Block_t *blk = ASR::down_cast<ASR::Block_t>(b);
                    found = find_stmt_path(blk->m_body, blk->n_body, false,
                        nullptr, target, path);
                }
                break;
            }
            case ASR::stmtType::AssociateBlockCall: {
                ASR::symbol_t *b = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::AssociateBlockCall_t>(s)->m_m);
                if (ASR::is_a<ASR::AssociateBlock_t>(*b)) {
                    ASR::AssociateBlock_t *ab =
                        ASR::down_cast<ASR::AssociateBlock_t>(b);
                    found = find_stmt_path(ab->m_body, ab->n_body, false,
                        nullptr, target, path);
                }
                break;
            }
            case ASR::stmtType::Select: {
                // As the branches of an IF: once a case has run, the
                // statements after the construct do. A case that falls
                // through runs the next one too, which this does not
                // follow.
                ASR::Select_t *x = ASR::down_cast<ASR::Select_t>(s);
                if (x->m_enable_fall_through) break;
                for (size_t c = 0; c < x->n_body && !found; c++) {
                    ASR::case_stmt_t *cs = x->m_body[c];
                    if (ASR::is_a<ASR::CaseStmt_t>(*cs)) {
                        ASR::CaseStmt_t *k = ASR::down_cast<ASR::CaseStmt_t>(
                            cs);
                        if (k->m_fall_through) continue;
                        found = find_stmt_path(k->m_body, k->n_body, false,
                            nullptr, target, path);
                    } else {
                        ASR::CaseStmt_Range_t *k =
                            ASR::down_cast<ASR::CaseStmt_Range_t>(cs);
                        found = find_stmt_path(k->m_body, k->n_body, false,
                            nullptr, target, path);
                    }
                }
                found = found || find_stmt_path(x->m_default, x->n_default,
                    false, nullptr, target, path);
                break;
            }
            default: break;
        }
        if (found) return true;
        path.pop_back();
    }
    return false;
}

// Whether a statement run after `region` may read the value `sym` held
// when the region ended. `path` leads from the procedure's statements to
// the region. The rest of each enclosing list runs after the region, and
// all of an enclosing loop body may run again, after the condition of a
// `do while` is evaluated again; past the outermost list the procedure
// returns, and a local the procedure does not save is gone. Once every
// path past the rest of a list defines the array, the lists around it see
// only that definition -- unless a jump out of a list on the way, which
// may land past any of the lists around it, skips that definition.
bool read_after_region(ParallelFlowReader &reader,
        const std::vector<ParallelStmtPathStep> &path) {
    bool escaped = false;
    for (size_t p = path.size(); p-- > 0;) {
        const ParallelStmtPathStep &step = path[p];
        ParallelFlow after = reader.run(step.body + step.index + 1,
            step.n_body - step.index - 1, escaped);
        if (after == ParallelFlow::Read) return true;
        bool defined = after == ParallelFlow::Defined && !escaped;
        if (step.repeats) {
            if (!defined && reader.access.expr(step.test)) return true;
            bool again_escaped = false;
            if (reader.run(step.body, step.n_body, again_escaped)
                    == ParallelFlow::Read) {
                return true;
            }
        }
        if (defined) return false;
    }
    return false;
}

// What reading the statements that run after a region needs to know of
// the procedure (or main program) that holds it, found once per region.
struct ParallelAfterRegion {
    SymbolTable *proc_scope = nullptr;
    // The way from the procedure's statements to the region.
    std::vector<ParallelStmtPathStep> path;
    // What the procedures contained in this one name, which they reach by
    // host association.
    std::set<ASR::symbol_t*> host_associated;
    // What an EQUIVALENCE makes a pointer point into (GetPointer): the
    // other variable then reads and writes its storage, which
    // access_paths.h does not take it to.
    std::set<ASR::symbol_t*> equivalenced;
    PointerTargets pointers;
    std::map<ASR::Function_t*, bool> outside;

    // False when the reading does not apply: no procedure holds the
    // region, or a jump may enter a statement list in its middle.
    bool init(SymbolTable *scope, const ASR::OMPRegion_t &region) {
        // The procedure, or main program, the loop is in.
        proc_scope = scope;
        while (proc_scope && proc_scope->asr_owner &&
                ASR::is_a<ASR::symbol_t>(*proc_scope->asr_owner)) {
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
                proc_scope->asr_owner);
            if (!ASR::is_a<ASR::Block_t>(*owner) &&
                    !ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
                break;
            }
            proc_scope = proc_scope->parent;
        }
        if (proc_scope == nullptr || proc_scope->asr_owner == nullptr ||
                !ASR::is_a<ASR::symbol_t>(*proc_scope->asr_owner)) {
            return false;
        }
        ASR::symbol_t *proc = ASR::down_cast<ASR::symbol_t>(
            proc_scope->asr_owner);
        ASR::stmt_t **proc_body = nullptr;
        size_t proc_n_body = 0;
        if (ASR::is_a<ASR::Program_t>(*proc)) {
            proc_body = ASR::down_cast<ASR::Program_t>(proc)->m_body;
            proc_n_body = ASR::down_cast<ASR::Program_t>(proc)->n_body;
        } else if (ASR::is_a<ASR::Function_t>(*proc)) {
            proc_body = ASR::down_cast<ASR::Function_t>(proc)->m_body;
            proc_n_body = ASR::down_cast<ASR::Function_t>(proc)->n_body;
        } else {
            return false;
        }
        {
            ParallelJumpFinder jumps;
            for (size_t i = 0; i < proc_n_body; i++) {
                jumps.visit_stmt(*proc_body[i]);
            }
            if (jumps.found) return false;
        }
        if (!find_stmt_path(proc_body, proc_n_body, false, nullptr,
                &region.base, path)) {
            return false;
        }
        {
            VarSymbolCollector c(host_associated);
            std::function<void(SymbolTable*)> scan_contained =
                [&](SymbolTable *st) {
                for (auto &item : st->get_scope()) {
                    if (ASR::is_a<ASR::Function_t>(*item.second)) {
                        c.visit_symbol(*item.second);
                    } else if (ASR::is_a<ASR::Block_t>(*item.second)) {
                        scan_contained(ASR::down_cast<ASR::Block_t>(
                            item.second)->m_symtab);
                    }
                }
            };
            scan_contained(proc_scope);
        }
        {
            PointerCollector c(pointers);
            for (size_t i = 0; i < proc_n_body; i++) {
                c.visit_stmt(*proc_body[i]);
            }
        }
        {
            struct Equivalenced
                    : public ASRUtils::BlockBodyWalkVisitor<Equivalenced> {
                std::set<ASR::symbol_t*> &found;
                explicit Equivalenced(std::set<ASR::symbol_t*> &found_)
                    : found(found_) {}
                void visit_GetPointer(const ASR::GetPointer_t &x) {
                    VarSymbolCollector c(found);
                    c.visit_expr(*x.m_arg);
                }
            } c(equivalenced);
            for (size_t i = 0; i < proc_n_body; i++) {
                c.visit_stmt(*proc_body[i]);
            }
        }
        return true;
    }

    // Whether the reading can follow every access to `sym`: a local,
    // non-saved variable declared outside the loop (in one of
    // `outer_scopes`) that no pointer or other procedure can reach, and
    // that is not an associate name.
    bool followed(ASR::symbol_t *sym,
            const std::set<SymbolTable*> &outer_scopes) const {
        if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        if (!outer_scopes.count(v->m_parent_symtab) ||
                v->m_parent_symtab->asr_owner == nullptr ||
                !ASR::is_a<ASR::symbol_t>(*v->m_parent_symtab->asr_owner)) {
            return false;
        }
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
            v->m_parent_symtab->asr_owner);
        if (ASR::is_a<ASR::AssociateBlock_t>(*owner)) return false;
        return v->m_intent == ASR::intentType::Local
            && v->m_storage == ASR::storage_typeType::Default
            && !v->m_symbolic_value && !v->m_value
            && !v->m_is_volatile && !v->m_is_asynchronous
            && !v->m_common_block && v->n_codims == 0
            && !reachable_elsewhere(sym, proc_scope)
            && !host_associated.count(sym);
    }

    // The scopes from that of the region out to the procedure's.
    std::set<SymbolTable*> outer_scopes(SymbolTable *scope) const {
        std::set<SymbolTable*> scopes;
        for (SymbolTable *s = scope; s; s = s->parent) {
            scopes.insert(s);
            if (s == proc_scope) break;
        }
        return scopes;
    }

    // Whether the reading can follow every access to the scalar `sym`
    // (`followed`) and what defining it does: it is not of a type whose
    // assignment finalizes, and so reads, the old value, and no EQUIVALENCE
    // and no ASSOCIATE around the loop names it.
    bool scalar_followed(ASR::symbol_t *sym,
            const std::set<SymbolTable*> &outer_scopes,
            const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
        if (!followed(sym, outer_scopes) || equivalenced.count(sym)) {
            return false;
        }
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        if (ASRUtils::is_array(v->m_type)
                || ASRUtils::is_class_type(v->m_type)) {
            return false;
        }
        if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(v->m_type))
                && (v->m_type_declaration == nullptr
                    || ASRUtils::struct_needs_finalization(
                        v->m_type_declaration))) {
            return false;
        }
        ParallelArrayAccess access(sym, proc_scope, pointers, outside);
        return !parallel_associates_access(access, sym, enclosing_assoc_map);
    }
};

} // namespace

std::set<ASR::symbol_t*> parallel_enclosing_loop_indices(
        const ASR::OMPRegion_t &region, SymbolTable *scope) {
    std::set<ASR::symbol_t*> indices;
    ASR::symbol_t *proc = parallel_procedure_of(scope);
    if (proc == nullptr) return indices;
    ASR::stmt_t **body;
    size_t n_body;
    if (ASR::is_a<ASR::Program_t>(*proc)) {
        body = ASR::down_cast<ASR::Program_t>(proc)->m_body;
        n_body = ASR::down_cast<ASR::Program_t>(proc)->n_body;
    } else {
        body = ASR::down_cast<ASR::Function_t>(proc)->m_body;
        n_body = ASR::down_cast<ASR::Function_t>(proc)->n_body;
    }
    std::vector<ParallelStmtPathStep> path;
    if (!find_stmt_path(body, n_body, false, nullptr, &region.base, path)) {
        return indices;
    }
    auto add = [&](ASR::expr_t *v) {
        if (v && ASR::is_a<ASR::Var_t>(*v)) {
            indices.insert(ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(v)->m_v));
        }
    };
    // Every step but the last, which is the region, is a statement around
    // it.
    for (size_t p = 0; p + 1 < path.size(); p++) {
        ASR::stmt_t *s = path[p].body[path[p].index];
        if (ASR::is_a<ASR::DoLoop_t>(*s)) {
            add(ASR::down_cast<ASR::DoLoop_t>(s)->m_head.m_v);
        } else if (ASR::is_a<ASR::DoConcurrentLoop_t>(*s)) {
            ASR::DoConcurrentLoop_t *x =
                ASR::down_cast<ASR::DoConcurrentLoop_t>(s);
            for (size_t i = 0; i < x->n_head; i++) add(x->m_head[i].m_v);
        }
    }
    return indices;
}

bool parallel_named_by_associates(ASR::symbol_t *sym, SymbolTable *scope,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    sym = ASRUtils::symbol_get_past_external(sym);
    if (enclosing_assoc_map.empty()) return false;
    ASR::symbol_t *proc = parallel_procedure_of(scope);
    if (proc == nullptr) return true;
    // What each pointer of the procedure is associated with, which an
    // associate name may be.
    PointerTargets pointers;
    {
        PointerCollector c(pointers);
        ASR::stmt_t **body;
        size_t n_body;
        if (ASR::is_a<ASR::Program_t>(*proc)) {
            body = ASR::down_cast<ASR::Program_t>(proc)->m_body;
            n_body = ASR::down_cast<ASR::Program_t>(proc)->n_body;
        } else {
            body = ASR::down_cast<ASR::Function_t>(proc)->m_body;
            n_body = ASR::down_cast<ASR::Function_t>(proc)->n_body;
        }
        for (size_t i = 0; i < n_body; i++) c.visit_stmt(*body[i]);
    }
    std::map<ASR::Function_t*, bool> outside;
    ParallelArrayAccess access(sym, ASRUtils::symbol_symtab(proc), pointers,
        outside);
    return parallel_associates_access(access, sym, enclosing_assoc_map);
}

namespace {

// The definitions the statements of a loop body make of arrays
// (parallel_stmt_definitions): for each array, the designators a statement
// may define (`a(i)`, `c(:, i)`, `b(i)%x`, or the whole `a`), and the
// arrays a statement may define as the first element of a sequence an
// array dummy argument is associated with, whose extent the call does not
// show (`other`), or in a way no store back follows (`untracked`: a
// pointer association, an allocation). `scalars` are the other variables
// the statements may define, the indices of their loops among them.
class ParallelArrayDefinitions
        : public ParallelStmtWalkVisitor<ParallelArrayDefinitions> {
public:
    std::map<ASR::symbol_t*, std::vector<ASR::expr_t*>> designators;
    std::set<ASR::symbol_t*> other;
    std::set<ASR::symbol_t*> untracked;
    std::set<ASR::symbol_t*> scalars;

    void visit_stmt(const ASR::stmt_t &x) {
        parallel_stmt_definitions(x, [&](const ParallelDefinitionSite &d) {
            if (d.how == ParallelDefinition::Untracked) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                    d.variable);
                if (ASRUtils::is_array(ASRUtils::symbol_type(sym))) {
                    untracked.insert(sym);
                } else {
                    scalars.insert(sym);
                }
                return;
            }
            add(d.designator, d.sequence);
        });
        ASRUtils::BlockBodyWalkVisitor<ParallelArrayDefinitions>
            ::visit_stmt(x);
    }

private:
    // The variable a designator is a part of, if it is one.
    static ASR::symbol_t *variable_of(ASR::expr_t *e) {
        ASR::symbol_t *v = parallel_designator_root(e);
        return v && ASR::is_a<ASR::Variable_t>(
            *ASRUtils::symbol_get_past_external(v)) ? v : nullptr;
    }

    // `sequence`: an element may stand for the sequence of elements that
    // starts with it.
    void add(ASR::expr_t *designator, bool sequence) {
        ASR::symbol_t *sym = variable_of(designator);
        if (sym == nullptr) return;
        if (!ASRUtils::is_array(ASRUtils::symbol_type(sym))) {
            scalars.insert(ASRUtils::symbol_get_past_external(sym));
            return;
        }
        while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*designator)) {
            designator = ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                designator)->m_arg;
        }
        if (sequence && ASR::is_a<ASR::ArrayItem_t>(*designator)) {
            other.insert(sym);
            return;
        }
        designators[sym].push_back(designator);
    }
};

// Whether `e` has the same value in every iteration of a loop that may
// change `variant`: built from integer constants and from scalar variables
// not in `variant` by integer addition, subtraction and multiplication.
bool parallel_loop_invariant(ASR::expr_t *e,
        const std::set<ASR::symbol_t*> &variant) {
    int64_t v = 0;
    if (ASRUtils::extract_value(ASRUtils::expr_value(e), v)) return true;
    switch (e->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            return ASR::is_a<ASR::Variable_t>(*s) && !variant.count(s)
                && ASR::is_a<ASR::Integer_t>(*ASRUtils::symbol_type(s));
        }
        case ASR::exprType::Cast: {
            ASR::Cast_t *c = ASR::down_cast<ASR::Cast_t>(e);
            return c->m_kind == ASR::cast_kindType::IntegerToInteger
                && parallel_loop_invariant(c->m_arg, variant);
        }
        case ASR::exprType::IntegerUnaryMinus:
            return parallel_loop_invariant(
                ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg, variant);
        case ASR::exprType::IntegerBinOp: {
            ASR::IntegerBinOp_t *b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
            return (b->m_op == ASR::binopType::Add
                    || b->m_op == ASR::binopType::Sub
                    || b->m_op == ASR::binopType::Mul)
                && parallel_loop_invariant(b->m_left, variant)
                && parallel_loop_invariant(b->m_right, variant);
        }
        default: return false;
    }
}

// Whether the subscript `e` is the index `index` plus an offset that is
// the same in every iteration: `i`, `i + k`, `k + i`, `i - k`.
bool parallel_index_plus_offset(ASR::expr_t *e, ASR::symbol_t *index,
        const std::set<ASR::symbol_t*> &variant) {
    auto is_index = [&](ASR::expr_t *x) {
        while (ASR::is_a<ASR::Cast_t>(*x) && ASR::down_cast<ASR::Cast_t>(
                x)->m_kind == ASR::cast_kindType::IntegerToInteger) {
            x = ASR::down_cast<ASR::Cast_t>(x)->m_arg;
        }
        return ASR::is_a<ASR::Var_t>(*x) && ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(x)->m_v) == index;
    };
    while (ASR::is_a<ASR::Cast_t>(*e) && ASR::down_cast<ASR::Cast_t>(
            e)->m_kind == ASR::cast_kindType::IntegerToInteger) {
        e = ASR::down_cast<ASR::Cast_t>(e)->m_arg;
    }
    if (is_index(e)) return true;
    if (!ASR::is_a<ASR::IntegerBinOp_t>(*e)) return false;
    ASR::IntegerBinOp_t *b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
    if (b->m_op == ASR::binopType::Add) {
        return (is_index(b->m_left)
                && parallel_loop_invariant(b->m_right, variant))
            || (is_index(b->m_right)
                && parallel_loop_invariant(b->m_left, variant));
    }
    return b->m_op == ASR::binopType::Sub && is_index(b->m_left)
        && parallel_loop_invariant(b->m_right, variant);
}

} // namespace



namespace {

// The subscripts applied to the array `sym` itself in the designator `d`
// of a part of it (`a(i)`, `c(:, i)`, `b(i)%x`), or nullptr for the whole
// array or another shape.
ASR::array_index_t *parallel_array_subscripts(ASR::expr_t *d,
        ASR::symbol_t *sym, size_t &n) {
    while (true) {
        ASR::expr_t *base;
        ASR::array_index_t *args = nullptr;
        size_t n_args = 0;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*d)) {
            d = ASR::down_cast<ASR::ArrayPhysicalCast_t>(d)->m_arg;
            continue;
        } else if (ASR::is_a<ASR::ArrayItem_t>(*d)) {
            ASR::ArrayItem_t *x = ASR::down_cast<ASR::ArrayItem_t>(d);
            base = x->m_v;
            args = x->m_args;
            n_args = x->n_args;
        } else if (ASR::is_a<ASR::ArraySection_t>(*d)) {
            ASR::ArraySection_t *x = ASR::down_cast<ASR::ArraySection_t>(d);
            base = x->m_v;
            args = x->m_args;
            n_args = x->n_args;
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*d)) {
            d = ASR::down_cast<ASR::StructInstanceMember_t>(d)->m_v;
            continue;
        } else {
            return nullptr;
        }
        while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*base)) {
            base = ASR::down_cast<ASR::ArrayPhysicalCast_t>(base)->m_arg;
        }
        if (ASR::is_a<ASR::Var_t>(*base)
                && ASR::down_cast<ASR::Var_t>(base)->m_v == sym) {
            n = n_args;
            return args;
        }
        d = base;
    }
}

} // namespace

// An array of unspecified locality is *distinct* in a loop nest when two
// iterations never define the same element of it, which the subscripts of
// its definitions show: each definition is of an element or a section of
// the array (or of a part of one) that has, for each index of the nest, a
// subscript that is that index plus an offset no iteration changes (`i`,
// `i + k`, `k + i`, `i - k`), and every definition has the same such
// subscript in the same dimension for each index. Two iterations differ in
// some index, and so in the subscript of its dimension. Anything else is
// not distinct: the whole array, a subscript that is not of that form or
// that differs between definitions, an element passed to a procedure that
// may define the sequence of elements it starts, or a definition of
// another kind (ParallelArrayDefinitions::other).
bool parallel_distinct_definitions(ASR::symbol_t *sym,
        const std::vector<ASR::expr_t*> &designators,
        const std::vector<ASR::symbol_t*> &indices,
        const std::set<ASR::symbol_t*> &variant) {
    if (indices.empty() || designators.empty()) return false;
    std::vector<std::pair<size_t, ASR::expr_t*>> first;
    for (ASR::expr_t *d : designators) {
        size_t n = 0;
        ASR::array_index_t *args = parallel_array_subscripts(d, sym, n);
        if (args == nullptr) return false;
        std::vector<std::pair<size_t, ASR::expr_t*>> subscripts;
        for (ASR::symbol_t *index : indices) {
            bool found = false;
            for (size_t k = 0; k < n && !found; k++) {
                const ASR::array_index_t &a = args[k];
                if (a.m_left == nullptr && a.m_step == nullptr
                        && a.m_right != nullptr
                        && parallel_index_plus_offset(a.m_right, index,
                            variant)) {
                    subscripts.push_back({k, a.m_right});
                    found = true;
                }
            }
            if (!found) return false;
        }
        if (first.empty()) {
            first = subscripts;
            continue;
        }
        for (size_t j = 0; j < subscripts.size(); j++) {
            if (subscripts[j].first != first[j].first
                    || !PassUtils::same_expression(subscripts[j].second,
                        first[j].second)) {
                return false;
            }
        }
    }
    return true;
}

// The class of an array of unspecified locality that the body of a
// parallel loop may define (parallel_locality.h), first match wins:
//
//   distinct                Shared        (parallel_distinct_definitions)
//   not live and first      Private
//   not live                FirstPrivate
//   otherwise               Shared
//
// *first*: every iteration that accesses the array defines all of it
// before it references it -- by an assignment to the whole array, by a
// nest of DO loops over its full declared extent, or by assignments to
// each of its elements in turn, as the lowering of an array constructor
// fills its temporary:
//
//   do concurrent (j = 1:n)
//     do k = 1, m
//       t(k) = x(j) + k
//     end do
//     g(:, j) = t(m:1:-1)
//   end do
//
// Such an array is a temporary of the iteration, as if the source had
// declared it in a BLOCK around the body. One an iteration defines only in
// part, or references before it defines it (`w(1) = i; a(i) = w(m)`), is a
// temporary too: Fortran 2018, 11.1.7.5 lets an iteration reference only
// what it defined itself or what no other iteration defines, so a copy of
// its own for each thread that starts with the value on entry serves every
// iteration. One array every thread writes would be a race.
//
// *live*: a statement that can run after the loop, however a jump gets
// there, may read the array before something defines all of it again, or
// the reading cannot tell: it is not a local, non-saved variable that no
// pointer and no other procedure can reach (access_paths.h), that no clause
// of the loop, no head of its nest and no ASSOCIATE around it names, and
// that no contained procedure names -- a dummy argument, a module or saved
// array, or one with the `target` attribute. The value the iterations
// leave in a live array that is not distinct is what the program reads
// afterwards, so it stays shared (`a(idx(i)) = ...`).
//
// Only a plain array (not allocatable, not a pointer) gets a class other
// than Shared.
std::map<ASR::symbol_t*, ParallelClass> parallel_array_classes(
        SymbolTable *scope, const ASR::OMPRegion_t &region,
        const ParallelLoopNest &work,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    std::map<ASR::symbol_t*, ParallelClass> classes;
    ParallelArrayDefinitions defs;
    for (size_t i = 0; i < work.n_body; i++) defs.visit_stmt(*work.body[i]);
    std::set<ASR::symbol_t*> defined;
    for (auto &d : defs.designators) defined.insert(d.first);
    for (ASR::symbol_t *sym : defs.other) defined.insert(sym);
    if (defined.empty()) return classes;

    std::vector<ASR::symbol_t*> indices;
    std::set<ASR::symbol_t*> variant = defs.scalars;
    for (size_t d = 0; d < work.n_heads(); d++) {
        ASR::expr_t *v = work.head(d).m_v;
        if (v == nullptr || !ASR::is_a<ASR::Var_t>(*v)) return classes;
        indices.push_back(ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(v)->m_v));
        variant.insert(indices.back());
    }

    ParallelAfterRegion after;
    if (!after.init(scope, region)) return classes;
    // The scopes from the loop's own out to the procedure's: a variable
    // declared in one of them is declared outside the loop.
    std::set<SymbolTable*> outer_scopes = after.outer_scopes(scope);

    for (ASR::symbol_t *sym : defined) {
        // One a statement defines in a way no copy follows stays shared.
        if (defs.untracked.count(ASRUtils::symbol_get_past_external(sym))) {
            continue;
        }
        if (!defs.other.count(sym) && parallel_distinct_definitions(sym,
                defs.designators[sym], indices, variant)) {
            continue;
        }
        if (!after.followed(sym, outer_scopes)) continue;
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        if (!ASR::is_a<ASR::Array_t>(*v->m_type)) continue;
        ParallelArrayAccess access(sym, after.proc_scope, after.pointers,
            after.outside);
        bool named_outside_body = false;
        for (size_t d = 0; d < work.n_heads(); d++) {
            named_outside_body = named_outside_body
                || access.head(work.head(d));
        }
        for (size_t i = 0; i < region.n_clauses; i++) {
            named_outside_body = named_outside_body
                || access.clause(region.m_clauses[i]);
        }
        named_outside_body = named_outside_body
            || parallel_associates_access(access, sym, enclosing_assoc_map);
        if (named_outside_body) continue;

        ParallelFlowReader reader(sym, access, after.host_associated);
        if (read_after_region(reader, after.path)) continue;
        bool escaped = false;
        classes[sym] = reader.run(work.body, work.n_body, escaped)
                == ParallelFlow::Read
            ? ParallelClass::FirstPrivate : ParallelClass::Private;
    }
    return classes;
}

// A scalar of unspecified locality that a DO CONCURRENT loop assigns has
// the value one iteration gives it once the loop has run only if no other
// iteration defines it (Fortran 2018, 11.1.7.5): as when the loop runs one
// iteration, which may be known only at run time. So what an iteration
// leaves in it has to be stored back whenever a statement that can run
// after the loop may read that value. A statement that only names it does
// not necessarily: `t = 0`, or a later loop every iteration of which
// assigns `t` before referencing it, as in
//
//   do concurrent (i = 1:n)
//     t = 0
//     do concurrent (k = 1:m) reduce(+:t)
//       t = t + x(i,k)
//     end do
//     s0(i) = t
//   end do
//   do concurrent (i = 1:n)
//     t = 0
//     ...
//
// The reading is the one that tells whether an array can become local to
// each iteration (`parallel_array_classes`): of the statements that
// may run after the region, in the order they run, through the
// constructs and loops around it. A scalar it cannot follow every access
// to -- one a pointer, an EQUIVALENCE, another procedure or an ASSOCIATE
// around the loop can reach, or whose assignment finalizes, and so reads,
// its old value -- may be read. So may one an iteration may read before
// assigning it: being live is also what gives each thread the value it
// had before the loop.
std::set<std::string> parallel_scalars_read_after_region(
        SymbolTable *scope, const ASR::OMPRegion_t &region,
        const ParallelLoopNest &work,
        const std::set<std::string> &names,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    std::set<std::string> read = names;
    ParallelAfterRegion after;
    if (!after.init(scope, region)) return read;
    std::set<SymbolTable*> outer_scopes = after.outer_scopes(scope);
    for (const std::string &name : names) {
        ASR::symbol_t *sym = scope->resolve_symbol(name);
        if (sym == nullptr) continue;
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!after.scalar_followed(sym, outer_scopes, enclosing_assoc_map)) {
            continue;
        }
        ParallelArrayAccess access(sym, after.proc_scope, after.pointers,
            after.outside);
        ParallelFlowReader reader(sym, access, after.host_associated);
        // The live private copy is also what gives an iteration that reads
        // the scalar before assigning it the value it had before the loop.
        bool escaped = false;
        if (reader.run(work.body, work.n_body, escaped)
                == ParallelFlow::Read) {
            continue;
        }
        if (!read_after_region(reader, after.path)) read.erase(name);
    }
    return read;
}

std::set<std::string> parallel_live_scalars(SymbolTable *scope,
        const ASR::OMPRegion_t &region, const ParallelLoopNest &work,
        const std::set<std::string> &names,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    bool everything = false;
    std::set<std::string> after = parallel_names_referenced_after_loop(
        region, scope, everything);
    std::set<std::string> live;
    for (auto &name : names) {
        if (everything || after.count(name) > 0
                || parallel_visible_outside_procedure(
                    scope->resolve_symbol(name), scope)) {
            live.insert(name);
        }
    }
    if (!everything && !live.empty()) {
        live = parallel_scalars_read_after_region(scope, region, work, live,
            enclosing_assoc_map);
    }
    return live;
}

// A scalar every iteration defines whole before it references it can start
// undefined in each iteration (Private); one an iteration may reference
// before defining it -- `y(1) = s; s = 7` in the iteration that defines it
// -- reads the value it had on entry to the loop, which each thread's copy
// has to start with (FirstPrivate). The first statement of the body that
// names the scalar assigning it whole from a value that does not name it
// proves the first; otherwise the reading of the statements in the order
// they run does, for a scalar it can follow every access to (see
// `parallel_scalars_read_after_region`): every path through the body that
// accesses it defines it first, by an assignment or as the index of a loop.
// A call that may define it, or anything else the reading does not know,
// counts as a reference.
std::set<std::string> parallel_scalars_defined_first(SymbolTable *scope,
        const ASR::OMPRegion_t &region, const ParallelLoopNest &work,
        const std::set<std::string> &names,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    std::set<std::string> first;
    ParallelAfterRegion after;
    bool reading = after.init(scope, region);
    std::set<SymbolTable*> outer_scopes;
    if (reading) outer_scopes = after.outer_scopes(scope);
    for (const std::string &name : names) {
        ASR::symbol_t *sym = scope->resolve_symbol(name);
        if (sym == nullptr) continue;
        sym = ASRUtils::symbol_get_past_external(sym);
        if (parallel_assigned_whole_first(sym, work.body, work.n_body)) {
            first.insert(name);
            continue;
        }
        if (!reading || !after.scalar_followed(sym, outer_scopes,
                enclosing_assoc_map)) {
            continue;
        }
        ParallelArrayAccess access(sym, after.proc_scope, after.pointers,
            after.outside);
        ParallelFlowReader reader(sym, access, after.host_associated);
        bool escaped = false;
        if (reader.run(work.body, work.n_body, escaped)
                != ParallelFlow::Read) {
            first.insert(name);
        }
    }
    return first;
}

// --- the associates around a loop -------------------------------------------

void parallel_enclosing_associates(SymbolTable *scope,
        std::map<ASR::symbol_t*, ASR::expr_t*> &assoc_map) {
    while (scope && scope->asr_owner &&
           scope->asr_owner->type == ASR::asrType::symbol) {
        ASR::symbol_t *owner_sym = ASR::down_cast<ASR::symbol_t>(
            scope->asr_owner);
        if (ASR::is_a<ASR::Block_t>(*owner_sym)) {
            scope = scope->parent;
            continue;
        }
        if (!ASR::is_a<ASR::AssociateBlock_t>(*owner_sym)) break;
        ASR::AssociateBlock_t *ab =
            ASR::down_cast2<ASR::AssociateBlock_t>(scope->asr_owner);
        for (size_t i = 0; i < ab->n_body; i++) {
            if (ASR::is_a<ASR::Associate_t>(*ab->m_body[i])) {
                ASR::Associate_t *assoc = ASR::down_cast<ASR::Associate_t>(
                    ab->m_body[i]);
                if (ASR::is_a<ASR::Var_t>(*assoc->m_target)) {
                    ASR::symbol_t *assoc_sym =
                        ASR::down_cast<ASR::Var_t>(assoc->m_target)->m_v;
                    assoc_map[assoc_sym] = assoc->m_value;
                }
            } else if (ASR::is_a<ASR::Assignment_t>(*ab->m_body[i])) {
                // A name bound to an expression is an Assignment of
                // the value to a variable of this AssociateBlock. It
                // holds the value the expression had when the construct
                // was entered, and that value is what the loop reads:
                // writing the expression into the loop instead would
                // evaluate it again, after what it reads may have
                // changed, and make the loop read everything the
                // expression does. Only a scalar constant stands for its
                // name; an array name is a variable like any other.
                // A name already mapped (from an Associate) keeps its
                // alias: a later assignment such as `v = 0.` may read `v`
                // itself.
                ASR::Assignment_t *asgn = ASR::down_cast<ASR::Assignment_t>(
                    ab->m_body[i]);
                if (ASR::is_a<ASR::Var_t>(*asgn->m_target)) {
                    ASR::symbol_t *sym =
                        ASR::down_cast<ASR::Var_t>(asgn->m_target)->m_v;
                    if (ASR::is_a<ASR::Variable_t>(*sym) &&
                        ASR::down_cast<ASR::Variable_t>(sym)->m_parent_symtab
                            == ab->m_symtab &&
                        !ASRUtils::is_array(
                            ASR::down_cast<ASR::Variable_t>(sym)->m_type) &&
                        ASRUtils::expr_value(asgn->m_value) != nullptr &&
                        assoc_map.find(sym) == assoc_map.end()) {
                        assoc_map[sym] = asgn->m_value;
                    }
                }
            }
        }
        scope = scope->parent;
    }
}

// --- a variable of their own for some statements --------------------------

namespace {

// Replaces the variables of a map in statements, in the BLOCK and
// ASSOCIATE constructs they run as well.
class LocalizeVisitor :
        public ASR::CallReplacerOnExpressionsVisitor<LocalizeVisitor> {
public:
    AssociateVarResolver replacer;
    std::set<ASR::symbol_t*> visited;

    LocalizeVisitor(Allocator &al,
            std::map<ASR::symbol_t*, ASR::expr_t*> &map)
        : replacer(al, map) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        if (visited.insert(x.m_m).second) visit_symbol(*x.m_m);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        if (visited.insert(x.m_m).second) visit_symbol(*x.m_m);
    }
};

} // namespace

ASR::symbol_t *parallel_localize(Allocator &al, SymbolTable *scope,
        ASR::symbol_t *v, ASR::stmt_t **body, size_t n_body) {
    ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(
        ASRUtils::symbol_get_past_external(v));
    const Location &loc = var->base.base.loc;
    ASRUtils::ASRBuilder b(al, loc);
    // The name must not be visible in `scope` at all, not only be free in
    // it: `scope` may be a BLOCK, an ASSOCIATE or a contained procedure
    // that sees `v` itself from its host, and the statements reference
    // both, by the store back of the OpenMP lowering for one. The outlined
    // procedure of that lowering names its variables after the symbols.
    std::string base = ASRUtils::symbol_name(v);
    std::string name = base;
    for (int k = 1; scope->resolve_symbol(name) != nullptr; k++) {
        name = base + std::to_string(k);
    }
    ASR::expr_t *local = b.Variable(scope, name,
        ASRUtils::duplicate_type(al, var->m_type), ASR::intentType::Local,
        var->m_type_declaration);
    // The bounds of an automatic array name other variables.
    ASR::Variable_t *own = ASR::down_cast<ASR::Variable_t>(
        ASR::down_cast<ASR::Var_t>(local)->m_v);
    SetChar dependencies;
    dependencies.reserve(al, 1);
    ASRUtils::collect_variable_dependencies(al, dependencies, own->m_type,
        nullptr, nullptr, name);
    own->m_dependencies = dependencies.p;
    own->n_dependencies = dependencies.size();
    std::map<ASR::symbol_t*, ASR::expr_t*> map;
    map[v] = local;
    LocalizeVisitor redirect(al, map);
    for (size_t i = 0; i < n_body; i++) redirect.visit_stmt(*body[i]);
    return ASR::down_cast<ASR::Var_t>(local)->m_v;
}

std::map<ASR::symbol_t*, ParallelClass> parallel_region_classes(
        const ASR::OMPRegion_t &region) {
    std::map<ASR::symbol_t*, ParallelClass> classes;
    for (size_t i = 0; i < region.n_clauses; i++) {
        ASR::omp_clause_t *c = region.m_clauses[i];
        ParallelClass cls;
        ASR::expr_t **vars;
        size_t n_vars;
        if (ASR::is_a<ASR::OMPPrivate_t>(*c)) {
            cls = ParallelClass::Private;
            vars = ASR::down_cast<ASR::OMPPrivate_t>(c)->m_vars;
            n_vars = ASR::down_cast<ASR::OMPPrivate_t>(c)->n_vars;
        } else if (ASR::is_a<ASR::OMPFirstPrivate_t>(*c)) {
            cls = ParallelClass::FirstPrivate;
            vars = ASR::down_cast<ASR::OMPFirstPrivate_t>(c)->m_vars;
            n_vars = ASR::down_cast<ASR::OMPFirstPrivate_t>(c)->n_vars;
        } else if (ASR::is_a<ASR::OMPLiveOut_t>(*c)) {
            cls = ParallelClass::LiveOut;
            vars = ASR::down_cast<ASR::OMPLiveOut_t>(c)->m_vars;
            n_vars = ASR::down_cast<ASR::OMPLiveOut_t>(c)->n_vars;
        } else {
            continue;
        }
        for (size_t k = 0; k < n_vars; k++) {
            if (!ASR::is_a<ASR::Var_t>(*vars[k])) continue;
            classes[ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(vars[k])->m_v)] = cls;
        }
    }
    // What any other clause names, but a reduction, is one variable for
    // all iterations: `shared(x)`, `map(tofrom: x)`, the chunk size of a
    // schedule. A reduction variable has a lowering of its own.
    std::set<ASR::symbol_t*> named, reduced;
    {
        VarSymbolCollector shared(named), reductions(reduced);
        for (size_t i = 0; i < region.n_clauses; i++) {
            ASR::omp_clause_t *c = region.m_clauses[i];
            if (ASR::is_a<ASR::OMPReduction_t>(*c)) {
                reductions.visit_omp_clause(*c);
            } else {
                shared.visit_omp_clause(*c);
            }
        }
    }
    for (ASR::symbol_t *s : named) {
        s = ASRUtils::symbol_get_past_external(s);
        bool is_reduced = false;
        for (ASR::symbol_t *r : reduced) {
            is_reduced = is_reduced || ASRUtils::symbol_get_past_external(r) == s;
        }
        if (!is_reduced && ASR::is_a<ASR::Variable_t>(*s)) {
            classes.insert({s, ParallelClass::Shared});
        }
    }
    return classes;
}

// --- the pass ---------------------------------------------------------------

namespace {

// The scopes of the BLOCK and ASSOCIATE constructs around the statements
// of `scope`: a variable of one of them is declared outside a loop those
// statements hold.
std::set<SymbolTable*> enclosing_construct_scopes(SymbolTable *scope) {
    std::set<SymbolTable*> scopes;
    while (scope && scope->asr_owner &&
            scope->asr_owner->type == ASR::asrType::symbol) {
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
            scope->asr_owner);
        if (!ASR::is_a<ASR::Block_t>(*owner) &&
                !ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
            break;
        }
        scopes.insert(scope);
        scope = scope->parent;
    }
    return scopes;
}

// The DO CONCURRENT loops in the body of a region that name variables of
// LOCAL locality.
class InnerLocalFinder : public ASRUtils::BlockBodyWalkVisitor<InnerLocalFinder> {
public:
    std::vector<ASR::DoConcurrentLoop_t*> loops;

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        if (x.n_local > 0) {
            loops.push_back(const_cast<ASR::DoConcurrentLoop_t*>(&x));
        }
        ASR::BaseWalkVisitor<InnerLocalFinder>::visit_DoConcurrentLoop(x);
    }
};

// The regions the host threads run inside the body of another region, of
// any kind: an inner canonical region of an `!$omp parallel do`, a
// `do concurrent` in an `!$omp parallel`, `sections` or `task`. The new
// variables of a classification (the copies of the host threads, the
// variables of the LOCAL locality of a loop) would be declared in the scope
// that holds both regions and be shared by the threads of the outer one,
// so the pass leaves such a region alone. A region the device runs is not
// one of them: its kernel declares the copies of its threads itself, so it
// is classified wherever it is. A BLOCK in a region is followed into, which
// the walk of the pass, visiting a BLOCK from its symbol table, is not.
class InnerRegionFinder : public ASRUtils::BlockBodyWalkVisitor<InnerRegionFinder> {
public:
    std::set<const ASR::OMPRegion_t*> &inner;
    int depth = 0;
    explicit InnerRegionFinder(std::set<const ASR::OMPRegion_t*> &inner_)
        : inner(inner_) {}
    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        if (depth > 0
                && x.m_exec_target != ASR::exec_targetType::ExecDevice) {
            inner.insert(&x);
        }
        depth++;
        ASRUtils::BlockBodyWalkVisitor<InnerRegionFinder>::visit_OMPRegion(x);
        depth--;
    }
};

class ParallelLocalityVisitor :
        public ASR::ASRPassBaseWalkVisitor<ParallelLocalityVisitor> {
public:
    Allocator &al;
    // Each region with the clauses it gets. They are written once every
    // region has been classified: what is read after a loop includes the
    // other regions, and their clauses, of a loop around it, and a clause
    // this pass wrote on one of them would count as a reference to the
    // variable, so the result would depend on the order of the regions.
    std::vector<std::pair<ASR::OMPRegion_t*, Vec<ASR::omp_clause_t*>>>
        decisions;

    explicit ParallelLocalityVisitor(Allocator &al_) : al(al_) {}

    // Whether the consumer of a region (`nest`, with the ASSOCIATE
    // constructs around it `assoc_map`) can give each thread a copy of its
    // own of the variable.
    bool private_copy(const ASR::OMPRegion_t &x, const ParallelLoopNest &nest,
            const std::map<ASR::symbol_t*, ASR::expr_t*> &assoc_map,
            ASR::symbol_t *sym) {
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
        const ASR::Variable_t &v = *ASR::down_cast<ASR::Variable_t>(sym);
        switch (x.m_exec_target) {
            case ASR::exec_targetType::ExecHostThreads:
                return openmp_private_copy_supported(v);
            case ASR::exec_targetType::ExecDevice:
                // The offload has a kernel representation for every class
                // of a scalar, of every type (gpu_locality). An array is
                // made local to a thread by a BLOCK around the body (and a
                // FirstPrivate one set to the array's value first), where
                // the device can give it one (gpu_private_array_decline,
                // which it also declines an array of LOCAL locality by).
                if (!ASRUtils::is_array(v.m_type)) return true;
                return gpu_private_array_decline(v, nest.body, nest.n_body,
                    current_scope, assoc_map) == GpuDeclineReason::None;
            default:
                return false;
        }
    }

    // The regions the host threads run inside another region
    // (InnerRegionFinder).
    std::set<const ASR::OMPRegion_t*> inner_regions;

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        ParallelLoopNest nest;
        if ((x.m_exec_target == ASR::exec_targetType::ExecHostThreads
                    || x.m_exec_target == ASR::exec_targetType::ExecDevice)
                && inner_regions.count(&x) == 0
                && omp_region_has_clause(x,
                    ASR::omp_clauseType::OMPIndependent)
                && parallel_loop_nest(x, nest)) {
            classify(const_cast<ASR::OMPRegion_t&>(x), nest);
        }
        ASR::ASRPassBaseWalkVisitor<ParallelLocalityVisitor>
            ::visit_OMPRegion(x);
    }

private:
    Vec<ASR::expr_t*> vars(const std::vector<ASR::symbol_t*> &syms,
            const Location &loc) {
        Vec<ASR::expr_t*> v;
        v.reserve(al, syms.size());
        for (ASR::symbol_t *s : syms) {
            v.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, s)));
        }
        return v;
    }

    // A loop that runs in order inside one iteration of the region: a
    // variable of LOCAL locality of it is a variable of that iteration.
    // Only the outermost loop of a nest of concurrent loops is a region,
    // so the inner one still names its own.
    void localize_inner_locals(const ParallelLoopNest &nest,
            std::vector<ASR::symbol_t*> &priv) {
        InnerLocalFinder inner;
        for (size_t i = 0; i < nest.n_body; i++) {
            inner.visit_stmt(*nest.body[i]);
        }
        for (ASR::DoConcurrentLoop_t *loop : inner.loops) {
            for (size_t i = 0; i < loop->n_local; i++) {
                if (!ASR::is_a<ASR::Var_t>(*loop->m_local[i])) continue;
                ASR::symbol_t *v = ASR::down_cast<ASR::Var_t>(
                    loop->m_local[i])->m_v;
                if (!ASR::is_a<ASR::Variable_t>(
                        *ASRUtils::symbol_get_past_external(v))) {
                    continue;
                }
                ASR::symbol_t *own = parallel_localize(al, current_scope, v,
                    loop->m_body, loop->n_body);
                loop->m_local[i] = ASRUtils::EXPR(ASR::make_Var_t(al,
                    loop->m_local[i]->base.loc, own));
                priv.push_back(own);
            }
        }
    }

    void classify(ASR::OMPRegion_t &x, const ParallelLoopNest &nest) {
        const Location &loc = x.base.base.loc;
        std::vector<ASR::symbol_t*> priv, firstpriv, liveout;
        localize_inner_locals(nest, priv);

        // What a clause names has the locality the clause gives it, and an
        // index of the nest is the iteration's by definition.
        std::set<ASR::symbol_t*> decided;
        {
            VarSymbolCollector c(decided);
            for (size_t i = 0; i < x.n_clauses; i++) {
                c.visit_omp_clause(*x.m_clauses[i]);
            }
            for (size_t d = 0; d < nest.n_heads(); d++) {
                if (nest.head(d).m_v) c.visit_expr(*nest.head(d).m_v);
            }
        }
        for (ASR::symbol_t *s : priv) decided.insert(s);
        // A variable that shares its storage with another one: a copy of
        // it would leave the other one reading and writing the variable.
        std::set<ASR::symbol_t*> storage_associated =
            parallel_storage_associated(current_scope);
        auto keeps_storage = [&](ASR::symbol_t *sym) {
            return decided.count(sym) > 0 || storage_associated.count(
                ASRUtils::symbol_get_past_external(sym)) > 0;
        };

        std::map<ASR::symbol_t*, ASR::expr_t*> assoc_map;
        parallel_enclosing_associates(current_scope, assoc_map);

        // Scalars. One that is not live is Private when every iteration
        // defines it whole before it references it, and FirstPrivate
        // otherwise: an iteration may read the value it had on entry, and
        // one only a procedure may define keeps that value where the
        // procedure leaves it alone.
        std::set<std::string> assigned, concurrent_indices;
        ParallelDefinedCollector defined(assigned, concurrent_indices,
            enclosing_construct_scopes(current_scope));
        // The device offload replaces the names the ASSOCIATE constructs
        // around the loop give by what they stand for, since a kernel
        // cannot name a variable of such a construct: what its body
        // defines is then what the names stand for. The host threads keep
        // the names.
        if (x.m_exec_target == ASR::exec_targetType::ExecDevice) {
            defined.associates = &assoc_map;
        }
        defined.undefinable = parallel_enclosing_loop_indices(x,
            current_scope);
        for (size_t i = 0; i < nest.n_body; i++) {
            defined.visit_stmt(*nest.body[i]);
        }
        std::set<std::string> &may_define = defined.may_define;
        for (auto &name : assigned) may_define.erase(name);

        std::set<std::string> defined_names;
        for (auto *names : {&assigned, &may_define}) {
            for (auto &name : *names) {
                // What an inner DO CONCURRENT gives its index is not the
                // variable's. The index of an inner DO loop is, and is
                // classified like any scalar the body assigns, unless a
                // clause names it (decided), as one does in a region made
                // from or inside an OpenMP construct that makes the index
                // private (parallel_canonicalize).
                if (concurrent_indices.count(name)) continue;
                defined_names.insert(name);
            }
        }
        std::set<std::string> live = parallel_live_scalars(current_scope, x,
            nest, defined_names, assoc_map);
        // Only what the body assigns can be defined first: a call that may
        // define a variable may also leave it alone.
        std::set<std::string> not_live;
        for (auto &name : assigned) {
            if (!live.count(name)) not_live.insert(name);
        }
        std::set<std::string> first = parallel_scalars_defined_first(
            current_scope, x, nest, not_live, assoc_map);
        for (auto *names : {&assigned, &may_define}) {
            for (auto &name : *names) {
                ASR::symbol_t *sym = current_scope->resolve_symbol(name);
                // A store back after each statement that defines a copy
                // gives the variable what the iteration defined; one a
                // statement defines in a way no store back follows keeps
                // being the variable itself.
                if (sym == nullptr || keeps_storage(sym)
                        || defined.untracked.count(name)
                        || !private_copy(x, nest, assoc_map, sym)) {
                    continue;
                }
                if (live.count(name)) {
                    liveout.push_back(sym);
                } else if (first.count(name)) {
                    priv.push_back(sym);
                } else {
                    firstpriv.push_back(sym);
                }
            }
        }

        // Arrays that are temporaries of an iteration. One a thread cannot
        // have a copy of its own of stays shared, as it was before this
        // pass.
        std::map<ASR::symbol_t*, ParallelClass> array_classes =
            parallel_array_classes(current_scope, x, nest, assoc_map);
        std::vector<std::pair<ASR::symbol_t*, ParallelClass>> arrays(
            array_classes.begin(), array_classes.end());
        std::sort(arrays.begin(), arrays.end(),
            [](const std::pair<ASR::symbol_t*, ParallelClass> &a,
                    const std::pair<ASR::symbol_t*, ParallelClass> &b) {
                return std::string(ASRUtils::symbol_name(a.first))
                    < std::string(ASRUtils::symbol_name(b.first));
            });
        for (auto &array : arrays) {
            if (keeps_storage(array.first)
                    || !private_copy(x, nest, assoc_map, array.first)) {
                continue;
            }
            (array.second == ParallelClass::Private ? priv : firstpriv)
                .push_back(array.first);
        }

        if (priv.empty() && firstpriv.empty() && liveout.empty()) return;
        Vec<ASR::omp_clause_t*> clauses;
        clauses.reserve(al, x.n_clauses + 3);
        for (size_t i = 0; i < x.n_clauses; i++) {
            clauses.push_back(al, x.m_clauses[i]);
        }
        if (!priv.empty()) {
            Vec<ASR::expr_t*> v = vars(priv, loc);
            clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPPrivate_t(al, loc, v.p, v.n)));
        }
        if (!firstpriv.empty()) {
            Vec<ASR::expr_t*> v = vars(firstpriv, loc);
            clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPFirstPrivate_t(al, loc, v.p, v.n)));
        }
        if (!liveout.empty()) {
            Vec<ASR::expr_t*> v = vars(liveout, loc);
            clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPLiveOut_t(al, loc, v.p, v.n)));
        }
        decisions.push_back({&x, clauses});
    }
};

} // namespace

void pass_parallel_locality(Allocator &al, ASR::TranslationUnit_t &unit,
        const PassOptions &/*pass_options*/) {
    ParallelLocalityVisitor v(al);
    InnerRegionFinder inner(v.inner_regions);
    inner.visit_TranslationUnit(unit);
    v.visit_TranslationUnit(unit);
    for (auto &d : v.decisions) {
        d.first->m_clauses = d.second.p;
        d.first->n_clauses = d.second.n;
    }
}

} // namespace LCompilers
