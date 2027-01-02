#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/conditional_expr.h>
#include <libasr/pass/function_result_scope.h>
#include <libasr/pass/pass_utils.h>

/*
Lowers an IfExp whose result is an array, a derived type or a polymorphic
entity into a temporary and an If statement:

    x = ( c ? a : b )       =>      if (c) then
                                        allocate(tmp, source shape of a)
                                        tmp = a
                                    else
                                        allocate(tmp, source shape of b)
                                        tmp = b
                                    end if
                                    x = tmp

A conditional expression takes its shape, its length type parameters and its
dynamic type from the arm that is chosen (Fortran 2023, 10.1.4 p22-23), so
these results cannot be joined by the backends: there is no single descriptor
they could write into before knowing which arm runs. Assigning into an
allocatable temporary inside the branch gets all three right.

Scalars of intrinsic type whose arms have no finalizable result references and
no array operations are left as IfExp. The backends lower those directly: the
standard requires that the arm which is not chosen is never evaluated (10.1.4
NOTE 3), which the generated If statement preserves here and a real branch
preserves there.
*/

namespace LCompilers {

// Whether an expression reads an array other than by passing a whole variable,
// such as `sum(x(2:3))` or `f(x + 1)`. Later passes evaluate those in statements
// of their own, which have to be in the branch of the arm rather than in front
// of the statement.
class ArrayOperationFinder: public ASR::BaseWalkVisitor<ArrayOperationFinder> {
public:
    bool found = false;

    void visit_expr(const ASR::expr_t& x) {
        if (ASR::is_a<ASR::IntrinsicArrayFunction_t>(x)
                || (!ASR::is_a<ASR::Var_t>(x) && !ASR::is_a<ASR::ArrayPhysicalCast_t>(x)
                    && ASRUtils::is_array(ASRUtils::expr_type(&x)))) {
            found = true;
            return;
        }
        ASR::BaseWalkVisitor<ArrayOperationFinder>::visit_expr(x);
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

static bool contains_array_operation(ASR::expr_t* x) {
    ArrayOperationFinder finder;
    finder.visit_expr(*x);
    return finder.found;
}

// The backends can join a result that is a plain scalar of intrinsic type by
// value. Everything else is described by a descriptor whose contents are only
// known once an arm has been chosen. Result-bearing scalar arms and arms with
// array operations also need a branch before later passes split them into
// statements.
static bool requires_temporary(const ASR::IfExp_t& expression) {
    ASR::ttype_t* type = expression.m_type;
    return ASRUtils::is_array(type)
        || ASRUtils::is_struct(*type)
        || ASRUtils::is_class_type(ASRUtils::extract_type(type))
        || references_function_results(expression.m_body)
        || references_function_results(expression.m_orelse)
        || contains_array_operation(expression.m_body)
        || contains_array_operation(expression.m_orelse);
}

class ConditionalExprCollector:
        public ASR::BaseWalkVisitor<ConditionalExprCollector> {
public:
    bool found;

    ConditionalExprCollector(): found(false) {}

    void visit_IfExp(const ASR::IfExp_t& x) {
        if (requires_temporary(x)) {
            found = true;
            return;
        }
        ASR::BaseWalkVisitor<ConditionalExprCollector>::visit_IfExp(x);
    }
};

static bool contains_lowered_conditional_expr(ASR::expr_t* x) {
    if (x == nullptr) {
        return false;
    }
    ConditionalExprCollector collector;
    collector.visit_expr(*x);
    return collector.found;
}

class ConditionalExprReplacer:
        public ASR::BaseExprReplacer<ConditionalExprReplacer> {
private:
    Allocator& al;
    int counter;

public:
    Vec<ASR::stmt_t*>* current_body;
    SymbolTable* current_scope;

    ConditionalExprReplacer(Allocator& al_): al(al_), counter(0),
        current_body(nullptr), current_scope(nullptr) {}

    void replace_ttype(ASR::ttype_t* /*x*/) {
        // Do nothing
    }

    // An arm is only evaluated when its branch is taken, so anything hoisted
    // out of it has to be hoisted into that branch rather than in front of
    // the whole statement.
    void replace_in_branch(ASR::expr_t*& arm, Vec<ASR::stmt_t*>* branch_body) {
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        ASR::expr_t** current_expr_copy = current_expr;
        current_body = branch_body;
        current_expr = &arm;
        replace_expr(arm);
        current_expr = current_expr_copy;
        current_body = current_body_copy;
    }

    void build_branch(ASR::expr_t* temporary_var, ASR::expr_t*& arm,
            Vec<ASR::stmt_t*>& branch_body) {
        branch_body.reserve(al, 2);
        replace_in_branch(arm, &branch_body);
        if (ASRUtils::is_array(ASRUtils::expr_type(arm))) {
            insert_allocate_stmt_for_array(al, temporary_var, arm, &branch_body);
        }
        branch_body.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
            al, arm->base.loc, temporary_var, arm, nullptr, true, false, false, false)));
    }

    void replace_IfExp(ASR::IfExp_t* x) {
        // The condition is evaluated unconditionally, so anything hoisted out
        // of it belongs in front of the whole statement.
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = &(x->m_test);
        replace_expr(x->m_test);
        current_expr = current_expr_copy;

        // A scalar result that holds no lowered conditional expression in its
        // arms stays an IfExp for the backends to branch on. So does anything
        // outside a statement body, such as a specification expression: there
        // is no statement list the If could be inserted into, and a backend
        // reporting that it cannot lower the node beats a crash here.
        if (current_body == nullptr
                || (!requires_temporary(*x)
                    && !contains_lowered_conditional_expr(x->m_body)
                    && !contains_lowered_conditional_expr(x->m_orelse))) {
            ASR::expr_t** arms_copy = current_expr;
            current_expr = &(x->m_body);
            replace_expr(x->m_body);
            current_expr = &(x->m_orelse);
            replace_expr(x->m_orelse);
            current_expr = arms_copy;
            return;
        }

        const Location& loc = x->base.base.loc;
        ASR::ttype_t* temporary_type = ASRUtils::type_get_past_allocatable_pointer(
            x->m_type);
        if (ASRUtils::is_array(temporary_type)) {
            temporary_type = ASRUtils::duplicate_type_with_empty_dims(al,
                temporary_type);
        }
        if (ASRUtils::is_array(temporary_type) ||
                ASRUtils::is_struct(*temporary_type) ||
                ASRUtils::is_class_type(ASRUtils::extract_type(temporary_type)) ||
                ASRUtils::is_character(*temporary_type)) {
            temporary_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al,
                loc, temporary_type));
        }
        ASR::expr_t* temporary_var = PassUtils::create_var(counter++,
            "conditional_expr", loc, temporary_type, al, current_scope,
            x->m_body);

        Vec<ASR::stmt_t*> then_body, else_body;
        build_branch(temporary_var, x->m_body, then_body);
        build_branch(temporary_var, x->m_orelse, else_body);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc,
            nullptr, x->m_test, then_body.p, then_body.size(),
            else_body.p, else_body.size())));
        *current_expr = temporary_var;
    }
};

class ConditionalExprVisitor:
        public ASR::CallReplacerOnExpressionsVisitor<ConditionalExprVisitor> {
private:
    Allocator& al;
    ConditionalExprReplacer replacer;
    Vec<ASR::stmt_t*>* current_body;

public:
    ConditionalExprVisitor(Allocator& al_): al(al_), replacer(al_),
        current_body(nullptr) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.current_body = current_body;
        replacer.current_scope = current_scope;
        replacer.replace_expr(*current_expr);
    }

    void transform_stmts(ASR::stmt_t**& m_body, size_t& n_body) {
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        Vec<ASR::stmt_t*> current_body_vec;
        current_body_vec.reserve(al, n_body);
        current_body = &current_body_vec;
        for (size_t i = 0; i < n_body; i++) {
            visit_stmt(*m_body[i]);
            current_body->push_back(al, m_body[i]);
        }
        m_body = current_body_vec.p;
        n_body = current_body_vec.size();
        current_body = current_body_copy;
    }

    // The condition is evaluated before every iteration, so the statements
    // hoisted out of it go to the start of the loop body, followed by the exit.
    void visit_WhileLoop(const ASR::WhileLoop_t& x) {
        ASR::WhileLoop_t& xx = const_cast<ASR::WhileLoop_t&>(x);
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        Vec<ASR::stmt_t*> body; body.reserve(al, x.n_body + 2);
        ASR::expr_t** current_expr_copy = current_expr;
        current_body = &body;
        current_expr = &xx.m_test;
        call_replacer();
        current_expr = current_expr_copy;
        current_body = current_body_copy;
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);
        if (body.empty()) {
            return;
        }
        const Location& loc = x.base.base.loc;
        ASRUtils::ASRBuilder builder(al, loc);
        Vec<ASR::stmt_t*> exit_body; exit_body.reserve(al, x.n_orelse + 1);
        for (size_t i = 0; i < x.n_orelse; i++) {
            exit_body.push_back(al, x.m_orelse[i]);
        }
        exit_body.push_back(al, ASRUtils::STMT(ASR::make_Exit_t(al, loc, x.m_name)));
        body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
            builder.Not(x.m_test), exit_body.p, exit_body.size(), nullptr, 0)));
        for (size_t i = 0; i < x.n_body; i++) {
            body.push_back(al, x.m_body[i]);
        }
        xx.m_test = builder.logical_true();
        xx.m_body = body.p;
        xx.n_body = body.size();
        xx.m_orelse = nullptr;
        xx.n_orelse = 0;
    }
};

void pass_replace_conditional_expr(Allocator &al, ASR::TranslationUnit_t &unit,
        const LCompilers::PassOptions& /*pass_options*/) {
    ConditionalExprVisitor v(al);
    v.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

} // namespace LCompilers
