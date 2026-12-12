#ifndef LIBASR_PASS_PARALLEL_LOCALITY_H
#define LIBASR_PASS_PARALLEL_LOCALITY_H

#include <map>
#include <set>
#include <string>
#include <vector>

#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/pass/parallel_canonicalize.h>
#include <libasr/utils.h>

namespace LCompilers {

/*
 * Decides where each variable of a parallel loop lives.
 *
 * A canonical parallel region (parallel_canonicalize.cpp) says which of
 * its variables are private only where the source said so. Every other
 * variable has unspecified locality, and what the loop may then do with it
 * is what Fortran 2018, 11.1.7.5 says for DO CONCURRENT: a variable that
 * more than one iteration defines is, in every iteration that references
 * it, defined before the reference, and it is undefined once the loop has
 * run; a variable only one iteration defines keeps the value that
 * iteration gave it. A region that came from a directive says the same of
 * its iterations (`OMPIndependent`: no iteration depends on another), so
 * it is read the same way, and no consumer asks which one a region was.
 *
 * This pass is the one place that turns that rule into a decision. After
 * it, every variable the body of a canonical region may define is in one
 * of four classes, written as clauses of the region:
 *
 *   Shared        no clause (or an `OMPShared` the source wrote): one
 *                 variable for all iterations.
 *   Private       `OMPPrivate`: each iteration has its own, undefined when
 *                 the iteration starts.
 *   FirstPrivate  `OMPFirstPrivate`: each thread has its own, with the
 *                 value the variable had on entry to the loop. Nothing is
 *                 stored back.
 *   LiveOut       `OMPLiveOut`: as FirstPrivate, and what an iteration
 *                 defines of it is stored back to the variable.
 *
 * A private copy that starts with the entry value serves every iteration
 * of a conforming loop, and storing back what an iteration defines loses
 * nothing: either one iteration defines the variable, and its value is the
 * one that must survive, or several do, and no value has to.
 *
 * The consumers of a region (the device offload, the host threads) lower
 * the class and do no analysis of their own. A variable of a type the
 * consumer of a region has no private copy for stays shared, as it was
 * before this pass.
 *
 * The pass runs immediately before the consumers. The loop
 * transformations before it create and rewrite regions, and the first
 * implied_do_loops pass creates temporaries of an iteration in the scope
 * that holds a region assigned to the device; both have to be classified.
 *
 * The facts the decision is made from are computed by the functions
 * declared below.
 */

// The dummy argument the `i`-th actual argument of a call is associated
// with, or, for `i` equal to the number of actual arguments, the passed
// object of a type-bound call; for a type-bound call, of the procedure
// the binding names. Nullptr when it is not known, or when the object of
// a NOPASS binding is asked for, which is not passed (`not_passed`).
ASR::Variable_t *parallel_call_dummy(const ASR::SubroutineCall_t &x, size_t i,
    bool *not_passed = nullptr);
ASR::Variable_t *parallel_call_dummy(const ASR::FunctionCall_t &x, size_t i,
    bool *not_passed = nullptr);

// Whether the passed object of a type-bound call is also one of its actual
// arguments, as it is once the call has been resolved: it is then not
// looked at a second time.
bool parallel_call_object_is_argument(const ASR::SubroutineCall_t &x);

// Whether the procedure a call names may define its `i`-th actual argument
// (see parallel_call_dummy): the dummy argument it is associated with is not
// `intent(in)` and not passed by value, or is not known.
bool parallel_call_may_define(const ASR::SubroutineCall_t &x, size_t i);

// Whether the procedure a call names defines its `i`-th actual argument
// whole: the dummy argument it is associated with is `intent(out)`.
bool parallel_call_defines(const ASR::SubroutineCall_t &x, size_t i);

// The scalar variable whose own storage a designator that is defined
// defines: `k`, `y`, `y%k`, `y%a%x` or `y%c(i)` for a component `c` that is
// neither allocatable nor a pointer. Nullptr for anything else: an array
// variable, or a part of an allocatable or pointer array or component,
// which is not stored in the variable. With `associates` (what
// parallel_enclosing_associates gives), a name an ASSOCIATE gives stands
// for what it is associated with.
ASR::symbol_t *parallel_defined_variable(ASR::expr_t *designator,
    const std::map<ASR::symbol_t*, ASR::expr_t*> *associates = nullptr);

// Collects local variables used in do concurrent body that are NOT
// arrays and NOT the loop variables — these are per-thread temporaries
class ParallelDefinedCollector :
        public ASRUtils::BlockBodyWalkVisitor<ParallelDefinedCollector> {
public:
    // What the body assigns, the indices of the loops in it included.
    std::set<std::string> &assigned_vars;
    // The indices of the DO CONCURRENT loops in the body. Such an index is
    // a construct entity (Fortran 2018, 19.4): the variable of the same
    // name outside the inner loop keeps its value, so what the inner loop
    // gives it is never live after the region.
    std::set<std::string> &concurrent_indices;
    std::set<SymbolTable*> enclosing_scopes;
    // What the body passes to a procedure that may define it, or may
    // leave it alone, and does not also assign. An `intent(out)` actual
    // argument counts here too: the call may not run in every iteration.
    std::set<std::string> may_define;
    // The names the ASSOCIATE constructs around the loop give, with what
    // each stands for (parallel_enclosing_associates), when the body is
    // read as the consumer that resolves them sees it: a definition of
    // such a name is one of what it stands for.
    const std::map<ASR::symbol_t*, ASR::expr_t*> *associates = nullptr;

    ParallelDefinedCollector(std::set<std::string> &av,
        std::set<std::string> &ci,
        const std::set<SymbolTable*> &scopes = {})
        : assigned_vars(av), concurrent_indices(ci),
          enclosing_scopes(scopes) {}

    // Whether `sym` is declared outside the body: not a local of a BLOCK
    // or ASSOCIATE in it. Such a local is the iteration's already.
    bool outside_body(ASR::symbol_t *sym) {
        if (sym == nullptr || ASR::is_a<ASR::Variable_t>(*sym) == false) {
            return sym != nullptr && ASR::is_a<ASR::ExternalSymbol_t>(*sym);
        }
        ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
        if (var->m_parent_symtab->asr_owner) {
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
                var->m_parent_symtab->asr_owner);
            if ((ASR::is_a<ASR::Block_t>(*owner) ||
                    ASR::is_a<ASR::AssociateBlock_t>(*owner)) &&
                    enclosing_scopes.find(var->m_parent_symtab)
                        == enclosing_scopes.end()) {
                return false;
            }
        }
        return true;
    }

    // A variable the body defines (into `defined`), unless it is a local
    // of a BLOCK or ASSOCIATE in the body.
    void note(ASR::symbol_t *sym) { note(sym, assigned_vars); }
    void note(ASR::symbol_t *sym, std::set<std::string> &defined) {
        if (outside_body(sym)) defined.insert(ASRUtils::symbol_name(sym));
    }

    // The index of a loop in the body, which the loop defines. One a
    // BLOCK in the body declares is not a variable of the loop, and
    // another variable of the same name may be.
    void note_index(ASR::expr_t *index, bool concurrent) {
        if (index == nullptr || !ASR::is_a<ASR::Var_t>(*index)) return;
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(index)->m_v;
        if (!outside_body(sym)) return;
        std::string name = ASRUtils::symbol_name(sym);
        assigned_vars.insert(name);
        if (concurrent) concurrent_indices.insert(name);
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        note(parallel_defined_variable(x.m_target, associates));
        ASR::BaseWalkVisitor<ParallelDefinedCollector>::visit_Assignment(x);
    }

    // An actual argument the procedure may define.
    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_value && parallel_call_may_define(x, i)) {
                note(parallel_defined_variable(x.m_args[i].m_value,
                    associates), may_define);
            }
        }
        if (x.m_dt && !parallel_call_object_is_argument(x)
                && parallel_call_may_define(x, x.n_args)) {
            note(parallel_defined_variable(x.m_dt, associates), may_define);
        }
        ASR::BaseWalkVisitor<ParallelDefinedCollector>::visit_SubroutineCall(x);
    }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        note_index(x.m_head.m_v, false);
        ASR::BaseWalkVisitor<ParallelDefinedCollector>::visit_DoLoop(x);
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        for (size_t i = 0; i < x.n_head; i++) {
            note_index(x.m_head[i].m_v, true);
        }
        ASR::BaseWalkVisitor<ParallelDefinedCollector>::visit_DoConcurrentLoop(x);
    }
};

// Collects all variable names referenced in a set of statements, except
// in the parallel loop `skip`. Used to determine which variables are live
// after that loop.
class PostLoopVarCollector :
        public ASRUtils::BlockBodyWalkVisitor<PostLoopVarCollector> {
public:
    std::set<std::string> &referenced_vars;
    const ASR::OMPRegion_t *skip;
    PostLoopVarCollector(std::set<std::string> &rv,
        const ASR::OMPRegion_t *skip_ = nullptr)
        : referenced_vars(rv), skip(skip_) {}
    void visit_Var(const ASR::Var_t &x) {
        referenced_vars.insert(ASRUtils::symbol_name(x.m_v));
    }
    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        if (&x == skip) return;
        ASR::BaseWalkVisitor<PostLoopVarCollector>::visit_OMPRegion(x);
    }
};

// The names of the variables that may be referenced once the parallel
// loop `loop` has run: by a statement of the procedure (or main program)
// that holds it -- the statements after it, in the statement list that
// holds it and in each construct around it, and every other statement of
// a loop around it, which can run again -- or by a procedure it contains,
// which a later statement may call. When the procedure has a GO TO, which
// can run any statement again, `everything` is set instead.
std::set<std::string> parallel_names_referenced_after_loop(
    const ASR::OMPRegion_t &loop, SymbolTable *scope, bool &everything);

// Whether the value a parallel loop in `scope` gives the variable `sym`
// can be read once the procedure (or main program) holding the loop has
// returned, or by another procedure: it is a dummy argument or the
// function result, it is saved, or it belongs to a module or to a host
// procedure.
bool parallel_visible_outside_procedure(ASR::symbol_t *sym, SymbolTable *scope);

// Collects the symbols targeted by Var nodes in a set of statements,
// including the bodies of nested Block and AssociateBlock scopes. Used to
// decide whether a scope is still needed after its associate aliases have
// been inlined.
class VarSymbolCollector :
        public ASRUtils::BlockBodyWalkVisitor<VarSymbolCollector> {
public:
    std::set<ASR::symbol_t*> &referenced_syms;
    VarSymbolCollector(std::set<ASR::symbol_t*> &rs) : referenced_syms(rs) {}

    void visit_Var(const ASR::Var_t &x) {
        referenced_syms.insert(x.m_v);
    }
};

// How the assignments of the loop body define the variable `v`: whether
// any does, whether all define it whole, and whether all define it whole
// or define a component of it whole (`y = ...`, `y%k = ...`, `y%c = ...`,
// not `y%c(i) = ...` or `y%in%k = ...`).
class ParallelAssignmentsOf
        : public ASRUtils::BlockBodyWalkVisitor<ParallelAssignmentsOf> {
public:
    ASR::symbol_t *v;
    bool any = false, all_whole = true, all_whole_or_component = true;
    ParallelAssignmentsOf(ASR::symbol_t *v_) : v(v_) {}
    void visit_Assignment(const ASR::Assignment_t &x) {
        ASR::expr_t *target = x.m_target;
        while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*target)) {
            target = ASR::down_cast<ASR::ArrayPhysicalCast_t>(target)->m_arg;
        }
        ASR::expr_t *root = target;
        while (true) {
            if (ASR::is_a<ASR::StructInstanceMember_t>(*root)) {
                root = ASR::down_cast<ASR::StructInstanceMember_t>(root)->m_v;
            } else if (ASR::is_a<ASR::ArrayItem_t>(*root)) {
                root = ASR::down_cast<ASR::ArrayItem_t>(root)->m_v;
            } else if (ASR::is_a<ASR::ArraySection_t>(*root)) {
                root = ASR::down_cast<ASR::ArraySection_t>(root)->m_v;
            } else {
                break;
            }
        }
        if (ASR::is_a<ASR::Var_t>(*root) && ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(root)->m_v) == v) {
            any = true;
            bool whole = ASR::is_a<ASR::Var_t>(*target);
            all_whole = all_whole && whole;
            all_whole_or_component = all_whole_or_component && (whole
                || (ASR::is_a<ASR::StructInstanceMember_t>(*target)
                    && ASR::is_a<ASR::Var_t>(*ASR::down_cast<
                        ASR::StructInstanceMember_t>(target)->m_v)));
        }
        ASR::BaseWalkVisitor<ParallelAssignmentsOf>::visit_Assignment(x);
    }
};

// Whether the first statement of the loop body that names `v` assigns it
// whole, from a value that does not name it: every iteration then defines
// all of it before anything else references it.
bool parallel_assigned_whole_first(ASR::symbol_t *v, ASR::stmt_t **body,
    size_t n_body);

// The names an ASSOCIATE construct around the statements of `scope` gives
// to variables and to values, each with what it stands for, for every such
// construct out to the procedure.
void parallel_enclosing_associates(SymbolTable *scope,
    std::map<ASR::symbol_t*, ASR::expr_t*> &assoc_map);

// The variables of `names` whose value may be read on entry to the loop
// `region` (`work`), by an iteration that reads it before assigning it, or
// when the loop ends, by a statement run after it before something defines
// all of it again: every array, and every scalar the reading cannot follow.
std::set<std::string> parallel_scalars_read_after_region(
    SymbolTable *scope, const ASR::OMPRegion_t &region,
    const ParallelLoopNest &work, const std::set<std::string> &names,
    const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map);

// The scalars of `names` that every iteration of the loop `region`
// (`work`) defines whole before it references them, so that each iteration
// can start with its own undefined copy. One that is not may be read on
// entry to an iteration.
std::set<std::string> parallel_scalars_defined_first(SymbolTable *scope,
    const ASR::OMPRegion_t &region, const ParallelLoopNest &work,
    const std::set<std::string> &names,
    const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map);

// Gives the statements their own variable in place of `v`: declares a
// variable of the same type in `scope`, replaces every reference to `v`
// in the statements by it, and returns it.
ASR::symbol_t *parallel_localize(Allocator &al, SymbolTable *scope,
    ASR::symbol_t *v, ASR::stmt_t **body, size_t n_body);

// The class of a variable of a canonical region (see the top of this file).
enum class ParallelClass { Shared, Private, FirstPrivate, LiveOut };

// The class the `OMPPrivate`, `OMPFirstPrivate` and `OMPLiveOut` clauses of
// `region` give each variable they name, by its symbol past any external
// symbol. A variable the map does not hold is Shared.
std::map<ASR::symbol_t*, ParallelClass> parallel_region_classes(
    const ASR::OMPRegion_t &region);

// The arrays of unspecified locality the body of the parallel loop
// `region` (`work`) in `scope` defines that are temporaries of an
// iteration, Private or FirstPrivate: two iterations may define the same
// element, and nothing reads the array once the loop has run. A Private
// one every iteration that accesses it defines whole first. Every other
// array is Shared. `enclosing_assoc_map` is what
// parallel_enclosing_associates gives for `scope`.
std::map<ASR::symbol_t*, ParallelClass> parallel_array_classes(
    SymbolTable *scope, const ASR::OMPRegion_t &region,
    const ParallelLoopNest &work,
    const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map);

void pass_parallel_locality(Allocator &al, ASR::TranslationUnit_t &unit,
    const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_PARALLEL_LOCALITY_H
