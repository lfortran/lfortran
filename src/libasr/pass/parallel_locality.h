#ifndef LIBASR_PASS_PARALLEL_LOCALITY_H
#define LIBASR_PASS_PARALLEL_LOCALITY_H

#include <functional>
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
 * its variables are private only where the source said so, or OpenMP
 * predetermines it for a construct the source wrote. Every other
 * variable has unspecified locality, and what the loop may then do with it
 * is what Fortran 2018, 11.1.7.5 says for DO CONCURRENT: a variable that
 * more than one iteration defines is, in every iteration that references
 * it, defined before the reference, and it is undefined once the loop has
 * run; a variable only one iteration defines keeps the value that
 * iteration gave it. A region that came from a directive says the same of
 * its iterations (`OMPIndependent`: no iteration depends on another). What
 * OpenMP predetermines beyond that, that the index of a sequential loop
 * inside a `parallel`, `teams` or task generating construct is private in
 * it, is an `OMPPrivate` clause of the region, whether the region was made
 * from that construct or inside it. So it is read the same way, and no
 * consumer asks which one a region was.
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
 * before this pass. So does one a copy would not follow: one that shares
 * its storage with another variable (an EQUIVALENCE), and one a statement
 * of the body defines in a way after which no store back can be placed
 * (parallel_stmt_definitions). Which variables a statement may define is
 * said in one place, parallel_stmt_definitions, which the classification,
 * the store back of the host threads and the write back of the device all
 * read, so that what one of them takes a copy of the others store back.
 *
 * A region the host threads run inside another region (an inner
 * `do concurrent` of an `!$omp parallel do`, or a loop in an
 * `!$omp parallel`, `sections` or `task`) is left alone: it gets no clause
 * and no new variable, as before this pass. The variables a classification
 * creates would be declared in the scope that holds both regions, where the
 * threads of the outer one would share them. A region the device runs is
 * classified wherever it is: its kernel declares the copies of its threads.
 *
 * Every variable a clause other than a locality or reduction clause names
 * (`shared`, `map`, the chunk size of a schedule) is Shared, and so is
 * every variable of the scope of the region that has no clause; a
 * consumer that creates variables of its own tells them apart from these
 * by whether they existed when it started on the region.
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

// parallel_call_may_define for a function reference.
bool parallel_call_may_define(const ASR::FunctionCall_t &x, size_t i);

// The scalar variable whose own storage a designator that is defined
// defines: `k`, `y`, `y%k`, `y%a%x`, `z%re`, `s(2:3)` or `y%c(i)` for a
// component `c` that is neither allocatable nor a pointer. Nullptr for
// anything else: an array variable, or a part of an allocatable or pointer
// array or component, which is not stored in the variable. With
// `associates` (what parallel_enclosing_associates gives), a name an
// ASSOCIATE gives stands for what it is associated with.
ASR::symbol_t *parallel_defined_variable(ASR::expr_t *designator,
    const std::map<ASR::symbol_t*, ASR::expr_t*> *associates = nullptr);

// How a statement may define a variable (parallel_stmt_definitions).
enum class ParallelDefinition {
    // The target of an assignment or the index of a loop: defined
    // whenever the statement completes.
    Assigned,
    // Another designator the statement defines whenever it completes: an
    // actual argument associated with an `intent(out)` dummy argument, an
    // input item, an `iostat=` or `stat=` specifier, an internal file
    // written to.
    Defined,
    // A designator the statement may define or may leave as it was: an
    // actual argument of a procedure (or of an intrinsic subroutine) that
    // may define it, an `iomsg=` or `errmsg=` specifier.
    MayDefine,
    // A variable the statement may define in a way no store after it can
    // follow: through a pointer association, an allocation, an input item
    // of an implied DO, a function reference in the expression of a
    // construct that decides which statements run, or any statement of a
    // kind not listed in parallel_stmt_definitions.
    Untracked,
};

// Whether what a statement defines is the index of a loop: of a DO loop,
// or of a DO CONCURRENT or FORALL, whose index is a construct entity
// (Fortran 2018, 19.4) that leaves the variable of the same name alone.
enum class ParallelIndex { None, Loop, Construct };

// One designator, or variable, a statement may define.
struct ParallelDefinitionSite {
    ParallelDefinition how;
    // What is defined; nullptr for Untracked.
    ASR::expr_t *designator;
    // For Untracked, the variable, as the statement names it.
    ASR::symbol_t *variable;
    // Whether an element designator may stand for the sequence of
    // elements that starts with it: an actual argument associated with an
    // array dummy argument, or with one that is not known.
    bool sequence;
    ParallelIndex index;
};

// The single place that says which variables a statement may define, and
// how. Every reader that needs to know agrees through it: the
// classification of a canonical region (ParallelDefinedCollector,
// parallel_array_classes), the store back of the host threads
// (openmp.cpp, LiveOutStoreBack) and the write back of the device
// (GpuLiveoutWriteBack). `note` is called for what `s` itself may define,
// not for what the statements nested in it (the body of an IF or a loop,
// of a BLOCK) define, which are statements of their own. Every kind of
// statement in ASR.asdl is either listed in the function or counts as
// defining, in an untracked way, every variable it names. A designator the
// program cannot define at all -- a part of an intent(in) dummy argument,
// of a named constant, or of a protected module variable used outside its
// module -- is never noted: a procedure it is handed to as the actual
// argument of a dummy argument with no intent leaves it alone.
void parallel_stmt_definitions(const ASR::stmt_t &s,
    const std::function<void(const ParallelDefinitionSite&)> &note);

// The indices of the DO and DO CONCURRENT loops around the parallel loop
// `region` in the procedure (or main program) that holds `scope`. The
// program cannot define one while its loop runs, so a procedure the loop
// hands one to leaves it alone (ParallelDefinedCollector::undefinable).
std::set<ASR::symbol_t*> parallel_enclosing_loop_indices(
    const ASR::OMPRegion_t &region, SymbolTable *scope);

// Whether a scalar that held `before` holds a different value `after`:
// `after /= before`, except that a NaN that stays a NaN is not a change.
// For a store back after a statement that may define a variable or leave
// it alone (ParallelDefinition::MayDefine): a thread that left it alone
// must not store the value its copy had over what the iteration that
// defined it stored. A zero that changes sign compares equal and is not
// stored. Code compiled with fast math assumes there is no NaN, and may
// then take a NaN left as it was for a change.
ASR::expr_t *parallel_value_changed(Allocator &al, const Location &loc,
    ASR::expr_t *after, ASR::expr_t *before);

// The variables that share storage with another variable, which a private
// copy of one would not follow: the two sides of an EQUIVALENCE, which is
// lowered as a pointer to the storage of the other variable (`GetPointer`)
// set by the statements of the procedure that holds `scope`, or for one in
// a module by the value of the module variable.
std::set<ASR::symbol_t*> parallel_storage_associated(SymbolTable *scope);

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

// BlockBodyWalkVisitor for a visitor that overrides visit_stmt: the
// statements of a BLOCK or ASSOCIATE construct are visited through that
// override too, as all other statements are (BlockBodyWalkVisitor visits
// them through its own visit_stmt).
template <class StructType>
class ParallelStmtWalkVisitor :
        public ASRUtils::BlockBodyWalkVisitor<StructType> {
public:
    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::Block_t>(*s)) return;
        ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(s);
        for (size_t i = 0; i < block->n_body; i++) {
            static_cast<StructType*>(this)->visit_stmt(*block->m_body[i]);
        }
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::AssociateBlock_t>(*s)) return;
        ASR::AssociateBlock_t *block =
            ASR::down_cast<ASR::AssociateBlock_t>(s);
        for (size_t i = 0; i < block->n_body; i++) {
            static_cast<StructType*>(this)->visit_stmt(*block->m_body[i]);
        }
    }
};

// Collects, by name, the variables the statements of a parallel loop body
// may define, as parallel_stmt_definitions reports them: what the body
// assigns, the indices of the loops in it included (those of DO CONCURRENT
// loops also apart), what it may define through a procedure, and what it
// defines in a way no store back can follow. Scalars and arrays alike; a
// local of a BLOCK or ASSOCIATE in the body is the iteration's own and is
// left out.
class ParallelDefinedCollector :
        public ParallelStmtWalkVisitor<ParallelDefinedCollector> {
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
    // What a statement of the body may define in a way no store back can
    // follow (ParallelDefinition::Untracked). Such a variable gets no
    // private copy.
    std::set<std::string> untracked;
    // The names the ASSOCIATE constructs around the loop give, with what
    // each stands for (parallel_enclosing_associates), when the body is
    // read as the consumer that resolves them sees it: a definition of
    // such a name is one of what it stands for.
    const std::map<ASR::symbol_t*, ASR::expr_t*> *associates = nullptr;
    // Variables the body cannot define although a statement of it may
    // seem to: the indices of the loops around the loop
    // (parallel_enclosing_loop_indices), handed to a procedure.
    std::set<ASR::symbol_t*> undefinable;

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

    // What each statement may define (parallel_stmt_definitions). A
    // statement that is a part of another one (the call of a defined
    // assignment) is visited as well; what it defines is that statement's
    // too.
    void visit_stmt(const ASR::stmt_t &x) {
        parallel_stmt_definitions(x, [&](const ParallelDefinitionSite &d) {
            switch (d.how) {
                case ParallelDefinition::Assigned:
                    if (d.index != ParallelIndex::None) {
                        note_index(d.designator,
                            d.index == ParallelIndex::Construct);
                    } else {
                        note(parallel_defined_variable(d.designator,
                            associates));
                    }
                    break;
                case ParallelDefinition::Defined:
                case ParallelDefinition::MayDefine: {
                    ASR::symbol_t *v = parallel_defined_variable(
                        d.designator, associates);
                    if (v && undefinable.count(
                            ASRUtils::symbol_get_past_external(v))) {
                        break;
                    }
                    note(v, may_define);
                    break;
                }
                case ParallelDefinition::Untracked: {
                    auto it = associates ? associates->find(d.variable)
                        : std::map<ASR::symbol_t*, ASR::expr_t*>
                            ::const_iterator();
                    if (associates == nullptr || it == associates->end()) {
                        note(d.variable, untracked);
                        break;
                    }
                    // Every variable what the name stands for names.
                    std::set<ASR::symbol_t*> named;
                    VarSymbolCollector c(named);
                    c.visit_expr(*it->second);
                    for (ASR::symbol_t *s : named) note(s, untracked);
                    break;
                }
            }
        });
        ASRUtils::BlockBodyWalkVisitor<ParallelDefinedCollector>
            ::visit_stmt(x);
    }
};

// Collects all variable names referenced in a set of statements, except
// in the parallel loop `skip`. Used to determine which variables are live
// after that loop. Besides the statements themselves, a statement reads
// what is not written in it: a BLOCK or ASSOCIATE construct evaluates the
// declarations of its entities on entry (array bounds, character lengths,
// initial values), and a namelist input/output statement accesses every
// variable of the group. Visiting a procedure visits its declarations as
// well (the walk of its symbol table); the construct symbols there are
// left to the statements that enter them.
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
    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s != nullptr && ASR::is_a<ASR::Block_t>(*s)) {
            declarations(ASR::down_cast<ASR::Block_t>(s)->m_symtab);
        }
        ASRUtils::BlockBodyWalkVisitor<PostLoopVarCollector>
            ::visit_BlockCall(x);
    }
    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s != nullptr && ASR::is_a<ASR::AssociateBlock_t>(*s)) {
            declarations(ASR::down_cast<ASR::AssociateBlock_t>(s)->m_symtab);
        }
        ASRUtils::BlockBodyWalkVisitor<PostLoopVarCollector>
            ::visit_AssociateBlockCall(x);
    }
    void visit_Block(const ASR::Block_t &) {}
    void visit_AssociateBlock(const ASR::AssociateBlock_t &) {}
    void visit_FileRead(const ASR::FileRead_t &x) {
        namelist(x.m_nml);
        ASR::BaseWalkVisitor<PostLoopVarCollector>::visit_FileRead(x);
    }
    void visit_FileWrite(const ASR::FileWrite_t &x) {
        namelist(x.m_nml);
        ASR::BaseWalkVisitor<PostLoopVarCollector>::visit_FileWrite(x);
    }

private:
    void declarations(SymbolTable *scope) {
        for (auto &item : scope->get_scope()) visit_symbol(*item.second);
    }
    void namelist(ASR::symbol_t *nml) {
        if (nml == nullptr) return;
        ASR::symbol_t *group = ASRUtils::symbol_get_past_external(nml);
        if (!ASR::is_a<ASR::Namelist_t>(*group)) return;
        ASR::Namelist_t *g = ASR::down_cast<ASR::Namelist_t>(group);
        for (size_t i = 0; i < g->n_var_list; i++) {
            referenced_vars.insert(ASRUtils::symbol_name(g->m_var_list[i]));
        }
    }
};

// The names of the variables that may be referenced once the parallel
// loop `loop` has run: by a statement of the procedure (or main program)
// that holds it -- the statements after it, in the statement list that
// holds it and in each construct around it, and every other statement of
// a loop around it, which can run again -- or by a procedure it contains,
// which a later statement may call. What such a statement or procedure
// evaluates without naming it counts too (PostLoopVarCollector), and so
// does what an associate name of an ASSOCIATE construct around the loop
// stands for, when the name is referenced. When the procedure has a GO TO,
// which can run any statement again, `everything` is set instead.
std::set<std::string> parallel_names_referenced_after_loop(
    const ASR::OMPRegion_t &loop, SymbolTable *scope, bool &everything);

// Whether the value a parallel loop in `scope` gives the variable `sym`
// can be read once the procedure (or main program) holding the loop has
// returned, or by another procedure: it is a dummy argument or the
// function result, it is saved, it is in a common block, it belongs to a
// module or to a host procedure, or it has the target, volatile or
// asynchronous attribute. A local pointer is not, by itself.
bool parallel_visible_outside_procedure(ASR::symbol_t *sym, SymbolTable *scope);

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

// Whether an ASSOCIATE construct around the statements of `scope` names the
// variable `sym`, so that a copy of it would not be what the construct's
// name stands for: `sym` is an associate name, or what one stands for
// (`enclosing_assoc_map`, from parallel_enclosing_associates) may access
// its value. Asking about its shape (`m => size(w)`) does not. The
// classification of the arrays of a loop (parallel_array_classes) and the
// device (gpu_private_array_decline) both ask this.
bool parallel_named_by_associates(ASR::symbol_t *sym, SymbolTable *scope,
    const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map);

// The variables of `names` whose value may be read on entry to the loop
// `region` (`work`), by an iteration that reads it before assigning it, or
// when the loop ends, by a statement run after it before something defines
// all of it again: every array, and every scalar the reading cannot follow.
std::set<std::string> parallel_scalars_read_after_region(
    SymbolTable *scope, const ASR::OMPRegion_t &region,
    const ParallelLoopNest &work, const std::set<std::string> &names,
    const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map);

// The scalars of `names` the loop `region` (`work`) in `scope` defines
// whose value may be read once it has run: a statement that can run after
// it names them (parallel_names_referenced_after_loop) or they are visible
// outside the procedure (parallel_visible_outside_procedure), unless the
// reading of what runs after the loop shows that nothing reads the value
// (parallel_scalars_read_after_region). These are the LiveOut ones.
std::set<std::string> parallel_live_scalars(SymbolTable *scope,
    const ASR::OMPRegion_t &region, const ParallelLoopNest &work,
    const std::set<std::string> &names,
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
// symbol, and Shared for what any other clause but a reduction names. A
// variable the map does not hold is Shared as well, unless the consumer
// created it after this pass.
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
