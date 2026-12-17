#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/diagnostics.h>
#include <libasr/pass/gpu_decline.h>
#include <libasr/pass/parallel_canonicalize.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/stmt_walk_visitor.h>

#include <map>
#include <set>
#include <vector>

namespace LCompilers {

/*
 * Canonicalizes every parallel loop, however it was written, into one
 * `OMPRegion`.
 *
 * An `!$omp target teams distribute parallel do` region, an `!$omp parallel
 * do` region and a `do concurrent` loop describe the same thing: an iteration
 * space, the data it reads and writes, and the reductions it performs. This
 * pass says all three the same way, so every lowering below it -- the device
 * offload, the host threads, the single thread -- reads one construct and
 * never asks which one the loop came from.
 *
 * The canonical form is a contract. Exactly one `OMPRegion`, of kind
 * `ParallelDo`, whose clauses are the data environment of the whole
 * construct, and whose body is one perfectly nested loop nest, as deep as
 * `collapse` says. No `target`, `teams` or `distribute` wrapper survives, and
 * a region that was one carries `OMPTargetRequested` instead, so a loop that
 * misses the device can still say the source had asked for one. Every
 * canonical region asserts `OMPIndependent`: that is what each of the three
 * constructs says about its iterations, and it is what tells the passes below
 * that this region, and no other, is a parallel loop they may choose a
 * lowering for.
 *
 * Converts:
 *      !$omp target map(tofrom: a, b)
 *      !$omp teams
 *      !$omp distribute parallel do
 *      do i = 1, n
 *          a(i) = b(i)
 *      end do
 * and:
 *      do concurrent (i = 1:n) shared(a, b)
 *          a(i) = b(i)
 *      end do
 *
 * both to:
 *      !$omp parallel do shared(a, b) independent
 *      do i = 1, n
 *          a(i) = b(i)
 *      end do
 *
 * The region is left `ExecAuto`; the dispatch pass that runs next decides who
 * runs its iterations.
 *
 * A `target` region is always canonicalized, because no lowering below this
 * pass knows what a target region is. A loop construct that does not mention
 * a device is only canonicalized when the compiler was asked to offload those
 * too, since `!$omp parallel do` asks for host threads and the OpenMP pass
 * already lowers the full clause set onto them.
 *
 * A region this pass declines is left exactly as it was, so the OpenMP pass
 * still gets its chance at it, and no pass below mistakes it for a loop it
 * may run somewhere else. `pass_flatten_omp_regions` below runs after that
 * pass and unwraps whatever is left, so an unsupported construct runs
 * serially rather than reaching a code generator that cannot lower it.
 */

// The constructs that may sit between the outermost region and the loop it
// runs. `Teams` and `Parallel` only open a data environment, so they are
// peeled but do not on their own make the loop below them a parallel one;
// the rest distribute the iterations and do.
static bool is_parallel_loop_region(ASR::omp_region_typeType region) {
    switch (region) {
        case ASR::omp_region_typeType::Teams:
        case ASR::omp_region_typeType::Parallel:
        case ASR::omp_region_typeType::Do:
        case ASR::omp_region_typeType::Simd:
        case ASR::omp_region_typeType::ParallelDo:
        case ASR::omp_region_typeType::Distribute:
        case ASR::omp_region_typeType::TeamsDistribute:
        case ASR::omp_region_typeType::DistributeParallelDo:
            return true;
        default:
            return false;
    }
}

static bool distributes_iterations(ASR::omp_region_typeType region) {
    switch (region) {
        case ASR::omp_region_typeType::Do:
        case ASR::omp_region_typeType::Simd:
        case ASR::omp_region_typeType::ParallelDo:
        case ASR::omp_region_typeType::Distribute:
        case ASR::omp_region_typeType::TeamsDistribute:
        case ASR::omp_region_typeType::DistributeParallelDo:
            return true;
        default:
            return false;
    }
}

// The constructs inside which OpenMP predetermines the index of a loop to
// be private (OpenMP 5.2, 5.1.1): the iteration variable of a sequential
// loop in a `parallel`, `teams` or task generating construct (`task`,
// `taskloop`, `target`) is private in the innermost such construct, and so
// is the index of an implied DO, a FORALL and a DO CONCURRENT. A
// worksharing construct on its own (`do`, `simd`, `distribute`, `sections`,
// `single`) runs on the threads of a construct around it, whose rule
// applies: the pass looks for that construct among the regions it declined
// around the loop.
static bool privatizes_loop_indices(ASR::omp_region_typeType region) {
    switch (region) {
        case ASR::omp_region_typeType::Target:
        case ASR::omp_region_typeType::Task:
        case ASR::omp_region_typeType::Taskloop:
        case ASR::omp_region_typeType::Teams:
        case ASR::omp_region_typeType::Parallel:
        case ASR::omp_region_typeType::ParallelDo:
        case ASR::omp_region_typeType::ParallelSections:
        case ASR::omp_region_typeType::TeamsDistribute:
        case ASR::omp_region_typeType::DistributeParallelDo:
            return true;
        default:
            return false;
    }
}

bool omp_region_has_clause(const ASR::OMPRegion_t &x,
        ASR::omp_clauseType clause) {
    for (size_t i = 0; i < x.n_clauses; i++) {
        if (x.m_clauses[i]->type == clause) return true;
    }
    return false;
}

// How many of the loops below the region make up the one iteration space it
// partitions. A region that says nothing partitions the outermost loop.
static int64_t collapse_count(ASR::omp_clause_t **clauses, size_t n_clauses) {
    int64_t collapse = 1;
    for (size_t i = 0; i < n_clauses; i++) {
        if (clauses[i]->type != ASR::omp_clauseType::OMPCollapse) continue;
        ASR::OMPCollapse_t *c = ASR::down_cast<ASR::OMPCollapse_t>(clauses[i]);
        int64_t n = 1;
        if (ASRUtils::extract_value(ASRUtils::expr_value(c->m_count), n)) {
            collapse = n;
        }
    }
    return collapse;
}

// Walks `collapse` levels down a loop nest, collecting the loop of each
// level and the statements the innermost one runs. The levels have to be
// perfectly nested, since together they are one iteration space.
static bool descend_loop_nest(ASR::stmt_t *loop, int64_t collapse,
        ParallelLoopNest &nest, const char *&why) {
    nest.loops.clear();
    for (int64_t level = 0; level < collapse; level++) {
        if (!ASR::is_a<ASR::DoLoop_t>(*loop)) {
            why = "the loop nest is shallower than the collapse count";
            return false;
        }
        ASR::DoLoop_t *dl = ASR::down_cast<ASR::DoLoop_t>(loop);
        nest.loops.push_back(dl);
        nest.body = dl->m_body;
        nest.n_body = dl->n_body;
        if (level + 1 < collapse) {
            if (dl->n_body != 1) {
                why = "the collapsed loops are not perfectly nested";
                return false;
            }
            loop = dl->m_body[0];
        }
    }
    return true;
}

bool parallel_loop_nest_of(ASR::stmt_t *loop, int64_t collapse,
        ParallelLoopNest &nest) {
    const char *why = nullptr;
    return descend_loop_nest(loop, collapse, nest, why);
}

int64_t parallel_collapse_count(const ASR::OMPRegion_t &x) {
    return collapse_count(x.m_clauses, x.n_clauses);
}

bool parallel_loop_nest(const ASR::OMPRegion_t &x, ParallelLoopNest &nest) {
    if (x.m_region != ASR::omp_region_typeType::ParallelDo) return false;
    if (x.n_body != 1) return false;
    const char *why = nullptr;
    return descend_loop_nest(x.m_body[0],
        collapse_count(x.m_clauses, x.n_clauses), nest, why);
}

// Builds the one region every lowering below reads. The data environment of
// the whole construct arrives here already merged; what is left is to say it
// in the clauses the canonical form is written in.
static ASR::stmt_t *make_canonical_region(Allocator &al, const Location &loc,
        ASR::expr_t **shared, size_t n_shared,
        ASR::expr_t **local, size_t n_local,
        ASR::reduction_expr_t *reduction, size_t n_reduction,
        int64_t collapse, ASR::omp_clause_t **kept, size_t n_kept,
        bool target_requested, ASR::stmt_t *loop,
        ASR::exec_targetType exec_target) {
    Vec<ASR::omp_clause_t*> clauses;
    clauses.reserve(al, 5 + n_reduction + n_kept);

    // What each of the three constructs asserts about its iterations, and
    // what an `!$omp parallel do` on its own does not say: no iteration
    // depends on another.
    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
        ASR::make_OMPIndependent_t(al, loc)));
    if (target_requested) {
        clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
            ASR::make_OMPTargetRequested_t(al, loc)));
    }
    if (n_shared > 0) {
        clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
            ASR::make_OMPShared_t(al, loc, shared, n_shared)));
    }
    if (n_local > 0) {
        clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
            ASR::make_OMPPrivate_t(al, loc, local, n_local)));
    }
    // One clause per reduction, since each names its own operator.
    for (size_t i = 0; i < n_reduction; i++) {
        Vec<ASR::expr_t*> vars;
        vars.reserve(al, 1);
        vars.push_back(al, reduction[i].m_arg);
        clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
            ASR::make_OMPReduction_t(al, loc, reduction[i].m_op,
                vars.p, vars.n)));
    }
    // Every index of the iteration space that is partitioned is named here,
    // or only the outermost loop would be.
    if (collapse > 1) {
        ASR::expr_t *count = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, loc, collapse,
            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
        clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
            ASR::make_OMPCollapse_t(al, loc, count)));
    }
    // Everything the construct said that the canonical form does not
    // rewrite -- how many threads to run it on, how to schedule it -- is
    // carried over untouched, for whichever lowering can honour it.
    for (size_t i = 0; i < n_kept; i++) {
        clauses.push_back(al, kept[i]);
    }

    Vec<ASR::stmt_t*> body;
    body.reserve(al, 1);
    body.push_back(al, loop);
    return ASRUtils::STMT(ASR::make_OMPRegion_t(al, loc,
        ASR::omp_region_typeType::ParallelDo, clauses.p, clauses.n,
        body.p, body.n, exec_target));
}

// Whether an expression of a loop head calls nothing, so that evaluating it
// costs no more than the loop it bounds.
static bool loop_bound_is_inert(ASR::expr_t *e) {
    if (e == nullptr) return true;
    PassUtils::FunctionCallFinder finder;
    finder.visit_expr(*e);
    return !finder.found;
}

static bool loop_heads_are_inert(const ASR::do_loop_head_t *heads,
        size_t n_heads) {
    for (size_t i = 0; i < n_heads; i++) {
        if (!loop_bound_is_inert(heads[i].m_start) ||
                !loop_bound_is_inert(heads[i].m_end) ||
                !loop_bound_is_inert(heads[i].m_increment)) {
            return false;
        }
    }
    return true;
}

// Whether running these statements does nothing: there are none, or each is
// a loop whose head calls nothing and whose body again does nothing.
static bool statements_do_nothing(ASR::stmt_t **body, size_t n_body) {
    for (size_t i = 0; i < n_body; i++) {
        ASR::stmt_t *s = body[i];
        if (ASR::is_a<ASR::DoLoop_t>(*s)) {
            ASR::DoLoop_t *loop = ASR::down_cast<ASR::DoLoop_t>(s);
            if (loop->n_orelse > 0 ||
                    !loop_heads_are_inert(&loop->m_head, 1) ||
                    !statements_do_nothing(loop->m_body, loop->n_body)) {
                return false;
            }
        } else if (ASR::is_a<ASR::DoConcurrentLoop_t>(*s)) {
            ASR::DoConcurrentLoop_t *loop =
                ASR::down_cast<ASR::DoConcurrentLoop_t>(s);
            if (!loop_heads_are_inert(loop->m_head, loop->n_head) ||
                    !statements_do_nothing(loop->m_body, loop->n_body)) {
                return false;
            }
        } else {
            return false;
        }
    }
    return true;
}

// Whether an OpenMP region is left anywhere under a statement. A region
// inside the loop body -- a `critical` section, a `barrier` -- says the
// iterations synchronize with each other, which is the opposite of what a
// parallel loop asserts, so such a loop is not canonicalized.
class NestedRegionFinder : public ASR::BaseWalkVisitor<NestedRegionFinder>
{
public:
    bool found = false;

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        found = true;
        ASR::BaseWalkVisitor<NestedRegionFinder>::visit_OMPRegion(x);
    }
};

// The BLOCK and ASSOCIATE constructs a statement runs, however deeply they
// are nested in it.
class NestedConstructCollector :
    public ASRUtils::BlockBodyWalkVisitor<NestedConstructCollector>
{
public:
    std::set<ASR::symbol_t*> &constructs;

    explicit NestedConstructCollector(std::set<ASR::symbol_t*> &constructs_) :
        constructs(constructs_) {}

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        constructs.insert(ASRUtils::symbol_get_past_external(x.m_m));
        BlockBodyWalkVisitor::visit_BlockCall(x);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        constructs.insert(ASRUtils::symbol_get_past_external(x.m_m));
        BlockBodyWalkVisitor::visit_AssociateBlockCall(x);
    }
};

// The variables the statements use as the index of a loop they contain,
// however deeply: of a DO, a DO CONCURRENT or a FORALL, and of an implied
// DO of an input/output list or an array constructor.
class LoopIndexCollector :
    public ASRUtils::BlockBodyWalkVisitor<LoopIndexCollector>
{
public:
    std::vector<ASR::symbol_t*> &indices;

    explicit LoopIndexCollector(std::vector<ASR::symbol_t*> &indices_) :
        indices(indices_) {}

    void index(ASR::expr_t *v) {
        if (v != nullptr && ASR::is_a<ASR::Var_t>(*v)) {
            indices.push_back(ASR::down_cast<ASR::Var_t>(v)->m_v);
        }
    }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        index(x.m_head.m_v);
        BlockBodyWalkVisitor::visit_DoLoop(x);
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        for (size_t i = 0; i < x.n_head; i++) index(x.m_head[i].m_v);
        BlockBodyWalkVisitor::visit_DoConcurrentLoop(x);
    }

    void visit_ForAllSingle(const ASR::ForAllSingle_t &x) {
        index(x.m_head.m_v);
        BlockBodyWalkVisitor::visit_ForAllSingle(x);
    }

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
        index(x.m_var);
        BlockBodyWalkVisitor::visit_ImpliedDoLoop(x);
    }
};

// Unwraps every OpenMP region of a subtree, leaving the statements they
// contained. This runs after the OpenMP pass, so a region reaching it is one
// no lowering claimed; without this it would reach a code generator that has
// no lowering for it either.
class OMPRegionFlattener : public ASR::StatementWalkVisitor<OMPRegionFlattener>
{
public:
    const PassOptions &pass_options;

    OMPRegionFlattener(Allocator &al, const PassOptions &pass_options_) :
        StatementWalkVisitor(al), pass_options(pass_options_) {
    }

    void visit_Function(const ASR::Function_t &x) {
        // The body of a procedure defined elsewhere was intentionally skipped
        // by the OpenMP pass here and is lowered where it is defined.
        if (pass_options.skip_bodies_defined_elsewhere
                && ASRUtils::is_defined_elsewhere(x)) {
            return;
        }
        ASR::StatementWalkVisitor<OMPRegionFlattener>::visit_Function(x);
    }

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        if (pass_options.openmp && x.m_region == ASR::omp_region_typeType::Atomic) {
            // Lock-free atomic update left by the OpenMP pass for the backend.
            return;
        }
        // A region that asserts its iterations are independent of one
        // another computes the same result whatever runs them, one thread
        // included, so unwrapping it is a lowering of the construct rather
        // than a failure to lower it, and there is nothing to warn about.
        if (pass_options.diagnostics != nullptr &&
                !omp_region_has_clause(x,
                    ASR::omp_clauseType::OMPIndependent)) {
            pass_options.diagnostics->message_label(
                "openmp construct not supported, its statements run serially",
                {x.base.base.loc}, "no lowering claimed this region",
                diag::Level::Warning, diag::Stage::ASRPass);
        }
        ASR::OMPRegion_t &xx = const_cast<ASR::OMPRegion_t&>(x);
        transform_stmts(xx.m_body, xx.n_body);
        if (xx.n_body == 0) {
            remove_original_stmt = true;
            return;
        }
        pass_result.reserve(al, xx.n_body);
        for (size_t i = 0; i < xx.n_body; i++) {
            pass_result.push_back(al, xx.m_body[i]);
        }
    }
};

class ParallelCanonicalizeVisitor :
    public ASR::StatementWalkVisitor<ParallelCanonicalizeVisitor>
{
public:
    const PassOptions &pass_options;
    // What the selected device can do. Only whether one was selected at all
    // matters here: this pass says every parallel loop the same way, whichever
    // device is going to be asked to run it.
    const GpuDeviceCapabilities device_caps;
    // Whether a loop construct that does not name a device may be
    // canonicalized as well.
    bool offload_omp_loops;
    // The BLOCK and ASSOCIATE constructs inside a loop that became a region.
    std::set<ASR::symbol_t*> constructs_in_regions;
    // A region this pass declined, around the statements it walks: whether
    // OpenMP makes the loop indices inside it private, the variables its
    // private, firstprivate and lastprivate clauses name, and those its
    // shared and reduction clauses name.
    struct EnclosingConstruct {
        bool privatizes;
        std::set<ASR::symbol_t*> named_private;
        std::set<ASR::symbol_t*> named_shared;
    };
    // The declined regions the statement being walked is lexically inside,
    // outermost first.
    std::vector<EnclosingConstruct> enclosing;
    // The declined regions around each BLOCK or ASSOCIATE run inside one,
    // since its statements are walked later, from the symbol table.
    std::map<ASR::symbol_t*, std::vector<EnclosingConstruct>>
        construct_enclosing;

    ParallelCanonicalizeVisitor(Allocator &al, const PassOptions &pass_options_) :
        StatementWalkVisitor(al), pass_options(pass_options_),
        device_caps(gpu_device_capabilities(pass_options_)) {
        offload_omp_loops = device_caps.device_selected() &&
            pass_options.gpu_offload_omp_loops;
    }

    // A region that cannot be canonicalized still has to run, so it is left
    // as it was and the reason it missed the device is reported. Only a
    // compilation that asked for a device wanted to hear this.
    void report_not_offloaded(const Location &loc, const std::string &why) {
        if (pass_options.diagnostics == nullptr) return;
        if (!device_caps.device_selected()) return;
        pass_options.diagnostics->message_label(
            "omp parallel loop not offloaded to the GPU, "
            "it runs on the CPU instead",
            {loc}, why,
            diag::Level::Warning, diag::Stage::ASRPass);
    }

    void collect_clauses(ASR::omp_clause_t **clauses, size_t n_clauses,
            Vec<ASR::expr_t*> &shared, Vec<ASR::expr_t*> &local,
            Vec<ASR::reduction_expr_t> &reduction,
            Vec<ASR::omp_clause_t*> &kept,
            std::set<ASR::symbol_t*> &seen_shared,
            std::set<ASR::symbol_t*> &data_sharing, int64_t &collapse,
            bool &has_private_copy) {
        for (size_t i = 0; i < n_clauses; i++) {
            switch (clauses[i]->type) {
                // The direction of a `map` clause is not used yet: every
                // buffer of a launch is copied both ways, which is a
                // superset of `tofrom`. Only the variables matter here.
                case ASR::omp_clauseType::OMPMap: {
                    ASR::OMPMap_t *m = ASR::down_cast<ASR::OMPMap_t>(clauses[i]);
                    add_shared(m->m_vars, m->n_vars, shared, seen_shared);
                    break;
                }
                case ASR::omp_clauseType::OMPShared: {
                    ASR::OMPShared_t *s = ASR::down_cast<ASR::OMPShared_t>(clauses[i]);
                    add_shared(s->m_vars, s->n_vars, shared, seen_shared);
                    add_named(s->m_vars, s->n_vars, data_sharing);
                    break;
                }
                case ASR::omp_clauseType::OMPPrivate: {
                    ASR::OMPPrivate_t *p = ASR::down_cast<ASR::OMPPrivate_t>(clauses[i]);
                    for (size_t j = 0; j < p->n_vars; j++) {
                        local.push_back(al, p->m_vars[j]);
                    }
                    add_named(p->m_vars, p->n_vars, data_sharing);
                    break;
                }
                case ASR::omp_clauseType::OMPReduction: {
                    ASR::OMPReduction_t *r = ASR::down_cast<ASR::OMPReduction_t>(clauses[i]);
                    add_named(r->m_vars, r->n_vars, data_sharing);
                    for (size_t j = 0; j < r->n_vars; j++) {
                        ASR::reduction_expr_t red;
                        red.loc = clauses[i]->base.loc;
                        red.m_op = r->m_operator;
                        red.m_arg = r->m_vars[j];
                        reduction.push_back(al, red);
                    }
                    break;
                }
                // A parallel loop has no way to say that a variable starts
                // each iteration at the value it had outside the loop, or
                // that the last iteration writes its value back.
                case ASR::omp_clauseType::OMPFirstPrivate:
                case ASR::omp_clauseType::OMPLastPrivate: {
                    has_private_copy = true;
                    break;
                }
                case ASR::omp_clauseType::OMPCollapse: {
                    ASR::OMPCollapse_t *c = ASR::down_cast<ASR::OMPCollapse_t>(clauses[i]);
                    int64_t n = 1;
                    if (ASRUtils::extract_value(
                            ASRUtils::expr_value(c->m_count), n)) {
                        collapse = n;
                    }
                    break;
                }
                // A clause the canonical form does not rewrite says
                // something about the construct that a lowering may still
                // honour, so it is carried over as it stands.
                default:
                    kept.push_back(al, clauses[i]);
                    break;
            }
        }
    }

    void add_shared(ASR::expr_t **vars, size_t n_vars,
            Vec<ASR::expr_t*> &shared, std::set<ASR::symbol_t*> &seen) {
        for (size_t i = 0; i < n_vars; i++) {
            if (ASR::is_a<ASR::Var_t>(*vars[i])) {
                ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(vars[i])->m_v;
                if (!seen.insert(sym).second) continue;
            }
            shared.push_back(al, vars[i]);
        }
    }

    static void add_named(ASR::expr_t **vars, size_t n_vars,
            std::set<ASR::symbol_t*> &named) {
        for (size_t i = 0; i < n_vars; i++) {
            if (ASR::is_a<ASR::Var_t>(*vars[i])) {
                named.insert(ASR::down_cast<ASR::Var_t>(vars[i])->m_v);
            }
        }
    }

    // Says in a `private` clause what OpenMP predetermines of loop indices
    // that the head of the region does not name: each of `indices` is
    // private in the construct, and the variable outside keeps its value. A
    // variable a data-sharing or reduction clause of the construct names
    // keeps the locality the clause gives it. A `map` clause is not one: the
    // variable it maps is no longer a buffer of the region. A local of a
    // BLOCK or ASSOCIATE in the body is the iteration's already and is not
    // named.
    void privatize_loop_indices(const std::vector<ASR::symbol_t*> &indices,
            const std::set<ASR::symbol_t*> &data_sharing,
            Vec<ASR::expr_t*> &shared, Vec<ASR::expr_t*> &local) {
        std::set<ASR::symbol_t*> privatized;
        for (ASR::symbol_t *sym : indices) {
            if (data_sharing.count(sym) || privatized.count(sym) ||
                    current_scope->resolve_symbol(
                        ASRUtils::symbol_name(sym)) != sym) {
                continue;
            }
            privatized.insert(sym);
            local.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al,
                sym->base.loc, sym)));
        }
        if (privatized.empty()) return;
        Vec<ASR::expr_t*> kept; kept.reserve(al, shared.n);
        for (size_t i = 0; i < shared.n; i++) {
            if (ASR::is_a<ASR::Var_t>(*shared[i]) && privatized.count(
                    ASR::down_cast<ASR::Var_t>(shared[i])->m_v)) {
                continue;
            }
            kept.push_back(al, shared[i]);
        }
        shared = kept;
    }

    // Whether the index `sym` of a loop inside the declined regions around
    // the statement is a private copy there, which the variable outside
    // them never sees. The innermost of the regions that names the variable
    // in a data-sharing clause decides: a `private`, `firstprivate` or
    // `lastprivate` clause makes it a copy, whose value after a loop that
    // defines it in more than one iteration is not defined, and a `shared`
    // or `reduction` clause makes it the variable outside. A region that
    // names it in none, and privatizes loop indices, makes it a copy.
    bool enclosing_privatizes(ASR::symbol_t *sym) {
        for (auto it = enclosing.rbegin(); it != enclosing.rend(); ++it) {
            if (it->named_shared.count(sym)) return false;
            if (it->named_private.count(sym)) return true;
            if (it->privatizes) return true;
        }
        return false;
    }

    // The indices of the loops in `body` that OpenMP makes private: all of
    // them when the region itself privatizes loop indices, and otherwise
    // those the declined regions around it make private.
    void collect_private_loop_indices(ASR::stmt_t **body, size_t n_body,
            bool private_indices, std::vector<ASR::symbol_t*> &result) {
        if (!private_indices && enclosing.empty()) return;
        std::vector<ASR::symbol_t*> indices;
        LoopIndexCollector collector(indices);
        for (size_t i = 0; i < n_body; i++) {
            collector.visit_stmt(*body[i]);
        }
        for (ASR::symbol_t *sym : indices) {
            if (private_indices || enclosing_privatizes(sym)) {
                result.push_back(sym);
            }
        }
    }

    // The index of each partitioned loop is named by the head of that loop,
    // so the `private(i)` an OpenMP loop writes for the same variable says
    // nothing the canonical form does not already say.
    void drop_loop_indices(Vec<ASR::expr_t*> &local,
            const ParallelLoopNest &nest) {
        std::set<ASR::symbol_t*> indices;
        for (size_t i = 0; i < nest.n_heads(); i++) {
            ASR::expr_t *v = nest.head(i).m_v;
            if (v && ASR::is_a<ASR::Var_t>(*v)) {
                indices.insert(ASR::down_cast<ASR::Var_t>(v)->m_v);
            }
        }
        Vec<ASR::expr_t*> kept; kept.reserve(al, local.n);
        for (size_t i = 0; i < local.n; i++) {
            if (ASR::is_a<ASR::Var_t>(*local[i]) &&
                    indices.count(ASR::down_cast<ASR::Var_t>(local[i])->m_v)) {
                continue;
            }
            kept.push_back(al, local[i]);
        }
        local = kept;
    }

    // Whether this pass looks at a region at all. Everything below it knows
    // what a `parallel do` is; nothing below it knows what a `target` is.
    bool is_canonicalization_root(ASR::omp_region_typeType region) {
        if (region == ASR::omp_region_typeType::Target) return true;
        return offload_omp_loops && is_parallel_loop_region(region);
    }

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        // A region that already asserts the independence of its iterations
        // is one this pass produced, and canonicalizing a canonical region
        // says nothing new about it.
        if (!is_canonicalization_root(x.m_region) ||
                omp_region_has_clause(x,
                    ASR::omp_clauseType::OMPIndependent)) {
            decline(x);
            return;
        }

        Vec<ASR::expr_t*> shared; shared.reserve(al, 4);
        Vec<ASR::expr_t*> local; local.reserve(al, 4);
        Vec<ASR::reduction_expr_t> reduction; reduction.reserve(al, 1);
        Vec<ASR::omp_clause_t*> kept; kept.reserve(al, 4);
        std::set<ASR::symbol_t*> seen_shared, data_sharing;
        int64_t collapse = 1;
        bool has_private_copy = false;

        collect_clauses(x.m_clauses, x.n_clauses, shared, local, reduction,
            kept, seen_shared, data_sharing, collapse, has_private_copy);

        // Peel the `teams` / `distribute` / `parallel do` nest, gathering the
        // data environment of every level, until the loop itself is reached.
        ASR::stmt_t **body = x.m_body;
        size_t n_body = x.n_body;
        bool has_loop_construct = distributes_iterations(x.m_region);
        bool private_indices = privatizes_loop_indices(x.m_region);
        while (n_body == 1 && ASR::is_a<ASR::OMPRegion_t>(*body[0])) {
            ASR::OMPRegion_t *inner = ASR::down_cast<ASR::OMPRegion_t>(body[0]);
            if (!is_parallel_loop_region(inner->m_region)) break;
            has_loop_construct |= distributes_iterations(inner->m_region);
            private_indices |= privatizes_loop_indices(inner->m_region);
            collect_clauses(inner->m_clauses, inner->n_clauses, shared, local,
                reduction, kept, seen_shared, data_sharing, collapse,
                has_private_copy);
            body = inner->m_body;
            n_body = inner->n_body;
        }

        if (!has_loop_construct) {
            report_not_offloaded(x.base.base.loc,
                "the region does not distribute a loop over its threads");
            decline(x);
            return;
        }
        if (has_private_copy) {
            report_not_offloaded(x.base.base.loc,
                "a firstprivate or lastprivate variable has no equivalent "
                "in a canonical parallel loop");
            decline(x);
            return;
        }
        if (n_body != 1 || !ASR::is_a<ASR::DoLoop_t>(*body[0])) {
            report_not_offloaded(x.base.base.loc,
                "the region does not contain a single loop nest");
            decline(x);
            return;
        }

        // A collapsed nest is one multi-dimensional iteration space.
        ParallelLoopNest nest;
        const char *why = nullptr;
        if (!descend_loop_nest(body[0], collapse, nest, why)) {
            report_not_offloaded(x.base.base.loc, why);
            decline(x);
            return;
        }
        // The loop indices OpenMP makes private in the construct that the
        // head of the region does not name. Those of the sequential loops in
        // the body of the loops the construct is associated with
        // (`collapse`), when the construct or a declined region around it
        // privatizes loop indices.
        std::vector<ASR::symbol_t*> private_loop_indices;
        collect_private_loop_indices(nest.body, nest.n_body, private_indices,
            private_loop_indices);
        // Only the rectangular prefix of the nest is partitioned; a loop
        // whose bounds read an enclosing index, and the loops inside it,
        // stay sequential loops in the body, which runs the same iterations.
        // Their indices are private as those of every loop the construct is
        // associated with.
        int64_t rectangular = (int64_t)ASRUtils::rectangular_loop_nest_depth(
            nest.loops);
        if (rectangular < collapse) {
            for (int64_t level = rectangular; level < collapse; level++) {
                ASR::expr_t *v = nest.head(level).m_v;
                if (v != nullptr && ASR::is_a<ASR::Var_t>(*v)) {
                    private_loop_indices.push_back(
                        ASR::down_cast<ASR::Var_t>(v)->m_v);
                }
            }
            collapse = rectangular;
            descend_loop_nest(body[0], collapse, nest, why);
        }

        NestedRegionFinder finder;
        for (size_t i = 0; i < nest.n_body; i++) {
            finder.visit_stmt(*nest.body[i]);
        }
        if (finder.found) {
            report_not_offloaded(x.base.base.loc,
                "the iterations synchronize with each other through an "
                "openmp construct in the loop body");
            decline(x);
            return;
        }

        drop_loop_indices(local, nest);
        privatize_loop_indices(private_loop_indices, data_sharing, shared,
            local);
        NestedConstructCollector(constructs_in_regions).visit_stmt(*body[0]);

        pass_result.reserve(al, 1);
        pass_result.push_back(al, make_canonical_region(al, x.base.base.loc,
            shared.p, shared.n, local.p, local.n, reduction.p, reduction.n,
            collapse, kept.p, kept.n,
            x.m_region == ASR::omp_region_typeType::Target, body[0],
            ASR::exec_targetType::ExecAuto));
    }

    // A concurrent loop names all of its indices at once. The canonical
    // region describes the same iteration space as one loop per index, and
    // says with `collapse` how many of them are partitioned.
    ASR::stmt_t *build_loop_nest(const ASR::DoConcurrentLoop_t &x) {
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        for (size_t i = 0; i < x.n_body; i++) {
            body.push_back(al, x.m_body[i]);
        }
        for (size_t i = x.n_head; i > 1; i--) {
            ASR::stmt_t *inner = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al,
                x.base.base.loc, s2c(al, ""), x.m_head[i - 1],
                body.p, body.n, nullptr, 0));
            Vec<ASR::stmt_t*> outer;
            outer.reserve(al, 1);
            outer.push_back(al, inner);
            body = outer;
        }
        return ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, x.base.base.loc,
            s2c(al, ""), x.m_head[0], body.p, body.n, nullptr, 0));
    }

    // Only the outermost loop of a nest of concurrent loops becomes a
    // region. A lowering partitions one iteration space over the threads,
    // and a thread that opened a second partition inside the first would be
    // dividing what it was already given; a concurrent loop left in the body
    // simply runs its iterations in order inside that thread.
    //
    // A concurrent loop whose iterations do nothing is not a parallel loop
    // at all: there is no work to partition, and a lowering would only pay
    // for a launch, a thread team or a copy of the data it names. It is left
    // as it is and runs in order, its heads evaluated as written.
    //
    // Outside OpenMP constructs the region keeps the Fortran rule for its
    // variables. Inside the regions this pass declined, an index of a loop
    // in the body that they make a private copy (`enclosing_privatizes`)
    // is not the variable outside them, which keeps its value, so the
    // region names it in its `private` clause. That holds when the SHARED
    // locality of the loop names it too, and the region then does not name
    // it `shared`: the copy does not receive the value the loop leaves in
    // it, which is defined only when no more than one iteration defines
    // it. A variable the LOCAL or REDUCE locality of the loop names keeps
    // that locality.
    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        if (x.n_head == 0) return;
        if (statements_do_nothing(x.m_body, x.n_body)) return;
        ASR::stmt_t *loop = build_loop_nest(x);
        ParallelLoopNest nest;
        int64_t collapse = (int64_t)x.n_head;
        if (parallel_loop_nest_of(loop, collapse, nest)) {
            collapse = (int64_t)ASRUtils::rectangular_loop_nest_depth(
                nest.loops);
        }
        Vec<ASR::expr_t*> shared; shared.reserve(al, x.n_shared);
        for (size_t i = 0; i < x.n_shared; i++) {
            shared.push_back(al, x.m_shared[i]);
        }
        Vec<ASR::expr_t*> local; local.reserve(al, x.n_local);
        for (size_t i = 0; i < x.n_local; i++) {
            local.push_back(al, x.m_local[i]);
        }
        std::vector<ASR::symbol_t*> private_loop_indices;
        collect_private_loop_indices(x.m_body, x.n_body, false,
            private_loop_indices);
        if (!private_loop_indices.empty()) {
            std::set<ASR::symbol_t*> named;
            add_named(x.m_local, x.n_local, named);
            for (size_t i = 0; i < x.n_reduction; i++) {
                add_named(&x.m_reduction[i].m_arg, 1, named);
            }
            privatize_loop_indices(private_loop_indices, named, shared,
                local);
        }
        NestedConstructCollector(constructs_in_regions).visit_stmt(*loop);
        pass_result.reserve(al, 1);
        pass_result.push_back(al, make_canonical_region(al, x.base.base.loc,
            shared.p, shared.n, local.p, local.n,
            x.m_reduction, x.n_reduction, collapse, nullptr, 0,
            false, loop, ASR::exec_targetType::ExecAuto));
    }

    // A BLOCK or an ASSOCIATE is walked from the symbol table of its scope,
    // not from the statement that runs it, so one inside a loop that became
    // a region is skipped here: its loops are in the body of that region,
    // and are left as they are, as they would be without the construct.
    // The statements of a construct come before the constructs nested in
    // it, so that a loop among them has made its region before they are
    // reached. A construct run inside a declined region is walked inside
    // the regions that were around the statement that runs it.
    template <typename T>
    void visit_construct(const T &x) {
        ASR::symbol_t *sym = const_cast<ASR::symbol_t*>(&x.base);
        if (constructs_in_regions.count(sym)) {
            return;
        }
        T &xx = const_cast<T&>(x);
        SymbolTable *parent_scope = current_scope;
        current_scope = xx.m_symtab;
        std::vector<EnclosingConstruct> parent_enclosing;
        parent_enclosing.swap(enclosing);
        auto it = construct_enclosing.find(sym);
        if (it != construct_enclosing.end()) {
            enclosing = it->second;
        }
        transform_stmts(xx.m_body, xx.n_body);
        for (auto &item : xx.m_symtab->get_scope()) {
            visit_symbol(*item.second);
        }
        enclosing.swap(parent_enclosing);
        current_scope = parent_scope;
    }

    void visit_Block(const ASR::Block_t &x) {
        visit_construct(x);
    }

    void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
        visit_construct(x);
    }

    void record_enclosing(ASR::symbol_t *construct) {
        if (!enclosing.empty()) {
            construct_enclosing[ASRUtils::symbol_get_past_external(
                construct)] = enclosing;
        }
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        record_enclosing(x.m_m);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        record_enclosing(x.m_m);
    }

    // A FORALL is lowered later, by the forall pass, so its body is left as it is.
    void visit_ForAllSingle(const ASR::ForAllSingle_t &/*x*/) {
    }

    // Leaves a region the pass could not canonicalize exactly as it was, so
    // the OpenMP pass still sees the construct the user wrote, and looks
    // inside it for the loops that can be. Those loops are inside the
    // construct, whose rule for the loop indices in it they keep.
    void decline(const ASR::OMPRegion_t &x) {
        EnclosingConstruct construct;
        construct.privatizes = privatizes_loop_indices(x.m_region);
        for (size_t i = 0; i < x.n_clauses; i++) {
            ASR::omp_clause_t *c = x.m_clauses[i];
            switch (c->type) {
                case ASR::omp_clauseType::OMPShared: {
                    ASR::OMPShared_t *s = ASR::down_cast<ASR::OMPShared_t>(c);
                    add_named(s->m_vars, s->n_vars, construct.named_shared);
                    break;
                }
                case ASR::omp_clauseType::OMPPrivate: {
                    ASR::OMPPrivate_t *p = ASR::down_cast<ASR::OMPPrivate_t>(c);
                    add_named(p->m_vars, p->n_vars, construct.named_private);
                    break;
                }
                case ASR::omp_clauseType::OMPFirstPrivate: {
                    ASR::OMPFirstPrivate_t *p =
                        ASR::down_cast<ASR::OMPFirstPrivate_t>(c);
                    add_named(p->m_vars, p->n_vars, construct.named_private);
                    break;
                }
                case ASR::omp_clauseType::OMPLastPrivate: {
                    ASR::OMPLastPrivate_t *p =
                        ASR::down_cast<ASR::OMPLastPrivate_t>(c);
                    add_named(p->m_vars, p->n_vars, construct.named_private);
                    break;
                }
                case ASR::omp_clauseType::OMPReduction: {
                    ASR::OMPReduction_t *r =
                        ASR::down_cast<ASR::OMPReduction_t>(c);
                    add_named(r->m_vars, r->n_vars, construct.named_shared);
                    break;
                }
                default:
                    break;
            }
        }
        enclosing.push_back(construct);
        ASR::ASRPassBaseWalkVisitor<ParallelCanonicalizeVisitor>::visit_OMPRegion(x);
        enclosing.pop_back();
    }
};

void pass_parallel_canonicalize(Allocator &al,
        ASR::TranslationUnit_t &unit, const PassOptions &pass_options) {
    ParallelCanonicalizeVisitor v(al, pass_options);
    v.visit_TranslationUnit(unit);
}

void pass_flatten_omp_regions(Allocator &al, ASR::TranslationUnit_t &unit,
        const PassOptions &pass_options) {
    OMPRegionFlattener v(al, pass_options);
    v.visit_TranslationUnit(unit);
}

} // namespace LCompilers
