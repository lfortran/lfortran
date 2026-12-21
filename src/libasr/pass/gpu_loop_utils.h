#ifndef LIBASR_PASS_GPU_LOOP_UTILS_H
#define LIBASR_PASS_GPU_LOOP_UTILS_H

#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/utils.h>
#include <libasr/pass/gpu_decline.h>

#include <functional>
#include <map>
#include <set>
#include <string>
#include <vector>

namespace LCompilers {

/*
 * Shared pieces of the loop transformations that run on parallel loops
 * assigned to the device before they are offloaded (gpu_loop_fusion.cpp,
 * gpu_index_set_split.cpp): recognizing a loop nest, copying statements
 * while substituting variables, and inlining calls of pure functions into
 * a loop body.
 */

// Which of the transformations run (`--gpu-loop-transforms`).
enum GpuLoopTransform {
    GpuLoopFuse = 1,
    GpuLoopSwap = 2,
    GpuLoopSplit = 4,
    GpuLoopJam = 8,
    GpuLoopSkew = 16,
};
// Only gpu_device_capabilities reads this, into the ParallelLoopTuning of
// a device; a transformation reads the tuning of the region's target.
bool gpu_loop_transform_enabled(const PassOptions &pass_options,
    GpuLoopTransform t);

// Whether `on` holds for the loop tuning (parallel_loop_tuning) of some
// execution target. Where it holds for none, a transformation has no region
// to transform and returns before it looks at the program.
bool parallel_loop_tuning_on_some_target(const PassOptions &pass_options,
    const std::function<bool(const ParallelLoopTuning&)> &on);
// Whether `value` is a valid value of `--gpu-loop-transforms`: `all`,
// `none`, or a comma separated list of the names of the transformations.
// Otherwise `message` says why not.
bool gpu_loop_transforms_valid(const std::string &value,
    std::string &message);

// The parallel loops a transformation keeps for an execution that rarely
// happens (the original loops of a fusion, which run in the last iteration
// of the DO loops around them only): the transformations after it leave
// them as written, so that the offload pipeline still recognizes, for
// example, that they assign an array whole and need not copy it to the
// device first. One run of the transformations (pass_gpu_loop_transforms)
// owns the set and hands it from the fusion to the skewing and the
// splitting.
typedef std::set<ASR::stmt_t*> GpuRarelyRun;

// The parallel loops that time skewing (gpu_time_skew.cpp) runs on a window
// of their outermost dimension: the loop's bounds are host variables that
// hold the intersection of the window with the domain `start` .. `end`,
// the bounds the loop had. Index-set splitting finds the iterations near
// the domain's ends from these, not from the window's. One run of the
// transformations (pass_gpu_loop_transforms) owns the map and hands it from
// the skewing to the splitting.
struct GpuWindow {
    ASR::expr_t *start = nullptr;
    ASR::expr_t *end = nullptr;
};
typedef std::map<ASR::stmt_t*, GpuWindow> GpuWindows;

// The size in bytes of the device's last-level cache, as an integer(8)
// expression: the --gpu-cache-bytes option, or a call of the runtime's
// lfortran_gpu_cache_bytes() (declared in `unit_scope` if needed).
ASR::expr_t *gpu_cache_bytes(Allocator &al, SymbolTable *unit_scope,
    const PassOptions &pass_options, const Location &loc);

// A `do concurrent` nest (or an offloaded `!$omp parallel do`) that the
// dispatch assigned to the device: a ParallelDo OMPRegion whose body is
// `collapse` perfectly nested DO loops of unit step.
struct GpuLoopNest {
    ASR::OMPRegion_t *region = nullptr;
    std::vector<ASR::DoLoop_t*> loops;          // outermost first
    std::vector<ASR::symbol_t*> vars;
    std::vector<ASR::expr_t*> starts, ends;
    std::vector<ASR::symbol_t*> privates;
    ASR::DoLoop_t *innermost() const { return loops.back(); }
    size_t rank() const { return loops.size(); }
    // The position of a loop variable in the nest, or -1.
    int position(ASR::symbol_t *v) const;
};

// Whether `s` is such a nest, of an execution target with some loop
// transformation on (parallel_loop_tuning); only the clauses
// OMPIndependent, OMPCollapse, OMPPrivate and OMPOverwrite are accepted.
// Which transformations apply is the tuning of `nest.region`'s target.
bool gpu_loop_nest(ASR::stmt_t *s, GpuLoopNest &nest,
    const PassOptions &pass_options);

// A new nest with the loop heads and clauses of `nest` and `body` as its
// innermost body, with `extra_privates` added to its private variables.
// The OMPOverwrite clauses are dropped: they hold for the iterations of
// `nest`, not for those of the new heads.
ASR::stmt_t *gpu_loop_nest_with_body(Allocator &al, const GpuLoopNest &nest,
    const std::vector<ASR::expr_t*> &starts,
    const std::vector<ASR::expr_t*> &ends, Vec<ASR::stmt_t*> &body,
    const std::vector<ASR::symbol_t*> &extra_privates = {});

// A parallel loop nest of execution target `exec_target` (that of the
// nests it serves) that copies every element of the array `src` into the
// array `dest` of the same bounds, with index variables of its own in
// `scope`, of integer kind `index_kind` (the kind the target computes
// element offsets in, so that any bound fits).
ASR::stmt_t *gpu_device_copy_nest(Allocator &al, const Location &loc,
    SymbolTable *scope, ASR::expr_t *dest, ASR::expr_t *src,
    int index_kind, ASR::exec_targetType exec_target);

// The designator an array is named by (a variable or a chain of
// non-pointer components of one), as a key, or "".
std::string gpu_array_key(ASR::expr_t *e);

// Copies expressions and statements, substituting:
// * `symbol_map`: a variable for another one,
// * `value_map`: an expression for a scalar variable,
// * `array_map`: an array designator for an assumed-shape array dummy,
//   whose subscripts are shifted by the difference of the lower bounds.
// A BLOCK the copied statements run is copied too, with variables of its
// own, in `scope`. Anything it cannot copy faithfully clears `ok`.
class GpuDuplicator : public ASR::BaseExprStmtDuplicator<GpuDuplicator> {
public:
    struct ArrayActual {
        ASR::expr_t *actual = nullptr;
        // Added to each subscript: the lower bound of the actual minus
        // that of the dummy.
        std::vector<ASR::expr_t*> shift;
        // The lower bound of each dimension of the dummy.
        std::vector<ASR::expr_t*> lower;
    };
    std::map<ASR::symbol_t*, ASR::symbol_t*> symbol_map;
    std::map<ASR::symbol_t*, ASR::expr_t*> value_map;
    std::map<ASR::symbol_t*, ArrayActual> array_map;
    SymbolTable *scope;
    bool ok = true;
    std::vector<std::pair<SymbolTable*, std::string>> *added = nullptr;
    // When set, a copy of a parallel loop in it is added to it.
    GpuRarelyRun *rarely_run = nullptr;

    GpuDuplicator(Allocator &al, SymbolTable *scope_)
        : BaseExprStmtDuplicator(al), scope(scope_) {}

    ASR::asr_t* duplicate_Var(ASR::Var_t *x);
    ASR::asr_t* duplicate_ArrayItem(ASR::ArrayItem_t *x);
    ASR::asr_t* duplicate_ArraySize(ASR::ArraySize_t *x);
    ASR::asr_t* duplicate_ArrayBound(ASR::ArrayBound_t *x);
    ASR::asr_t* duplicate_FunctionCall(ASR::FunctionCall_t *x);
    ASR::asr_t* duplicate_BlockCall(ASR::BlockCall_t *x);
    // A copy of a parallel loop in `rarely_run` rarely runs too.
    ASR::asr_t* duplicate_OMPRegion(ASR::OMPRegion_t *x);
    // The duplicate of the subscripts of an element, shifted for an array
    // dummy.
    ASR::array_index_t* duplicate_indices(ASR::ArrayItem_t *x,
        const ArrayActual *map);
    // Copies a whole list of statements.
    void duplicate_body(ASR::stmt_t **body, size_t n, Vec<ASR::stmt_t*> &out);
};

// Inlines calls of pure functions that return a scalar into the statements
// of a loop body. A statement with such calls becomes a BLOCK whose
// variables hold the results and the locals of the inlined bodies, so they
// are private to an iteration. `select` picks the calls; a picked call that
// cannot be inlined (see gpu_function_inlinable) makes `run` fail and leave
// the scope as it was. The subscripts of an array dummy are shifted by the
// lower bound of the actual argument in integer(`offset_kind`), the kind
// the device computes element offsets in
// (GpuDeviceCapabilities::offset_kind).
class GpuInliner {
public:
    GpuInliner(Allocator &al_,
        std::function<bool(ASR::FunctionCall_t*)> select_, int offset_kind_)
        : al(al_), select(select_), offset_kind(offset_kind_) {}
    // Picks the calls of subroutines that are inlined where they stand as
    // statements (see gpu_subroutine_inlinable); none when empty.
    std::function<bool(ASR::SubroutineCall_t*)> select_sub;
    // Inlines in place; false when a picked call cannot be inlined.
    bool run(SymbolTable *scope, ASR::stmt_t **&body, size_t &n_body);
    // Whether a function whose body holds a STOP or ERROR STOP may be
    // inlined (gpu_function_inlinable): the statement then runs where the
    // call was, in the same order. Off by default, since the loop
    // transformations reorder what they inline across iterations.
    bool allow_stops = false;
    // Whether a call of a function whose body is one assignment of its
    // result, with nothing to bind its dummies to but the actual arguments
    // themselves, is replaced by the value assigned (in terms of the actual
    // arguments) rather than by a variable that a statement before it
    // assigns: `s = s + f(a, i)` stays one statement. Off by default.
    bool substitute_expressions = false;
    // Removes every symbol `run` added (after a failure).
    void rollback();
    std::vector<std::pair<SymbolTable*, std::string>> added;

private:
    Allocator &al;
    std::function<bool(ASR::FunctionCall_t*)> select;
    int offset_kind;
    int depth = 0;
    bool inline_stmts(SymbolTable *scope, ASR::stmt_t **&body,
        size_t &n_body);
    bool inline_stmt(SymbolTable *scope, ASR::stmt_t *&s);
    ASR::expr_t *inline_call(ASR::FunctionCall_t *call, SymbolTable *block,
        Vec<ASR::stmt_t*> &pre);
    // Replaces the call statement `s` by a BLOCK that runs the body of the
    // subroutine; false when it cannot be inlined.
    bool inline_subroutine(ASR::SubroutineCall_t *call, SymbolTable *scope,
        ASR::stmt_t *&s);
    bool inline_body(ASR::Function_t *fn, ASR::call_arg_t *args,
        size_t n_args, const Location &loc, SymbolTable *block,
        Vec<ASR::stmt_t*> &pre, Vec<ASR::stmt_t*> &post,
        ASR::symbol_t **result);
    friend class GpuCallReplacer;
};

// Whether calls of `fn` can be inlined: a pure function with a body and a
// scalar result, scalar dummies and assumed-shape array dummies, scalar
// locals without initialization, and no RETURN, input/output or subroutine
// call, nor a STOP or ERROR STOP unless `allow_stops`.
bool gpu_function_inlinable(ASR::Function_t *fn, bool allow_stops = false);

// Whether calls of the subroutine `fn` can be inlined as statements: a pure
// subroutine with a body whose dummies are scalars (of any intent) and
// assumed-shape arrays, with the same locals and body as an inlinable
// function.
bool gpu_subroutine_inlinable(ASR::Function_t *fn, bool allow_stops = false);

// Whether a function names no variable but its own dummy arguments and
// locals (named constants aside) and calls only procedures that do the
// same: a call of it then reads and writes nothing but what its actual
// arguments name, which the analyses of a loop body see.
bool gpu_function_self_contained(ASR::Function_t *fn);
// Whether every procedure an expression or a statement list (with the
// BLOCKs it runs) calls is self-contained.
bool gpu_calls_self_contained(ASR::expr_t *e);
bool gpu_calls_self_contained(ASR::stmt_t **body, size_t n);

// Whether `e` reads no function result: duplicating it does not change
// what the program does.
bool gpu_expr_duplicable(ASR::expr_t *e);

// What a statement list may define, as computed by gpu_collect_effects.
struct GpuEffects {
    // The variables defined as a whole (a scalar, a whole array, a
    // derived-type object), and the variable a whole array or derived-type
    // component that is defined belongs to (an allocation in it may
    // change).
    std::set<ASR::symbol_t*> scalars;
    // The gpu_array_key of every array or derived-type object defined in
    // part or as a whole.
    std::set<std::string> arrays;
    // The variable each defined designator starts from (`x` for `x`,
    // `x(k)`, `x%c` or `x%a(k)%c`): an expression reading that variable may
    // evaluate differently afterwards.
    std::set<ASR::symbol_t*> bases;
    // How many times each variable is defined as a whole, a DO variable
    // counting twice.
    std::map<ASR::symbol_t*, int> definitions;
    // Whether the statements may define something else: the sets above
    // are then incomplete.
    bool unknown = false;
};

// Adds to `effects` what a statement list may define, descending into the
// statements nested in it and the BLOCKs it runs. Every statement and every
// expression is classified by its kind in one place: assignments, DO
// variables, the actual arguments of procedures whose dummies are not
// INTENT(IN), internal files written and the variables of implied DO loops
// outside input/output are definitions. A pure procedure (or a
// self-contained one without input/output) is modeled by its dummies; the
// control constructs and output statements without specifiers that define
// anything define nothing themselves. Any other kind (a call of another
// procedure, input, an allocation, a pointer association, IOSTAT=, an
// implied DO in input/output, a namelist, ...) sets `unknown`.
void gpu_collect_effects(ASR::stmt_t **body, size_t n, GpuEffects &effects);

// Every array designator key an expression or statement list reads (as an
// element, a whole array or an actual argument), and the key of every
// derived-type object it reads as a whole (an actual argument, the value
// of an assignment), which reads all its components.
void gpu_collect_array_reads(ASR::expr_t *e, std::set<std::string> &arrays);
void gpu_collect_array_reads(ASR::stmt_t **body, size_t n,
    std::set<std::string> &arrays);

// Whether a set of keys from the collections above touches the array of
// `key`: it holds `key`, or the key of a derived-type object the array is
// a component of (`x` or `x%c` for `x%c%a`), which is read or assigned as
// a whole. gpu_key_touched_whole only checks the second.
bool gpu_key_touched(const std::set<std::string> &keys,
    const std::string &key);
bool gpu_key_touched_whole(const std::set<std::string> &keys,
    const std::string &key);

// Whether a loop body only computes values of intrinsic scalar types:
// assignments of such scalars and array elements, IF, SELECT CASE, DO and
// BLOCK constructs with scalar locals, and calls of pure functions with
// scalar results. The loop transformations leave any other body alone,
// since the offload pipeline analyses some constructs (allocatable
// components, derived-type assignments) on the loop as written.
bool gpu_simple_body(ASR::stmt_t **body, size_t n);

// Replaces, in every expression of a statement list and of the BLOCKs it
// runs, each subexpression for which `f` returns an expression.
void gpu_replace_exprs(ASR::stmt_t **body, size_t n,
    const std::function<ASR::expr_t*(ASR::expr_t*)> &f);

// Every BLOCK a statement list runs, at any depth.
void gpu_collect_blocks(ASR::stmt_t **body, size_t n,
    std::set<ASR::symbol_t*> &blocks);

// Every variable referenced.
void gpu_collect_symbols(ASR::expr_t *e, std::set<ASR::symbol_t*> &syms);
void gpu_collect_symbols(ASR::stmt_t **body, size_t n,
    std::set<ASR::symbol_t*> &syms);

// The variables involved in taking an address or associating a pointer
// anywhere in the program, on either side (EQUIVALENCE is lowered so).
void gpu_collect_address_taken(ASR::TranslationUnit_t &unit,
    std::set<ASR::symbol_t*> &syms);
// Whether a variable may change through another name of its storage,
// which the analyses of a statement list do not see: a pointer, a variable
// with the TARGET attribute, one in `address_taken`
// (gpu_collect_address_taken), a variable of a common block, or a volatile
// or asynchronous one. Named constants never change.
bool gpu_may_be_aliased(ASR::symbol_t *s,
    const std::set<ASR::symbol_t*> &address_taken);

struct GpuWorkspaceGuardSite {
    ASR::If_t *branch;
    SymbolTable *scope;
    bool negated;
};

struct GpuWorkspaceGuard {
    ASR::If_t *branch;
    bool on_true;
    SymbolTable *scope;
    std::vector<SymbolTable*> use_scopes;
    std::vector<GpuWorkspaceGuardSite> sites;
};

ASR::expr_t *gpu_workspace_condition(ASR::expr_t *test, bool &negated);
bool gpu_same_workspace_condition(ASR::expr_t *left, ASR::expr_t *right);

// Typed uniform predicate facts common to every data use. Inquiries of a simple
// array designator do not access data; address transport and unknown uses fence it.
std::vector<GpuWorkspaceGuard> gpu_workspace_data_guards(
    const ASR::Function_t &kernel, ASR::symbol_t *workspace);

// Total, side-effect-free expressions of ordinary scalar arguments only.
bool gpu_uniform_workspace_condition(ASR::expr_t *condition,
    const std::set<ASR::symbol_t*> &arguments, const SymbolTable *scope,
    const std::set<ASR::symbol_t*> &address_taken = {});
// Every variable whose value an expression reads: as gpu_collect_symbols,
// but without the arrays of which it takes only bounds or the size
// (`size(x)`, `ubound(x%a, 1)`), which writes to their elements do not
// change.
void gpu_collect_value_symbols(ASR::expr_t *e,
    std::set<ASR::symbol_t*> &syms);

// The number of arithmetic operations and loads of an expression,
// counting a call of a function that can be inlined by its body, the
// heaviest branch of an IF.
int64_t gpu_expr_cost(ASR::expr_t *e, int depth = 0);
int64_t gpu_stmts_cost(ASR::stmt_t **body, size_t n, int depth = 0);

ASR::expr_t *gpu_i32(Allocator &al, const Location &loc, int64_t v);
ASR::expr_t *gpu_int_add(Allocator &al, ASR::expr_t *a, ASR::expr_t *b);
ASR::expr_t *gpu_int_sub(Allocator &al, ASR::expr_t *a, ASR::expr_t *b);

} // namespace LCompilers

#endif // LIBASR_PASS_GPU_LOOP_UTILS_H
