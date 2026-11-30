#ifndef LIBASR_PASS_GPU_OFFLOAD_PREFLIGHT_H
#define LIBASR_PASS_GPU_OFFLOAD_PREFLIGHT_H

#include <algorithm>
#include <set>
#include <string>
#include <vector>

#include <libasr/asr.h>
#include <libasr/asr_pass_walk_visitor.h>
#include <libasr/asr_utils.h>
#include <libasr/codegen/gpu_utils.h>
#include <libasr/pass/gpu_decline.h>
#include <libasr/pass/gpu_offload_collect.h>

namespace LCompilers {

// The scalar kernel parameter carrying one extent of an array parameter.
// The kernel extraction creates it and the workspace resolver looks it up
// again by name, so both spell it here.
// The pieces of `size(s%m, d)` and `size(a(i)%m, d)`: the extent of one
// dimension of an allocatable array component of a derived type, reached
// either directly from a kernel argument or through a subscript into an
// array of them.  Neither side of a kernel launch can reproduce such an
// extent as it stands -- the kernel is handed the component as one flat
// data buffer plus a per-element total size, never the component's
// individual extents -- so the GPU offload pass turns it into a scalar
// kernel argument instead.  The pass and the workspace resolver
// recognise the shape through this one function, so what the pass
// rewrites and what the resolver accepts cannot drift apart.
struct GpuStructArrayMemberExtentRef {
    // The subscript into an array of derived types, or nullptr when the
    // component hangs off the kernel argument directly.
    ASR::ArrayItem_t *item = nullptr;
    // The kernel argument the component path is rooted at.
    ASR::Var_t *base = nullptr;
    ASR::StructInstanceMember_t *member = nullptr;
    int64_t dim = 0; // 1-based
};

// The same shape, given the component reference and the 1-based
// dimension on their own rather than wrapped in an `ArraySize`.  A
// dimension of an array-valued intrinsic's operand is asked for this way:
// the extent is derived from the operand, and no `size(...)` naming it
// exists anywhere for the caller to hand over.
bool match_gpu_struct_array_member_extent_base(ASR::expr_t *expr,
        int64_t d, const std::vector<std::string> &arg_names,
        GpuStructArrayMemberExtentRef &out);

bool match_gpu_struct_array_member_extent(ASR::expr_t *expr,
        const std::vector<std::string> &arg_names,
        GpuStructArrayMemberExtentRef &out);

// The designator whose shape is the shape of the local array `var` of a
// BLOCK or ASSOCIATE scope, or nullptr when the shape is nowhere to be
// found.
//
// The temporary the frontend materialises for an array-valued ASSOCIATE
// selector -- `associate(r => sqrt((x-x0)**2 + ...))` -- is an allocatable
// with deferred extents and no ALLOCATE: the only place its shape is
// written is the expression assigned to it, and that expression is
// elementwise, so its shape in turn is that of one of its array operands.
// Follow the chain down to the designator that actually has extents.
ASR::expr_t* gpu_scope_array_shape_source(const ASR::Variable_t *var,
        ASR::stmt_t **body, size_t n_body);

// Whether the local array `var` of a BLOCK or ASSOCIATE scope is an
// allocatable assigned the array a function returns -- an associate name
// bound to such a call. The routine the function becomes gives its result
// an explicit shape, and the assignment gives that shape, over the actual
// arguments, to `var` (gpu_device_allocatable).
bool gpu_scope_array_function_result(const ASR::Variable_t *var,
        ASR::stmt_t **body, size_t n_body);

// The same question for the whole loop body: the scopes it opens hold the
// workspaces, so each one is asked in turn.
bool gpu_block_workspace_extents_resolvable(
        ASR::stmt_t **body, size_t n_body,
        const std::vector<std::string> &arg_names,
        std::string &unresolved_name);

bool gpu_kernel_workspace_extents_resolvable(const ASR::Function_t &kernel,
    std::string &unresolved_name);

bool gpu_function_result_allocation_is_supported(const ASR::Function_t &fn);

// A derived type is representable only when every one of its data members
// is, because the device struct is laid out member by member: a single
// unsupported member anywhere in the type changes the element size the
// kernel would have to stride by, while the host buffer keeps the wider
// layout. The members inherited through `extends` live in the parent
// Struct (they are reached at run time through the `__parent` member), so
// the parent chain has to be walked as well. `visited` guards against
// self-referential types such as `type(node), pointer :: next`, whose
// member graph is cyclic.
//
// A type turned down is turned down for one member's scalar type, found at
// any depth, and `unsupported_type` (which the caller starts at nullptr) is
// set to it. When some member is a real wider than any the device has, that
// member is the one reported: the type the decline is classified on has to
// be the one with no device equivalent, not whichever member came first.
bool gpu_struct_members_ok(ASR::symbol_t *struct_sym,
        std::set<ASR::Struct_t*> &visited,
        const GpuDeviceCapabilities &caps, ASR::ttype_t **unsupported_type = nullptr);

// The scalar type, of a width the shared width table permits, that the
// selected device narrows in the type of `e`: its element type, or for a
// derived type a member's at any depth (a real wider than any the device
// has is preferred). A device with no 64-bit floating point type lowers
// such data to a narrower type, and a kernel reading it would reinterpret
// the host buffers and the by-value scalar-argument struct at the wrong
// element size, silently producing wrong results. Returns nullptr when the
// device narrows nothing in the type.
//
// Only width is asked here. What else a type needs of the device -- a
// character or complex member, a kind no device has -- is asked by the
// kernel-argument checks every device runs, and only of what the kernel is
// actually handed: the component buffers of a derived type it reads, say,
// not the members it never touches.
ASR::ttype_t* gpu_device_narrowed_type(const GpuDeviceCapabilities &caps,
        ASR::ttype_t *t, ASR::expr_t *e);

// A variable declared inside the `do concurrent` body by a BLOCK or an
// ASSOCIATE construct is carried into the generated kernel as a
// kernel-local declaration. The Metal Shading Language has no
// variable-length arrays and no heap, so a local whose extent is not a
// compile-time constant can only be emitted when the GPU workspace
// machinery (`analyze_gpu_vla_workspaces`) can bind it to a per-thread
// slice of a device buffer. That needs an extent expression: either the
// array declares one itself (an automatic array `real :: t(m)`) or an
// ALLOCATE in the same construct supplies one.
//
// What is left over has no extent anywhere: a descriptor local -- the
// temporary the frontend materialises for an array-valued ASSOCIATE
// selector whose operand is an allocatable or an assumed-shape dummy, or
// an allocatable never allocated in this construct -- carries deferred
// `dimension_t` with null lengths, so the kernel would declare it with a
// bogus one-element extent and index out of bounds. Such a loop has to
// stay on the CPU.
class GpuLocalArrayChecker :
        public ASR::BaseWalkVisitor<GpuLocalArrayChecker> {
public:
    bool has_unsized_local_array = false;
    std::string unsized_name;

    // True when every extent of the array is present as an expression,
    // so a workspace buffer can be sized from it.
    static bool dims_have_lengths(ASR::dimension_t *dims, size_t n) {
        if (n == 0) return false;
        for (size_t d = 0; d < n; d++) {
            if (!dims[d].m_length) return false;
        }
        return true;
    }

    void check_scope(SymbolTable *symtab, ASR::stmt_t **body,
            size_t n_body) {
        if (!symtab) return;
        for (auto &item : symtab->get_scope()) {
            ASR::symbol_t *sym = item.second;
            if (!sym || !ASR::is_a<ASR::Variable_t>(*sym)) continue;
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t *t =
                ASRUtils::type_get_past_allocatable_pointer(var->m_type);
            ASR::dimension_t *dims = nullptr;
            int rank = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(t, dims));
            if (rank <= 0) continue;
            if (ASRUtils::is_fixed_size_array(dims, rank)) continue;
            if (dims_have_lengths(dims, (size_t)rank)) continue;
            if (ASRUtils::is_allocatable(var->m_type)) {
                ASR::Allocate_t *alloc = find_allocate_for_var(body,
                    n_body, std::string(var->m_name));
                ASR::alloc_arg_t *aa = alloc
                    ? find_alloc_arg_for_var(alloc,
                        std::string(var->m_name))
                    : nullptr;
                if (aa && dims_have_lengths(aa->m_dims, aa->n_dims)) {
                    continue;
                }
                // No shape anywhere, but the expression assigned to it
                // has one: size_scope_array_temporaries() writes that
                // shape into the temporary's own type before the kernel
                // is built, and the workspace pre-flight then decides
                // whether the host can evaluate it.
                if (gpu_scope_array_shape_source(var, body, n_body)) {
                    continue;
                }
                if (gpu_scope_array_function_result(var, body, n_body)) {
                    continue;
                }
            }
            has_unsized_local_array = true;
            if (unsized_name.empty()) unsized_name = item.first;
        }
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *b = ASRUtils::symbol_get_past_external(x.m_m);
        if (!b || !ASR::is_a<ASR::Block_t>(*b)) return;
        ASR::Block_t *blk = ASR::down_cast<ASR::Block_t>(b);
        check_scope(blk->m_symtab, blk->m_body, blk->n_body);
        for (size_t i = 0; i < blk->n_body; i++) {
            visit_stmt(*blk->m_body[i]);
        }
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *b = ASRUtils::symbol_get_past_external(x.m_m);
        if (!b || !ASR::is_a<ASR::AssociateBlock_t>(*b)) return;
        ASR::AssociateBlock_t *blk =
            ASR::down_cast<ASR::AssociateBlock_t>(b);
        check_scope(blk->m_symtab, blk->m_body, blk->n_body);
        for (size_t i = 0; i < blk->n_body; i++) {
            visit_stmt(*blk->m_body[i]);
        }
    }
};

// A BLOCK-local is not a kernel argument, so GpuSymbolCollector skips it
// and the representability sweep over kernel-reaching symbols never sees
// it. The device's type set still has to apply: a real(16) local used to
// compile as float at a 16-byte host stride, and a derived-type local whose
// member is real(8) or complex is the same hole.
class GpuLocalWidthChecker :
        public ASR::BaseWalkVisitor<GpuLocalWidthChecker> {
public:
    bool unsupported = false;
    std::string bad_name;
    // The scalar type that was turned down: the local's element type, or
    // for a derived type the member's that offends.
    ASR::ttype_t *bad_type = nullptr;
    // What the selected device has a scalar type of.
    GpuDeviceCapabilities caps;

    bool type_ok(ASR::Variable_t *var, ASR::ttype_t *&offending) {
        ASR::ttype_t *base = ASRUtils::extract_type(var->m_type);
        if (ASR::is_a<ASR::StructType_t>(*base)) {
            // A BLOCK-local is not a kernel argument, so the symbol
            // collector never hands this type to
            // the representability sweep. Walk the members here: a
            // real(8) or complex component is the same silent-wrong-width
            // hole the scalar path already closed.
            if (!var->m_type_declaration) return false;
            std::set<ASR::Struct_t*> visited;
            return gpu_struct_members_ok(var->m_type_declaration, visited,
                caps, &offending);
        }
        offending = base;
        return caps.has_scalar_type(base);
    }

    void check_scope(SymbolTable *symtab) {
        if (!symtab) return;
        for (auto &item : symtab->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(
                item.second);
            ASR::ttype_t *offending = nullptr;
            if (!type_ok(var, offending)) {
                unsupported = true;
                if (bad_name.empty()) {
                    bad_name = item.first;
                    bad_type = offending;
                }
            }
        }
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *b = ASRUtils::symbol_get_past_external(x.m_m);
        if (!b || !ASR::is_a<ASR::Block_t>(*b)) return;
        ASR::Block_t *blk = ASR::down_cast<ASR::Block_t>(b);
        check_scope(blk->m_symtab);
        for (size_t i = 0; i < blk->n_body; i++) {
            visit_stmt(*blk->m_body[i]);
        }
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *b = ASRUtils::symbol_get_past_external(x.m_m);
        if (!b || !ASR::is_a<ASR::AssociateBlock_t>(*b)) return;
        ASR::AssociateBlock_t *blk =
            ASR::down_cast<ASR::AssociateBlock_t>(b);
        check_scope(blk->m_symtab);
        for (size_t i = 0; i < blk->n_body; i++) {
            visit_stmt(*blk->m_body[i]);
        }
    }
};

// A statement this device has no way to run. A kernel that held one would
// simply not run it, so the effect the program asked for would go missing
// with nothing to show for it. What "no way" means is the device's answer,
// not a fixed list: a statement one dialect can be given a lowering for is
// one another dialect has nothing to lower it onto.
GpuDeclineReason unsupported_on_device(const ASR::stmt_t &s,
    const GpuDeviceCapabilities &caps);

// The first statement of a body that the device cannot run, and where it is.
class GpuUnsupportedStatementFinder
        : public ASRUtils::BlockBodyWalkVisitor<GpuUnsupportedStatementFinder> {
public:
    GpuDeclineReason reason;
    Location loc;
    // Held by value: the finder for a callee is copied over the one for
    // the loop body when the callee is where the statement was found.
    GpuDeviceCapabilities caps;

    explicit GpuUnsupportedStatementFinder(const GpuDeviceCapabilities &caps_)
        : reason(GpuDeclineReason::None), caps(caps_) {}

    void visit_stmt(const ASR::stmt_t &s) {
        if (reason != GpuDeclineReason::None) return;
        GpuDeclineReason why = unsupported_on_device(s, caps);
        if (why != GpuDeclineReason::None) {
            reason = why;
            loc = s.base.loc;
            return;
        }
        ASR::BaseWalkVisitor<GpuUnsupportedStatementFinder>::visit_stmt(s);
    }
};

// The exits and cycles of the body of an offloaded loop, where a thread
// runs one iteration of it. A cycle of the offloaded loop -- an unnamed one
// outside the loops of the body, or a named one whose name no loop of the
// body has -- ends that iteration, and with it the thread, so when the
// walker is given an allocator it becomes a return. Every other exit and
// cycle leaves a loop of the body and is left for the device code
// generator. The ones that have no lowering yet are reported in `reason`
// and `loc` instead.
// Walking the body of a procedure the loop calls finds no cycle of the
// offloaded loop, only the exits that have no lowering.
class GpuOffloadedLoopLeaves
        : public ASR::ASRPassBaseWalkVisitor<GpuOffloadedLoopLeaves> {
    struct Frame {
        const char *name;
        // A do concurrent, whose name ASR does not keep.
        bool concurrent;
    };
    std::vector<Frame> frames;
    Allocator *al;
    ASR::stmt_t *replacement = nullptr;

    static bool unnamed(const char *name) {
        return name == nullptr || name[0] == '\0';
    }

    bool names_a_frame(const char *name) const {
        for (const Frame &f : frames) {
            if (!unnamed(f.name) && std::string(f.name) == name) return true;
        }
        return false;
    }

    bool in_concurrent() const {
        for (const Frame &f : frames) {
            if (f.concurrent) return true;
        }
        return false;
    }

    void decline(GpuDeclineReason why, const Location &where) {
        if (reason != GpuDeclineReason::None) return;
        reason = why;
        loc = where;
    }

    template <typename Loop>
    void loop(const Loop &x, const char *name, bool concurrent) {
        frames.push_back({name, concurrent});
        Loop &xx = const_cast<Loop&>(x);
        transform_stmts(xx.m_body, xx.n_body);
        frames.pop_back();
    }

public:
    GpuDeclineReason reason = GpuDeclineReason::None;
    Location loc;

    // Without an allocator, the body is only looked at.
    explicit GpuOffloadedLoopLeaves(Allocator *al_) : al(al_) {}

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        for (size_t i = 0; i < n_body; i++) {
            replacement = nullptr;
            visit_stmt(*m_body[i]);
            if (replacement != nullptr) m_body[i] = replacement;
            replacement = nullptr;
        }
    }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        loop(x, x.m_name, false);
    }

    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        loop(x, x.m_name, false);
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        loop(x, nullptr, true);
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::Block_t>(*s)) return;
        ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(s);
        transform_stmts(block->m_body, block->n_body);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::AssociateBlock_t>(*s)) return;
        ASR::AssociateBlock_t *block =
            ASR::down_cast<ASR::AssociateBlock_t>(s);
        transform_stmts(block->m_body, block->n_body);
    }

    void visit_Exit(const ASR::Exit_t &x) {
        // An exit cannot leave a do concurrent, so a name that is not of a
        // loop of the body is of another construct.
        if (!unnamed(x.m_stmt_name) && !names_a_frame(x.m_stmt_name)) {
            decline(GpuDeclineReason::ExitOfConstruct, x.base.base.loc);
        }
    }

    void visit_Cycle(const ASR::Cycle_t &x) {
        if (unnamed(x.m_stmt_name)) {
            if (!frames.empty()) return;
        } else {
            if (names_a_frame(x.m_stmt_name)) return;
            if (in_concurrent()) {
                decline(GpuDeclineReason::NamedCycleInNestedConcurrent,
                    x.base.base.loc);
                return;
            }
        }
        offloaded_cycles++;
        if (al != nullptr) {
            replacement = ASRUtils::STMT(ASR::make_Return_t(*al,
                x.base.base.loc));
        }
    }

    // The cycles of the offloaded loop found, which end the thread.
    int offloaded_cycles = 0;
};

// Metal shaders have neither variable-length arrays nor a heap, so a
// device function (an `inline` callee of a kernel) can only declare
// locals whose extent the shader compiler can fold to a constant. An
// array constructor whose elements are themselves array-valued
// expressions is materialized by the later `array_struct_temporary`
// pass into a temporary sized from those elements. An element sized
// from an assumed-shape or deferred-shape dummy argument, or from a
// local allocatable whose ALLOCATE bounds are themselves only known at
// run time, would have to be a VLA inside the device function -- which
// Metal cannot express. Detect that shape here so the loop is reported
// as an error instead. Elements sized from a local
// allocatable with constant ALLOCATE bounds are fine: the Metal backend
// resolves those extents from the ALLOCATE statement.
class GpuDeviceFunctionArrayTempChecker :
        public ASRUtils::BlockBodyWalkVisitor<GpuDeviceFunctionArrayTempChecker> {
private:

    // Entities of the function being checked whose extent is not a
    // compile-time constant: assumed-shape/deferred-shape dummy
    // arguments, and local allocatables whose ALLOCATE bounds are only
    // known at run time.
    std::set<ASR::symbol_t*> runtime_extent_syms;

    static bool has_runtime_extent(ASR::ttype_t *t) {
        if (!t) return false;
        ASR::dimension_t *dims = nullptr;
        int rank = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::type_get_past_allocatable_pointer(t), dims));
        return rank > 0 && !ASRUtils::is_fixed_size_array(dims, rank);
    }

    class VarRefCollector :
            public ASR::BaseWalkVisitor<VarRefCollector> {
    public:
        std::set<ASR::symbol_t*> vars;

        void visit_Var(const ASR::Var_t &x) {
            vars.insert(ASRUtils::symbol_get_past_external(x.m_v));
        }
    };

    // Collects the targets of ALLOCATE statements whose bounds are not
    // compile-time constants, descending into BLOCK and ASSOCIATE
    // scopes so an allocation nested there is seen too.
    class RuntimeAllocCollector :
            public ASRUtils::BlockBodyWalkVisitor<RuntimeAllocCollector> {
    public:
        std::set<ASR::symbol_t*> vars;

        void visit_Allocate(const ASR::Allocate_t &x) {
            for (size_t i = 0; i < x.n_args; i++) {
                if (!x.m_args[i].m_a ||
                        !ASR::is_a<ASR::Var_t>(*x.m_args[i].m_a)) continue;
                bool all_const = true;
                for (size_t d = 0; d < x.m_args[i].n_dims; d++) {
                    ASR::expr_t *len = x.m_args[i].m_dims[d].m_length;
                    if (!len || !ASRUtils::expr_value(len)) {
                        all_const = false;
                    }
                }
                if (all_const) continue;
                vars.insert(ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x.m_args[i].m_a)->m_v));
            }
        }

    };

public:
    bool has_runtime_sized_temp = false;

    void check_function(ASR::Function_t *fn) {
        runtime_extent_syms.clear();
        for (size_t i = 0; i < fn->n_args; i++) {
            if (!ASR::is_a<ASR::Var_t>(*fn->m_args[i])) continue;
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v);
            if (!sym || !ASR::is_a<ASR::Variable_t>(*sym)) continue;
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t *bare = ASRUtils::extract_type(var->m_type);
            // A struct dummy carries the extents of its allocatable
            // components in run-time parameters too, so an element sized
            // from one of its components is just as unrepresentable.
            if (has_runtime_extent(var->m_type) ||
                    ASR::is_a<ASR::StructType_t>(*bare) ||
                    ASRUtils::is_class_type(bare)) {
                runtime_extent_syms.insert(sym);
            }
        }
        std::set<ASR::symbol_t*> passed_in;
        passed_in.insert(runtime_extent_syms.begin(),
            runtime_extent_syms.end());
        // The result is not a dummy yet. subroutine_from_function later
        // turns it into one and plants a VLA temporary at the call site
        // in the kernel. That temporary has to be spliced into the
        // kernel (or the loop declined) so pre-flight can size it.
        {
            RuntimeAllocCollector alloc_collector;
            for (size_t i = 0; i < fn->n_body; i++) {
                alloc_collector.visit_stmt(*fn->m_body[i]);
            }
            // A local array the callee sizes at run time is a
            // variable-length array in the shader, and Metal has no
            // declaration for one. This is how an array constructor
            // already lowered to a temporary reaches here: the
            // constructor is gone, and only the temporary is left.
            // Splicing the callee into the kernel moves the temporary
            // to a scope the per-thread workspace machinery can size.
            for (ASR::symbol_t *v : alloc_collector.vars) {
                if (!passed_in.count(v)) has_runtime_sized_temp = true;
            }
            runtime_extent_syms.insert(alloc_collector.vars.begin(),
                alloc_collector.vars.end());
        }
        for (auto &item : fn->m_symtab->get_scope()) {
            ASR::symbol_t *sym = item.second;
            if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
            if (passed_in.count(sym)) continue;
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
            if (var->m_intent != ASR::intentType::Local) continue;
            if (ASRUtils::is_allocatable(var->m_type)) continue;
            if (has_runtime_extent(var->m_type)) {
                has_runtime_sized_temp = true;
            }
        }
        if (runtime_extent_syms.empty()) return;
        for (size_t i = 0; i < fn->n_body; i++) {
            visit_stmt(*fn->m_body[i]);
        }
    }

    void visit_ArrayConstructor(const ASR::ArrayConstructor_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::expr_t *arg = x.m_args[i];
            if (!arg) continue;
            if (!has_runtime_extent(ASRUtils::expr_type(arg))) continue;
            VarRefCollector vc;
            vc.visit_expr(*arg);
            for (ASR::symbol_t *v : vc.vars) {
                if (runtime_extent_syms.count(v)) {
                    has_runtime_sized_temp = true;
                }
            }
        }
        ASR::BaseWalkVisitor<GpuDeviceFunctionArrayTempChecker>::
            visit_ArrayConstructor(x);
    }
};

// --- reductions -------------------------------------------------------
//
// A reduction is lowered as one accumulator per thread plus a fold on the
// host. Both halves are written from the three functions below, so the
// value a thread starts from, the way it accumulates and the way the host
// folds the slots cannot describe different operators.

// Whether this operator has a lowering here at all.
inline bool gpu_reduction_op_supported(ASR::reduction_opType op) {
    switch (op) {
        case ASR::reduction_opType::ReduceAdd:
        case ASR::reduction_opType::ReduceSub:
        case ASR::reduction_opType::ReduceMul:
        case ASR::reduction_opType::ReduceMIN:
        case ASR::reduction_opType::ReduceMAX:
        case ASR::reduction_opType::ReduceIAND:
        case ASR::reduction_opType::ReduceIOR:
        case ASR::reduction_opType::ReduceIEOR:
        case ASR::reduction_opType::ReduceAND:
        case ASR::reduction_opType::ReduceOR:
        case ASR::reduction_opType::ReduceEQV:
        case ASR::reduction_opType::ReduceNEQV:
            return true;
    }
    return false;
}

// Whether the identity of `op` can be written down in `type`. The bitwise
// operators are only defined on integers, the logical ones only on
// logicals, and MIN and MAX need the extreme value of the kind they run
// over.
inline bool gpu_reduction_identity_exists(ASR::reduction_opType op,
        ASR::ttype_t *type) {
    ASR::ttype_t *t = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(type));
    bool is_int = ASR::is_a<ASR::Integer_t>(*t);
    bool is_real = ASR::is_a<ASR::Real_t>(*t);
    bool is_logical = ASR::is_a<ASR::Logical_t>(*t);
    switch (op) {
        case ASR::reduction_opType::ReduceAdd:
        case ASR::reduction_opType::ReduceSub:
        case ASR::reduction_opType::ReduceMul:
            return is_int || is_real;
        case ASR::reduction_opType::ReduceMIN:
        case ASR::reduction_opType::ReduceMAX:
            return is_int || is_real;
        case ASR::reduction_opType::ReduceIAND:
        case ASR::reduction_opType::ReduceIOR:
        case ASR::reduction_opType::ReduceIEOR:
            return is_int;
        case ASR::reduction_opType::ReduceAND:
        case ASR::reduction_opType::ReduceOR:
        case ASR::reduction_opType::ReduceEQV:
        case ASR::reduction_opType::ReduceNEQV:
            return is_logical;
    }
    return false;
}

// Whether the host folds two accumulators by comparing them rather than by
// combining them with an operator. MIN and MAX are the two that do.
inline bool gpu_reduction_folds_by_compare(ASR::reduction_opType op) {
    return op == ASR::reduction_opType::ReduceMIN
        || op == ASR::reduction_opType::ReduceMAX;
}

// The operator the host folds two accumulators with.
inline ASR::binopType gpu_reduction_fold_binop(ASR::reduction_opType op) {
    switch (op) {
        case ASR::reduction_opType::ReduceAdd:
        case ASR::reduction_opType::ReduceSub:
            // Each thread accumulated its own run of subtractions, so the
            // runs are added: (a-x)+(b-y) is what (a+b)-(x+y) means here.
            return ASR::binopType::Add;
        case ASR::reduction_opType::ReduceMul:
            return ASR::binopType::Mul;
        case ASR::reduction_opType::ReduceIAND:
            return ASR::binopType::BitAnd;
        case ASR::reduction_opType::ReduceIOR:
            return ASR::binopType::BitOr;
        case ASR::reduction_opType::ReduceIEOR:
            return ASR::binopType::BitXor;
        default:
            break;
    }
    LCOMPILERS_ASSERT(false);
    return ASR::binopType::Add;
}

// The statement that combines the accumulator `other` into `target`, both
// of the reduction's type: the kernel combines each thread's local
// accumulator into its slot with it, and the host folds each slot into the
// variable. MIN and MAX keep whichever of the two they are named for; the
// logical operators and the others combine the two. Each operator is
// associative, so the runs the threads accumulated combine in any grouping.
inline ASR::stmt_t* gpu_reduction_combine(Allocator &al, const Location &loc,
        ASR::reduction_opType op, ASR::expr_t *target, ASR::expr_t *other,
        ASR::ttype_t *type) {
    if (gpu_reduction_folds_by_compare(op)) {
        Vec<ASR::stmt_t*> keep;
        keep.reserve(al, 1);
        keep.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(al, loc,
            target, other, nullptr, false, false, false, false)));
        return ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
            ASRUtils::EXPR(ASRUtils::make_Cmpop_util(al, loc,
                op == ASR::reduction_opType::ReduceMIN
                    ? ASR::cmpopType::Lt : ASR::cmpopType::Gt,
                other, target, ASRUtils::duplicate_type(al, type))),
            keep.p, keep.n, nullptr, 0));
    }
    auto combine_logically = [&](ASR::logicalbinopType lop) {
        return ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, loc, target, lop,
            other, ASRUtils::duplicate_type(al, type), nullptr));
    };
    ASR::expr_t *value;
    switch (op) {
        case ASR::reduction_opType::ReduceAND:
            value = combine_logically(ASR::logicalbinopType::And);
            break;
        case ASR::reduction_opType::ReduceOR:
            value = combine_logically(ASR::logicalbinopType::Or);
            break;
        case ASR::reduction_opType::ReduceEQV:
            value = combine_logically(ASR::logicalbinopType::Eqv);
            break;
        case ASR::reduction_opType::ReduceNEQV:
            value = combine_logically(ASR::logicalbinopType::NEqv);
            break;
        default:
            value = ASRUtils::EXPR(ASRUtils::make_Binop_util(al, loc,
                gpu_reduction_fold_binop(op), target, other,
                ASRUtils::duplicate_type(al, type)));
            break;
    }
    return ASRUtils::STMT(ASR::make_Assignment_t(al, loc, target, value,
        nullptr, false, false, false, false));
}

// The value a thread's accumulator starts from: the one that leaves the
// result unchanged when folded in, so a thread whose body never reached
// the accumulator contributes nothing.
inline ASR::expr_t* gpu_reduction_identity(Allocator &al,
        const Location &loc, ASR::reduction_opType op, ASR::ttype_t *type) {
    ASR::ttype_t *t = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(type));
    const bool is_real = ASR::is_a<ASR::Real_t>(*t);
    const int kind = ASRUtils::extract_kind_from_ttype_t(t);
    auto whole = [&](int64_t v) {
        return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, v,
            ASRUtils::duplicate_type(al, t),
            ASR::integerbozType::Decimal));
    };
    auto fraction = [&](double v) {
        return ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, v,
            ASRUtils::duplicate_type(al, t)));
    };
    auto truth = [&](bool v) {
        return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, v,
            ASRUtils::duplicate_type(al, t)));
    };
    // The largest integer of the accumulator's kind; the smallest is one
    // below its negation.
    auto int_max = [&]() -> int64_t {
        LCOMPILERS_ASSERT(kind == 1 || kind == 2 || kind == 4 || kind == 8);
        return kind == 1 ? INT8_MAX : kind == 2 ? INT16_MAX
            : kind == 4 ? INT32_MAX : INT64_MAX;
    };
    switch (op) {
        case ASR::reduction_opType::ReduceAdd:
        case ASR::reduction_opType::ReduceSub:
        case ASR::reduction_opType::ReduceIOR:
        case ASR::reduction_opType::ReduceIEOR:
            return is_real ? fraction(0.0) : whole(0);
        case ASR::reduction_opType::ReduceMul:
            return is_real ? fraction(1.0) : whole(1);
        case ASR::reduction_opType::ReduceIAND:
            // Every bit set, so folding with AND keeps what it is folded
            // into.
            return whole(-1);
        case ASR::reduction_opType::ReduceMIN:
            if (is_real) {
                return fraction(kind == 8 ? 1.7976931348623157e308
                                          : 3.40282347e38);
            }
            return whole(int_max());
        case ASR::reduction_opType::ReduceMAX:
            if (is_real) {
                return fraction(kind == 8 ? -1.7976931348623157e308
                                          : -3.40282347e38);
            }
            return whole(-int_max() - 1);
        case ASR::reduction_opType::ReduceAND:
        case ASR::reduction_opType::ReduceEQV:
            // `x .eqv. .true.` is `x`, as `x .and. .true.` is.
            return truth(true);
        case ASR::reduction_opType::ReduceOR:
        case ASR::reduction_opType::ReduceNEQV:
            return truth(false);
    }
    LCOMPILERS_ASSERT(false);
    return nullptr;
}

// `buffer(slot)`: the accumulator this thread owns. Built in one place so
// the slot the kernel initialises and the slot it accumulates into are
// spelled the same way.
inline ASR::expr_t* gpu_reduction_slot(Allocator &al, const Location &loc,
        ASR::symbol_t *buffer, ASR::expr_t *slot_index,
        ASR::ttype_t *scalar_type) {
    Vec<ASR::array_index_t> args;
    args.reserve(al, 1);
    ASR::array_index_t index;
    index.loc = loc;
    index.m_left = nullptr;
    index.m_right = slot_index;
    index.m_step = nullptr;
    args.push_back(al, index);
    return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_checked(al, loc,
        ASRUtils::EXPR(ASR::make_Var_t(al, loc, buffer)),
        args.p, args.n, ASRUtils::duplicate_type(al, scalar_type),
        ASR::arraystorageType::ColMajor, nullptr, false));
}

// The number of iterations of the loop index range `start:end`:
// `end - start + 1`, or zero when the range runs backwards. A launch
// numbers the iterations of a nest by the product of these, so a range
// that runs backwards must count as none, not as a negative number of
// iterations that two such ranges multiply into a positive one.
inline ASR::expr_t* gpu_loop_extent(Allocator &al, const Location &loc,
        ASR::expr_t *start, ASR::expr_t *end, ASR::ttype_t *int_type) {
    int64_t start_value = 0, end_value = 0;
    if (ASRUtils::extract_value(ASRUtils::expr_value(start), start_value)
            && ASRUtils::extract_value(ASRUtils::expr_value(end),
                end_value)) {
        // An extent that does not fit in integer(8) is left to the run
        // time, where the launch stops for it first
        // (gpu_checked_iteration_count).
        uint64_t span = static_cast<uint64_t>(end_value)
            - static_cast<uint64_t>(start_value);
        if (end_value < start_value || span < INT64_MAX) {
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
                end_value < start_value ? 0 : static_cast<int64_t>(span) + 1,
                int_type, ASR::integerbozType::Decimal));
        }
    }
    ASR::expr_t *extent = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc,
        ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc, end,
            ASR::binopType::Sub, start, int_type, nullptr)),
        ASR::binopType::Add, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
            loc, 1, int_type, ASR::integerbozType::Decimal)),
        int_type, nullptr));
    ASR::expr_t *nonempty = ASRUtils::EXPR(ASR::make_IntegerCompare_t(al,
        loc, end, ASR::cmpopType::GtE, start,
        ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
    return ASRUtils::EXPR(ASR::make_IfExp_t(al, loc, nonempty, extent,
        ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int_type,
            ASR::integerbozType::Decimal)), int_type, nullptr));
}

// The integer type a kernel numbers the iterations of a nest in, given the
// type of its widest loop index. Their number is the product of the extents,
// which can exceed the largest value of the indices' kind even when every
// index fits in it. A device that runs a launch of more iterations than the
// chunk limit in chunks (GpuDeviceCapabilities::chunked_launches) numbers
// the iterations of each chunk from 0, at most the limit, which is at most
// huge(0), so it numbers them in integer(4); one that runs every iteration
// in one launch numbers them in integer(8) where it indexes in it. Either
// way the type is never narrower than the loop indices: an integer(8) index
// keeps 64-bit index arithmetic. The host counts the iterations in
// integer(8) whatever the kernel numbers them in.
inline ASR::ttype_t* gpu_iteration_number_type(Allocator &al,
        const Location &loc, ASR::ttype_t *loop_int_type,
        const GpuDeviceCapabilities &caps) {
    int kind = std::max(ASRUtils::extract_kind_from_ttype_t(loop_int_type),
        caps.chunked_launches ? 4 : std::min(8, caps.max_index_kind));
    return kind == ASRUtils::extract_kind_from_ttype_t(loop_int_type)
        ? loop_int_type : ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
}

} // namespace LCompilers

#endif // LIBASR_PASS_GPU_OFFLOAD_PREFLIGHT_H
