#ifndef LIBASR_PASS_GPU_DECLINE_H
#define LIBASR_PASS_GPU_DECLINE_H

#include <string>

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

/*
Why a parallel loop was not offloaded to the GPU, as a value rather than as a
sentence. The pass that makes the decision (gpu_offload.cpp) and the pass that
lays out the launch (device_launch_expand.cpp) both raise these; the wording
the user sees is built in one place, from the reason and what little it
quotes, so that the decision and its phrasing cannot drift apart.

A decline is raised by the offloading pipeline, after the unsupported-construct
check (gpu_unsupported_check.h) has committed the loop to the device, so every
decline is a compile-time error: a loop the pipeline cannot lower yet is a gap
in this compiler, whatever the reason.
*/

// The device dialect a loop is being offloaded to. Nothing outside
// gpu_device_capabilities() below branches on this: it is the key the
// capability table is written against, not a thing to test for.
enum class GpuDevice {
    None,
    Metal,
    Cuda,
};

// How the device code computes the dot product of the four signed bytes of
// two integer(4) values, added to a third (gpu_dp4a.cpp).
enum class GpuByteDotProduct {
    // As the integer arithmetic it is written in.
    None,
    // In one instruction of the device (`__dp4a` of an NVIDIA GPU).
    Instruction,
    // In arithmetic on vectors of four signed bytes, which the device code
    // generator writes for the call.
    VectorArithmetic,
};

// The thresholds of the transformations of the parallel loops of a program
// (gpu_loop_fusion.cpp, gpu_time_skew.cpp, gpu_index_set_split.cpp) for one
// execution target, as parallel_loop_tuning() gives them for the target of a
// region. Zero or false is off, the default of every field, so a target whose
// fields are all off keeps its loops as written. The selection the user makes
// with --gpu-loop-transforms is already applied: a transformation it leaves
// out is off here, and nothing else reads that option.
struct ParallelLoopTuning {
    // A producer nest is fused into its consumer when the arithmetic the
    // fusion adds (every iteration that reads an element computes it) is at
    // most this many operations per byte of memory traffic it removes (a
    // store and a load per element): the order of the ratio of arithmetic
    // to memory throughput of the target. Zero: no fusion.
    int64_t fuse_ops_per_byte = 0;
    // Whether a fused array takes turns with its copy (`swap`) instead of
    // being copied back each time. Only fusion makes such copies.
    bool fuse_swap = false;
    // A nest is split into its interior and a frame only when, at run time,
    // it has at least this many iterations: on a small one the split nest
    // only takes longer. One is every nest, and needs no run-time test, as
    // a nest of no iterations does nothing either way. Zero: no split.
    int64_t split_min_iterations = 0;
    // Whether the interior of a split nest runs several iterations per
    // thread (`jam`) when its data fits the cache. Only a split nest is
    // jammed.
    bool split_jam = false;
    // Whether the parallel loops of a DO loop over time steps run in bands
    // of time steps that each stay in the cache.
    bool skew = false;

    // Whether any of the three transformations is on.
    bool any() const {
        return fuse_ops_per_byte > 0 || split_min_iterations > 0 || skew;
    }
};

// What the selected device can do, in the terms the offload passes need to
// reason in. Those passes ask what the device is capable of and never which
// device it is, so that everything a dialect can and cannot do is written
// down once -- in gpu_device_capabilities() -- and adding a dialect does not
// mean finding every place that named the old ones.
struct GpuDeviceCapabilities {
    // The dialect these answers describe. Nothing outside this struct
    // branches on it.
    GpuDevice device = GpuDevice::None;

    // The name a diagnostic calls the device by, such as "Metal".
    std::string name;

    // Whether a device was selected at all. When none was, the offload
    // passes have nothing to do.
    bool device_selected() const { return device != GpuDevice::None; }

    // --- Capabilities ---
    //
    // What the device can lower. These decide which loops go to the device
    // and how a kernel is lowered at all, so they are the same with and
    // without --fast. The unsupported-construct check reads them after both
    // modes have folded the same IF and SELECT CASE constructs, those whose
    // condition or selector is decided at compile time and references no
    // function; --fast alone also removes what its dead code removal judges
    // to have no effect. So a loop goes to the device in both modes or in
    // neither, unless its only unsupported construct is in what only --fast
    // removes, when it goes only with --fast.

    // The widest integer and real kind the device has a scalar type of, in
    // the kind numbers a Fortran program writes. A buffer reaches the device
    // as a block of bytes sized from the host element type, so a device
    // whose widest type is narrower than the host's would stride through
    // that buffer at the wrong size: it would read and write the wrong
    // elements, and nothing would say so. A loop touching data wider than
    // this cannot be offloaded.
    int max_integer_kind = 8;
    int max_real_kind = 8;

    // The widest integer kind the device indexes in: the kind it numbers
    // the iterations of a launch in, and so the widest loop index of an
    // offloaded loop it takes, and the widest offset_kind below. This is
    // about indexing, not values: a device may compute with integers wider
    // than it indexes in, and a kernel narrows an integer(8) subscript to
    // its offset kind only after the lower bound is subtracted
    // (gpu_offset_term_parts).
    int max_index_kind = 8;

    // Whether a device function may declare a local array whose extent is
    // only known once the kernel runs. Where it may not, such a local
    // becomes an argument that every caller gives the function, up to the
    // kernel, where the per-thread workspace machinery binds it to a slice
    // of a device buffer (gpu_device_workspace.cpp). A callee that is the
    // whole value of an assignment is spliced into the kernel body instead,
    // which turns its locals into kernel-level ones directly.
    bool device_function_runtime_sized_locals = true;

    // The widest integer or real kind of a value the lanes of an iteration
    // combine (GpuLaneReduce), when the tuning below gives them lanes.
    int lane_reduction_max_kind = 8;

    // Whether the slots a reduction fills, which the host folds right after
    // every launch, are allocated between lfortran_gpu_begin_host_allocations
    // and lfortran_gpu_end_host_allocations, so that the runtime keeps them
    // out of managed memory (lfortran_gpu_cuda.c): the host reading the slots
    // a kernel wrote would move each of their pages from the device and the
    // next launch move it back, one page fault at a time.
    bool reduction_slots_in_host_memory = false;

    int threads_per_block = 256;

    // Whether every variable and derived type that device code names gets a
    // name of its own (`<name>_gpu`, unique_symbols.cpp), rather than only
    // those named like a C++ keyword. The device language reserves names
    // beyond its keywords, which no list here keeps up with: the Metal
    // Shading Language has types such as `half` and attributes such as
    // `kernel` and `device`, all valid Fortran names.
    bool renames_all_device_data = false;

    // The most threads a launch with a reduction runs (gpu_offload.cpp):
    // each runs every reduction_threads-th iteration in a grid-stride loop
    // and accumulates them in its own slot, so the host folds at most this
    // many slots. On an MI300A a dot product of 2**27 elements reads at
    // 3.6 TB/s with 2**17 threads, and the fold of their 1 MB of slots takes
    // 0.1 ms. It is computed after the tuning below, from the
    // reduction_warp_slots in effect.
    int64_t reduction_threads = 131072;

    // Whether a REDUCE of an array, whose elements every iteration names
    // the same, is combined on the device (GpuReduceCombine): the threads
    // of a block combine what they accumulated, each block leaves its part
    // in a scratch buffer of the launch, and the block that finishes last,
    // which an atomic counter tells, combines the parts in the order of the
    // blocks and applies them to the elements. The host never reads them,
    // so it does not wait for the launch. Where it is not, such a loop is
    // an error.
    bool array_reductions = false;

    // Whether a launch of more iterations than the chunk limit
    // (PassOptions::gpu_chunk_limit) runs its kernel once per chunk of the
    // iteration space (device_launch_expand.cpp). Where it does not, one
    // launch runs every iteration.
    bool chunked_launches = false;

    // How many bytes of stack a thread of a kernel has. Late kernel storage
    // placement spills private arrays that do not fit to per-thread slices
    // of global workspace buffers; it never changes their locality.
    int64_t thread_stack_bytes = 0;

    // The integer kind a kernel computes the offset of an element in an
    // array in. Like the host's array descriptors, the offsets are 64-bit
    // only with --descriptor-index-64, and only on a device that indexes in
    // 64 bits (offsets_follow_descriptor_index_64); otherwise a launch stops
    // before it hands a kernel an array of more than huge(0) elements.
    int offset_kind = 4;

    // --- Tuning ---
    //
    // How to make a kernel fast on the device. Only --fast sets these
    // (gpu_device_capabilities); the default of every field is off, so that
    // without --fast an iteration runs on one thread, a nest is numbered in
    // one flat range, every thread of a reduction has a slot of its own,
    // nothing is read as a vector and no pass unrolls a loop. The unrolling
    // of the plain lowering does not depend on them: the grid-stride loop
    // of a reduction (gpu_offload.cpp) and the `#pragma unroll` of CUDA
    // device code (asr_to_cuda.cpp) are emitted in every mode.

    // How many threads may run one iteration of a kernel together, its
    // lanes: the threads of one SIMD-group, which wait for each other
    // cheaply and see each other's writes after such a wait. One means an
    // iteration runs on one thread (see gpu_vector_lanes.cpp).
    int lanes_per_iteration = 1;
    // A launch gets lanes only when it has at most this many iterations;
    // with more, the iterations alone fill the GPU.
    int64_t lanes_iterations_max = 0;
    // And a kernel whose lanes read along a column of an array that each
    // iteration takes a column of (gpu_vector_lanes.cpp, `pays_at_any_size`)
    // gets them up to this many: one lane per iteration would read 32
    // columns at once there, and lanes read one.
    int64_t lanes_column_iterations_max = 0;
    // The lanes a kernel of that second kind gets, when more than
    // lanes_per_iteration: the whole block of threads (one iteration per
    // block), which combine and wait for each other through shared memory.
    // Zero keeps lanes_per_iteration.
    int lanes_column_block = 0;
    // A launch of at most `lanes_block_iterations_max` iterations gives
    // each the lanes of a whole block, `lanes_block` of them, where the
    // device combines their values across SIMD-groups; zero or one means
    // an iteration never has more lanes than lanes_per_iteration. A
    // launch of so few iterations leaves most of the GPU idle even with
    // 32 lanes, and the lanes then sit in different warps whose results
    // meet in shared memory behind a block barrier.
    int lanes_block = 1;
    int64_t lanes_block_iterations_max = 0;
    // A kernel that reads vectors of 16 bytes (gpu_wide_loads.cpp) gives
    // each iteration a block of this many threads, all its lanes, as a
    // hand-written matrix-vector product gives the rows of a block: twice
    // the lanes of a warp keep twice as many loads in flight for each row,
    // with no more registers. Zero keeps lanes_per_iteration.
    int lanes_wide = 0;
    // A kernel whose lanes share out a sum that reads across the columns of
    // an array, each lane its own column, while one lane per iteration
    // would read along them with consecutive threads (gpu_vector_lanes.cpp,
    // give_lanes), gets lanes only for a launch of at most this many
    // iterations: so few that one thread per iteration leaves the GPU
    // nearly idle, each waiting on one load after another. Zero gives such
    // a kernel no lanes.
    int64_t lanes_scattered_iterations_max = 0;
    // Whether the lanes of an iteration can share a loop that accumulates
    // into private scalars and combine what each lane accumulated
    // (GpuLaneReduce).
    bool lane_reductions = false;
    // Whether such a loop may accumulate a real (or complex) value too. The
    // lanes regroup the sum the source computes in order, which changes its
    // rounding, so only fast math (PassOptions::fast_math) permits it; an
    // integer sum is exact in any order and needs only lane_reductions.
    bool lane_real_reductions = false;
    // Whether the lanes of an iteration share loops whose iterations are
    // independent (gpu_vector_lanes.cpp), and not only reductions.
    bool lane_independent_loops = false;
    // Whether, in a reduction loop whose body holds a reduction loop of a
    // fixed number of iterations of at least half the lanes (the 64 codes
    // of a group of a quantized matrix-vector product), the lanes share
    // out the inner loop and all go through the outer one, instead of one
    // iteration of the outer loop per lane: the lanes then read along the
    // inner loop's consecutive elements, not a group's length apart.
    bool lane_inner_reductions_first = false;

    // Whether adjacent elements an iteration reads together may be read as
    // one vector (gpu_wide_loads.cpp).
    bool wide_loads = false;

    // The number of iterations the threads of one block of a loop nest
    // of two or more dimensions cover along the dimension its stores are
    // contiguous in; the block's other threads cover a second dimension.
    // A block then reads a two-dimensional neighbourhood of an array
    // instead of a single run of one of its columns, so a stencil reuses
    // what its neighbours in the other dimension loaded. Zero numbers the
    // iterations of a nest in one flat range.
    int tile_width = 0;

    // How many copies of the body of a short sequential loop of device code
    // gpu_sequential_unroll makes. One leaves the loops as they are.
    int sequential_loop_unroll_factor = 1;

    // The thresholds of the transformations of the parallel loops of a
    // program for a region of this device (parallel_loop_tuning): set only
    // on a device where they have been measured. Elsewhere the loops are
    // kept as written.
    ParallelLoopTuning parallel_loops;

    // The device code a sum of the products of the four signed bytes of two
    // integer(4) values is turned into (gpu_dp4a.cpp), as `__dp4a(a, b, c)`.
    GpuByteDotProduct byte_dot_product = GpuByteDotProduct::None;
    // Whether the device picks the bytes of a word from the eight bytes of
    // two, in one instruction (`__byte_perm`), which gpu_dp4a.cpp then uses
    // for a byte of a word placed in the low byte of a constant.
    bool byte_permute = false;

    // Whether the threads of a warp combine their accumulators of a
    // reduction with shuffles (GpuLaneReduce), so that a launch with a
    // reduction has one slot per warp instead of one per thread. The host
    // then folds a 32nd of the slots, and a launch can run many more
    // threads than the host could fold the slots of.
    bool reduction_warp_slots = false;

    // Whether --descriptor-index-64 makes offset_kind 8: whether the device
    // indexes in 64 bits (max_index_kind). Where it does not, the flag does
    // not help an array of more than huge(0) elements, and a diagnostic
    // must not suggest it.
    bool offsets_follow_descriptor_index_64() const {
        return max_index_kind >= 8;
    }

    // Whether the device has a scalar type of the same in-memory width as
    // `t`. Every dialect shares a floor -- the widths in
    // gpu_scalar_width_supported() -- and the kinds above narrow it further.
    bool has_scalar_type(ASR::ttype_t *t) const;

    // Whether `t` is a width the shared floor has and this device has not.
    // This is the question "does this device narrow it", which is not the
    // same as "can this device take it": a type the shared floor already
    // turns down is nothing this device narrowed.
    bool narrows_scalar_type(ASR::ttype_t *t) const;

    // Whether this device narrows the shared floor at all. When it does not,
    // a sweep of every symbol reaching the kernel against this device's type
    // set would only ask again what the kernel-argument and kernel-local
    // checks already ask on every device.
    bool narrows_scalar_types() const;

    // Whether `t` is a real wider than every floating point type this device
    // has -- `real(8)` on a device with no 64-bit float, or a real wider than
    // the shared floor on any device. No lowering could give such data a
    // device representation, which is what sets it apart from every other
    // type this device turns down.
    bool lacks_real_width(ASR::ttype_t *t) const;

    // Whether the pass splices device callees into the kernel body for this
    // device. It does so exactly when a device function may not declare a
    // run-time sized local. The splice is also what can leave a section of a
    // section in the body -- an address no device pointer can express -- so
    // the pass looks for that shape exactly when it splices.
    bool splices_device_functions() const {
        return !device_function_runtime_sized_locals;
    }
};

enum class GpuDeclineReason {
    None,

    // --- the shape of the loop itself ---
    LoopNestShape,
    LoopNestNotCopyable,
    // A loop still assigned to the device once the offload pass is done,
    // which the pass never reached.
    LoopNotLowered,
    ReductionClause,
    // A REDUCE of an array (`name`), which the device combines in place
    // (gpu_offload.cpp): on a device that does not, of a type or an
    // operation it does not combine (`type`, the element type), referenced
    // other than as elements every iteration names the same (`a(k)`, not
    // `a(i)`, which would need atomic updates), or in a loop that does not
    // run in a grid-stride loop (a cycle of the loop, or a scalar it defines
    // that is used after it).
    ArrayReductionDevice,
    ArrayReductionType,
    ArrayReductionElement,
    ArrayReductionLoop,
    LoopWithoutIndex,
    IncompleteLoopHead,
    // A loop index of an integer kind wider than the device numbers the
    // iterations of a launch in (GpuDeviceCapabilities::max_index_kind).
    LoopIndexKind,
    StridedLoop,

    // --- what the pass's own lowering cannot yet do to the body ---
    StructElementGather,
    UnsizedLocalArray,
    // An array of LOCAL locality that a thread cannot hold a copy of its
    // own of: its type is not one a thread holds as a local, it is a
    // coarray, an ASSOCIATE around the loop names it, or the body has an
    // ASSOCIATE the kernel cannot inline.
    LocalityElementType,
    LocalityCoarray,
    LocalityNamedByAssociate,
    LocalityAssociateNotInlined,
    AliasTemporaryRuntimeSized,
    UngatherableStridedSection,
    // A section passed to a procedure has to be copied into a contiguous
    // per-thread buffer, but a dimension before its last has an extent that
    // changes from one iteration to the next, so no buffer the host sizes
    // can hold it contiguously.
    SectionLeadingExtentVaries,
    // A section passed to a procedure has to be copied into a contiguous
    // per-thread buffer before the statement that makes the call, but no
    // such copy serves the call (see GpuSectionConflict): a do while
    // condition or a FORALL evaluates it again after changing a value it
    // depends on, a condition it is evaluated under calls a procedure that
    // is not pure, or a construct has no place for the copy (see
    // GpuSectionSite).
    SectionCopyNotPlaceable,
    DeviceFunctionInlining,
    DeviceFunctionImplementation,
    // A call in device code hands a dummy procedure no routine the device
    // can call in its place: a dummy procedure of the loop's host, a
    // procedure pointer, or nothing, for an absent optional one (see
    // gpu_specialize_dummy_procedures).
    DummyProcedureUnbound,
    RecursiveDeviceFunction,
    FunctionResultAllocation,
    NestedArraySection,
    WorkspaceNotSizeableOnHost,
    // An allocatable array component of a derived-type local of device
    // code, which has no heap to allocate it from, whose shape cannot be
    // told on entry to the routine (see gpu_device_struct_storage.cpp).
    StructComponentNotSizeable,
    // An array on the device heap (see gpu_device_heap.cpp) used in a way
    // the heap does not lower yet; the name says which array and how.
    HeapArrayUse,
    // An exit of a construct that is not a loop, such as a BLOCK.
    ExitOfConstruct,
    // A named cycle inside a do concurrent nested in the body, which may
    // be of that loop or of the offloaded one: ASR does not keep the name
    // of a do concurrent.
    NamedCycleInNestedConcurrent,

    // --- what the device has no type for ---
    LocalTypeWidth,
    SymbolTypeNotRepresentable,
    WideTypeNotOnDevice,

    // --- what the device has no way to run ---
    // These, and every reason below them, name a thing rather than state a
    // fact, and so read as "the gpu backend does not support <thing>".
    StatementIo,
    // A `stop` or `error stop` whose stop code is a character value
    // computed at run time, which the host cannot repeat after the launch
    // (see gpu_offload_stop.h).
    StopCodeNotConstant,
    // A procedure that can stop, which is given hidden arguments, but is
    // also passed as an actual argument or is not a copy the kernel owns.
    StoppingProcedureShared,
    // A scalar the loop defines whose value is kept after it, of a type
    // the buffer that carries the value back to the host cannot hold:
    // `type_name` says which ("complex(4)", "character", "allocatable").
    LiveoutScalar,
    // An optional dummy argument the loop may define and whose value is
    // kept after it, which the loop passes on to an optional dummy
    // argument of a procedure: each thread passes its private copy, which
    // is present whether or not the argument is.
    LiveoutOptionalPassedOn,
    // A part of a derived-type variable the loop defines (`name`) that no
    // thread can keep a private copy of: an allocatable component, a part
    // of a polymorphic, allocatable or pointer variable, the whole of a
    // value with allocatable or pointer parts or too large for a thread,
    // or a value a procedure defines in place that the loop also keeps a
    // copy of a part of, or names a scalar part of.
    LiveoutDerivedType,

    // --- the layout of a kernel argument: derived types ---
    StructDeclarationUnknown,
    StructNonDataMember,
    StructPointerMember,
    StructAllocatableArrayMember,
    StructAssumedShapeArrayMember,
    StructMemberTypeWidth,
    StructMemberNotNumeric,
    // A derived-type constant device code reads, such as a named constant,
    // with a component the device struct cannot be given a value of (see
    // gpu_struct_constant_unsupported_component); the name is the component.
    StructConstantComponent,
    // An array of derived-type values given by a constant, such as a named
    // constant array of a derived type, which device code has no value
    // representation for.
    StructArrayConstant,

    // --- the layout of a kernel argument: polymorphic arguments ---
    ClassComponentArrayRank,
    ClassComponentArrayExtents,
    ClassDeclarationUnknown,
    ClassNonDataComponent,
    ClassAllocatableComponent,
    UnlimitedPolymorphicArgument,
    PolymorphicArrayArgument,

    // --- the layout of a kernel argument: everything else ---
    ArrayElementTypeWidth,
    ArrayElementNotNumeric,
    // A per-thread workspace the launch layout cannot size, found when the
    // launch is expanded. The host pre-flight in gpu_offload asks the same
    // question of the loop, but of the loop as it stands before the passes
    // that create such a workspace have run.
    LaunchVlaExtentNotRebuildable,
    KernelArgumentCountMismatch,
    NestedAllocatableComponent,
    // The kernel names an allocatable scalar component, which reaches the
    // device only as the host's bytes (see `gpu_component_is_opaque`).
    AllocatableScalarComponentUse,
    // The kernel assigns a whole value of a derived type holding an
    // allocatable scalar component, which would have to be allocated.
    AllocatableScalarComponentCopy,
    MissingArgument,
    ScalarTypeWidth,
    ScalarNotNumeric,
    ScalarKindMismatch,
};

// Where a section passed to a procedure is evaluated, as far as copying it
// into a contiguous buffer is concerned. `Statement` is the one site where
// the copy can be placed: right before the statement that makes the call.
enum class GpuSectionSite {
    Statement,
    WhileCondition,
    ConditionalExpression,
    ImpliedDo,
    Forall,
    Where,
    SelectType,
    SelectRank,
    Construct,
};

// Why a copy placed before the statement cannot serve a section evaluated
// at a site other than `Statement`.
enum class GpuSectionConflict {
    // The construct has no place for the copy: a WHERE, a SELECT TYPE, a
    // SELECT RANK, an implied DO or a construct not known to this pass.
    NoPlace,
    // The construct changes a value that the section, or a condition it
    // is evaluated under, depends on before evaluating it again.
    ValueChanges,
    // A condition the section is evaluated under calls a procedure that
    // is not pure, which the copy would have to call again.
    ImpureCondition,
};

// Where a section is evaluated, and why no copy before the statement
// serves it when that site is not `Statement`.
struct GpuSectionPlace {
    GpuSectionSite site = GpuSectionSite::Statement;
    GpuSectionConflict conflict = GpuSectionConflict::NoPlace;
};

// A decline, with the little the message quotes alongside it.
struct GpuDecline {
    GpuDeclineReason reason = GpuDeclineReason::None;
    // The name the message names: a local, a workspace, a component, or the
    // routine an unsupported statement was found in.
    std::string name;
    // The element type the decline is about, when the reason is about a
    // type, which the message names.
    ASR::ttype_t *type = nullptr;
    // The declared type of the variable as the source spells it, for a
    // type `type` cannot name by itself (a derived type).
    std::string type_name;
    // Where the section is evaluated, when the reason is about a section,
    // and why no copy placed before the statement serves it.
    GpuSectionSite site = GpuSectionSite::Statement;
    GpuSectionConflict conflict = GpuSectionConflict::NoPlace;

    GpuDecline() = default;
    explicit GpuDecline(GpuDeclineReason reason_) : reason(reason_) {}
    GpuDecline(GpuDeclineReason reason_, const std::string &name_)
        : reason(reason_), name(name_) {}
    GpuDecline(GpuDeclineReason reason_, const std::string &name_,
            ASR::ttype_t *type_)
        : reason(reason_), name(name_), type(type_) {}
    GpuDecline(GpuDeclineReason reason_, const std::string &name_,
            const GpuSectionPlace &place)
        : reason(reason_), name(name_), site(place.site),
          conflict(place.conflict) {}

    bool declined() const { return reason != GpuDeclineReason::None; }
};

// Which device the pass options select, if any.
GpuDevice gpu_device_selected(const PassOptions &pass_options);

// What that device is capable of. The one place a dialect's name decides
// anything. The first gives the capabilities of a device, with every tuning
// field off; the second adds the tuning when the options ask for --fast,
// and is one of the two places that read the mode (the other is
// PassManager::pipeline_pass_runs).
GpuDeviceCapabilities gpu_device_capabilities(GpuDevice device);
GpuDeviceCapabilities gpu_device_capabilities(const PassOptions &pass_options);

// The thresholds of the loop transformations for a parallel region whose
// execution target is `exec_target`: those of the selected device for
// ExecDevice, all off for every other target.
ParallelLoopTuning parallel_loop_tuning(const PassOptions &pass_options,
    ASR::exec_targetType exec_target);

// Whether `name` is one the program can have written, which a diagnostic
// may show. A Fortran name begins with a letter (F2018 6.2.2), and every
// name the compiler makes up for a temporary does not.
bool gpu_source_name(const std::string &name);

// The whole clause the diagnostic reads, lowercase and naming nothing
// internal. This is the only place the wording of a decline is written.
std::string gpu_decline_message(const GpuDecline &decline);

void report_gpu_decline(const PassOptions &options, const Location &where,
    const GpuDecline &decline);

} // namespace LCompilers

#endif // LIBASR_PASS_GPU_DECLINE_H
