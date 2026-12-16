#include <algorithm>
#include <cctype>
#include <limits>

#include <libasr/asr_utils.h>
#include <libasr/codegen/gpu_utils.h>
#include <libasr/pass/gpu_decline.h>
#include <libasr/pass/gpu_loop_utils.h>

namespace LCompilers {

void report_gpu_decline(const PassOptions &options, const Location &where,
        const GpuDecline &decline) {
    LCOMPILERS_ASSERT(decline.declined());
    if (!options.diagnostics) return;
    std::string why = gpu_decline_message(decline);
    // The loop was committed to the device by the unsupported-construct
    // check, so a decline is a lowering this compiler does not have yet:
    // an error, which no flag turns into CPU execution.
    options.diagnostics->message_label(
        "parallel loop cannot be offloaded to the GPU yet: " + why,
        {where}, why, diag::Level::Error, diag::Stage::ASRPass);
}

GpuDevice gpu_device_selected(const PassOptions &pass_options) {
    if (pass_options.gpu_offload_metal) return GpuDevice::Metal;
    if (pass_options.gpu_offload_cuda) return GpuDevice::Cuda;
    return GpuDevice::None;
}

// Everything the offload machinery knows about what a dialect can lower, in
// one table. A pass that needs a new answer about a device grows a field here
// rather than a test of `device` where the question is asked. Only the
// capabilities are set here; gpu_device_tuning() below adds the tuning.
GpuDeviceCapabilities gpu_device_capabilities(GpuDevice device) {
    GpuDeviceCapabilities caps;
    caps.device = device;
    switch (device) {
        case GpuDevice::Metal:
            caps.name = "Metal";
            // The Metal Shading Language has `float`, `half` and `bfloat`
            // but no 64-bit floating point type. Its `long` is a 64-bit
            // integer, so integer(8) values are computed in their own width.
            caps.max_real_kind = 4;
            // Metal kernels number their iterations, and compute element
            // offsets, in 32 bits; 64-bit indexing is a separate design
            // (#16569, #16578). An integer(8) loop index is not taken yet.
            caps.max_index_kind = 4;
            // Metal shaders have neither variable-length arrays nor a heap,
            // so a device function cannot declare a local whose extent is
            // only known once the kernel runs.
            caps.device_function_runtime_sized_locals = false;
            // A SIMD-group's `simd_sum`, `simd_product`, `simd_min` and
            // `simd_max` combine 32-bit integers and floats.
            caps.lane_reduction_max_kind = 4;
            caps.threads_per_block = 64;
            // A kernel is compiled for the GPU that runs it, so this is the
            // smallest stack of a device Metal runs on. An Apple silicon Mac
            // gives a thread 256 KiB (a local array of 65,500 `float`s is
            // rejected with "Compute function exceeds available stack
            // space", one of 65,400 is not), the Apple Paravirtual device of
            // a macOS virtual machine 64 KiB (65,472 bytes build, 65,520 are
            // rejected with "Compilation failed").
            caps.thread_stack_bytes = 64 * 1024;
            // A launch of more than huge(0) iterations, which a nest of
            // integer(4) loops can have, runs in chunks the kernel numbers
            // in 32 bits.
            caps.chunked_launches = true;
            caps.renames_all_device_data = true;
            break;
        case GpuDevice::Cuda:
            caps.name = "CUDA";
            // CUDA C++ has `double` and `long long`, so it narrows nothing
            // the shared width table permits.
            //
            // CUDA C++ has no variable-length arrays either -- a device
            // function's locals are laid out in registers and local memory
            // whose size the compiler has to know -- so a run-time sized
            // local has to be moved to kernel scope here too.
            caps.device_function_runtime_sized_locals = false;
            // A CUDA thread has at most 512 KiB of local memory, where its
            // stack lives (CUDA C++ Programming Guide, "Features and
            // Technical Specifications", compute capability 2.0 and up).
            caps.thread_stack_bytes = 512 * 1024;
            caps.chunked_launches = true;
            caps.reduction_slots_in_host_memory = true;
            break;
        case GpuDevice::None:
            break;
    }
    return caps;
}

// The thresholds of the loop transformations on a device where they were
// measured, less those --gpu-loop-transforms leaves out.
static ParallelLoopTuning gpu_loop_tuning(const PassOptions &pass_options) {
    ParallelLoopTuning t;
    if (gpu_loop_transform_enabled(pass_options, GpuLoopFuse)) {
        // The order of a GPU's ratio of arithmetic to memory throughput.
        t.fuse_ops_per_byte = 64;
        t.fuse_swap = gpu_loop_transform_enabled(pass_options, GpuLoopSwap);
    }
    if (gpu_loop_transform_enabled(pass_options, GpuLoopSplit)) {
        // --gpu-split-min-iterations=0 asks for no minimum, which is one
        // iteration here: zero would turn the split off.
        t.split_min_iterations = std::max<int64_t>(
            pass_options.gpu_split_min_iterations, 1);
        t.split_jam = gpu_loop_transform_enabled(pass_options, GpuLoopJam);
    }
    t.skew = gpu_loop_transform_enabled(pass_options, GpuLoopSkew);
    return t;
}

// How to make the kernels of a device fast: the tuning fields, which
// --fast alone asks for. A field this leaves alone keeps its default,
// which is off.
static void gpu_device_tuning(GpuDeviceCapabilities &caps,
        const PassOptions &pass_options) {
    switch (caps.device) {
        case GpuDevice::Metal:
            // Every Apple GPU runs SIMD-groups of 32 threads, which are the
            // lanes of an iteration and combine what they accumulated.
            caps.lanes_per_iteration = 32;
            caps.lanes_iterations_max = 1024;
            caps.lane_reductions = true;
            caps.lane_real_reductions = pass_options.fast_math();
            caps.lane_independent_loops = true;
            // As many as the 32-bit thread index of a kernel numbers.
            caps.lanes_column_iterations_max =
                std::numeric_limits<int32_t>::max() / 32;
            caps.sequential_loop_unroll_factor = 16;
            // The device code generator writes `__dp4a` as arithmetic on
            // vectors of signed bytes; Metal has no byte permute.
            caps.byte_dot_product = GpuByteDotProduct::VectorArithmetic;
            break;
        case GpuDevice::Cuda:
            // A warp: one warp loads one contiguous 128-byte line of a
            // `float` array, and a block of 256 threads covers 8 of them.
            caps.tile_width = 32;
            // The loop transformations were measured with CUDA; its CPU
            // emulation and HIP compile the same device code.
            caps.parallel_loops = gpu_loop_tuning(pass_options);
            if (pass_options.gpu_cuda_warps) {
                // `__dp4a` and `__byte_perm` are instructions of an NVIDIA
                // GPU. The CPU emulation and HIP keep the integer
                // arithmetic the program wrote.
                caps.byte_dot_product = GpuByteDotProduct::Instruction;
                caps.byte_permute = true;
                // A warp of 32 threads runs the lanes of an iteration;
                // neither the CPU emulation (which runs the threads of a
                // block one after another) nor HIP (64-wide wavefronts) has
                // them yet. An H100 keeps about 230,000 threads resident, so
                // a launch of up to 65,536 iterations of 32 lanes each still
                // fits it a few times over.
                caps.lanes_per_iteration = 32;
                caps.lanes_iterations_max = 65536;
                caps.lanes_column_iterations_max = 1024;
                caps.lanes_block_iterations_max = 1024;
                // Lanes that read one column together: 32 of them read 256
                // bytes of it at a time, and a whole block 2 KB, which keeps
                // the memory channels of an H200 busier (a column sum over
                // 12,288 columns of 12,288 `real(8)` reads 3.2 TB/s with a
                // warp per column and 4.4 TB/s with a block).
                // The block combines the sums of its lanes in a different
                // order than a warp does: a reassociation, which only fast
                // math permits.
                if (pass_options.fast_math()) {
                    caps.lanes_column_block = caps.threads_per_block;
                }
                caps.lane_reductions = true;
                caps.lane_real_reductions = pass_options.fast_math();
                caps.reduction_warp_slots = true;
                // The lanes share the loops of an iteration whose iterations
                // are independent too (the scaling of a vector by its norm,
                // once a reduction has summed it), where one lane would run
                // them all while the other 31 wait.
                caps.lane_independent_loops = true;
                caps.lane_inner_reductions_first = true;
                caps.wide_loads = true;
                caps.lanes_block = caps.threads_per_block;
                // A matrix-vector product of 5120 rows and 17408 columns, 4
                // rows per iteration, took 39 us with a warp per iteration
                // and 27 with two (26 us in hand-written CUDA); one of 34816
                // rows and 5120 columns 52 and 49 (48).
                caps.lanes_wide = 64;
                // 1024 iterations are 32 warps, which an H200 (8,448
                // resident warps) runs on a few of its 132 multiprocessors.
                caps.lanes_scattered_iterations_max = 1024;
            }
            if (pass_options.gpu_offload_hip) {
                // ROCm's device compiler does not unroll a loop whose trip
                // count it does not know, so a thread waits for each load of
                // such a loop before it issues the next. Four at a time made
                // a matrix-vector product (a thread per row, a loop over the
                // columns) 3x faster on an MI300A, and n-body 18%; eight
                // made other kernels slower.
                caps.sequential_loop_unroll_factor = 4;
            }
            break;
        case GpuDevice::None:
            break;
    }
}

GpuDeviceCapabilities gpu_device_capabilities(const PassOptions &pass_options) {
    GpuDeviceCapabilities caps = gpu_device_capabilities(
        gpu_device_selected(pass_options));
    // The tuning is decided here and in the pass pipeline
    // (pipeline_pass_runs) only; fast math is also read by the device code
    // generator and the driver. Without --fast a kernel is the plain
    // lowering of its loop, which is what a program is debugged against.
    // The unsupported-construct check reads only the capabilities, which do
    // not depend on the mode. Before it, both modes fold the same IF and
    // SELECT CASE constructs, those whose condition or selector is decided
    // at compile time and references no function; --fast alone also removes
    // what its dead code removal judges to have no effect (pass_manager.h).
    // So a loop goes to the device in both modes or in neither, unless its
    // only unsupported construct is in what only --fast removes, when it
    // goes only with --fast.
    if (pass_options.fast) {
        gpu_device_tuning(caps, pass_options);
    }
    if (pass_options.descriptor_index_64
            && caps.offsets_follow_descriptor_index_64()) {
        caps.offset_kind = 8;
    }
    if (caps.device == GpuDevice::Cuda && !pass_options.gpu_offload_hip) {
        // The host folds one slot per thread, so on an H100 PCIe a dot
        // product of 2**27 elements read at 1.63 TB/s with 2**16 threads
        // and at 1.22 TB/s with 2**17; a 2-norm and a maximum lost 40% with
        // 2**17. Where the threads of a warp share a slot the host folds a
        // 32nd of them, and the threads should be as many as the GPU keeps
        // resident: an H200 reads a 2-norm of 2**27 elements at 4.0 TB/s with
        // 2**18 threads, at 3.5 TB/s with 2**17, and at 1.6 TB/s with 2**16,
        // where the kernel's strides collide in the memory channels.
        caps.reduction_threads = caps.reduction_warp_slots ? 262144 : 65536;
        // An NVIDIA GPU and the CPU emulation of one (asr_to_gpu_c.h,
        // GpuReduceCombine). HIP's wavefronts of 64 threads and Metal have
        // no lowering of it yet.
        caps.array_reductions = true;
    }
    return caps;
}

ParallelLoopTuning parallel_loop_tuning(const PassOptions &pass_options,
        ASR::exec_targetType exec_target) {
    if (exec_target == ASR::exec_targetType::ExecDevice) {
        return gpu_device_capabilities(pass_options).parallel_loops;
    }
    // Host threads, like every other target, start with every
    // transformation off. Each region there is a fork-join, so a
    // transformation that adds regions can lose what it gains: time
    // skewing multiplies the regions by the number of bands, and a fusion
    // without the swap adds a region that copies back per time step. One is
    // turned on for them only with a measurement that shows it wins.
    return ParallelLoopTuning();
}

bool GpuDeviceCapabilities::has_scalar_type(ASR::ttype_t *t) const {
    if (t == nullptr) return false;
    // The width table every device we emit for shares: a kind the table
    // turns down has no device type of the host's width anywhere.
    if (!gpu_scalar_width_supported(t)) return false;
    switch (t->type) {
        case ASR::ttypeType::Real:
            return ASR::down_cast<ASR::Real_t>(t)->m_kind <= max_real_kind;
        case ASR::ttypeType::Integer:
            return ASR::down_cast<ASR::Integer_t>(t)->m_kind
                <= max_integer_kind;
        default:
            return true;
    }
}

bool GpuDeviceCapabilities::narrows_scalar_type(ASR::ttype_t *t) const {
    if (t == nullptr) return false;
    return gpu_scalar_width_supported(t) && !has_scalar_type(t);
}

bool GpuDeviceCapabilities::narrows_scalar_types() const {
    return max_integer_kind < 8 || max_real_kind < 8;
}

bool GpuDeviceCapabilities::lacks_real_width(ASR::ttype_t *t) const {
    return t != nullptr && ASR::is_a<ASR::Real_t>(*t) &&
        ASR::down_cast<ASR::Real_t>(t)->m_kind > max_real_kind;
}

// "a" or "an", for a kind the message puts an article in front of:
// `integer(2)` takes one and `real(4)` the other.
static std::string article(const std::string &word) {
    if (word.empty()) return "a ";
    switch (word[0]) {
        case 'a': case 'e': case 'i': case 'o': case 'u':
            return "an ";
        default:
            return "a ";
    }
}

bool gpu_source_name(const std::string &name) {
    return !name.empty() && std::isalpha(static_cast<unsigned char>(name[0]))
        && !ASRUtils::is_compiler_generated_name(name);
}

// The routine an unsupported statement was found in, when it was reached
// through a call rather than written in the loop body.
static std::string in_routine(const GpuDecline &decline) {
    if (decline.name.empty()) return "";
    return " in '" + decline.name + "'";
}

std::string gpu_decline_message(const GpuDecline &decline) {
    // The kind as a user writes it, for the reasons that name one.
    std::string type_name = decline.type != nullptr
        ? gpu_scalar_type_name(decline.type) : std::string("that type");
    // The reasons that name a thing the device has no support for all read
    // the same way; the rest already state a fact of their own.
    std::string unsupported = "the gpu backend does not support ";
    switch (decline.reason) {
        case GpuDeclineReason::None:
            return "";

        case GpuDeclineReason::LoopNestShape:
            return "the loop is not a single, perfectly nested loop nest";
        case GpuDeclineReason::LoopNestNotCopyable:
            return "the loop body cannot be copied into a gpu kernel";
        case GpuDeclineReason::LoopNotLowered:
            return "the loop was not lowered for the gpu";
        case GpuDeclineReason::ReductionClause:
            return "a reduction has no gpu lowering yet";
        case GpuDeclineReason::ArrayReductionDevice:
            return "the reduction of array '" + decline.name + "' has no "
                "lowering for this gpu yet; only cuda combines a reduction "
                "of an array on the device";
        case GpuDeclineReason::ArrayReductionType:
            return "the reduction of array '" + decline.name + "' of "
                + type_name + " has no gpu lowering: the gpu combines a "
                "reduction of an array of integer or real of kind 4 or 8 "
                "with +, -, *, max or min only";
        case GpuDeclineReason::ArrayReductionElement:
            return "array '" + decline.name + "' of a reduction is "
                "referenced other than as an element whose subscripts are "
                "the same in every iteration; elements an iteration "
                "chooses would need atomic updates";
        case GpuDeclineReason::ArrayReductionLoop:
            return "the reduction of array '" + decline.name + "' is in a "
                "loop that cycles, or that defines a scalar used after "
                "it, which has no gpu lowering yet";
        case GpuDeclineReason::LoopWithoutIndex:
            return "the loop has no index";
        case GpuDeclineReason::IncompleteLoopHead:
            return "the loop head is incomplete";
        case GpuDeclineReason::LoopIndexKind:
            return "the loop index is " + type_name + ", but the gpu "
                "numbers the iterations of a loop in a narrower integer";
        case GpuDeclineReason::StridedLoop:
            return "the loop has a stride the gpu index arithmetic "
                "cannot express";

        case GpuDeclineReason::StructElementGather:
            return "a derived-type element cannot be gathered for the gpu";
        case GpuDeclineReason::UnsizedLocalArray:
            return "local array '" + decline.name +
                "' has no extent the gpu can use";
        case GpuDeclineReason::LocalityElementType:
            return "array '" + decline.name + "' of local locality is of "
                "type " + decline.type_name + ", which a gpu thread cannot "
                "hold a copy of";
        case GpuDeclineReason::LocalityCoarray:
            return "array '" + decline.name + "' of local locality is a "
                "coarray, which a gpu thread cannot hold a copy of";
        case GpuDeclineReason::LocalityNamedByAssociate:
            return "array '" + decline.name + "' of local locality is "
                "named by an associate construct around the loop";
        case GpuDeclineReason::LocalityAssociateNotInlined:
            return "array '" + decline.name + "' of local locality cannot "
                "be given a copy per gpu thread: the loop body has an "
                "associate construct the gpu kernel cannot inline";
        case GpuDeclineReason::AliasTemporaryRuntimeSized:
            return "an aliased assignment needs a run-time sized temporary";
        case GpuDeclineReason::UngatherableStridedSection:
            return "a strided section cannot be gathered for the gpu";
        case GpuDeclineReason::SectionLeadingExtentVaries:
            return "the section of '" + decline.name + "' passed to a "
                "procedure changes its extent between iterations in a "
                "dimension other than its last";
        case GpuDeclineReason::SectionCopyNotPlaceable: {
            std::string where, before;
            switch (decline.site) {
                case GpuSectionSite::WhileCondition:
                    where = "in the condition of a do while loop";
                    before = "the loop"; break;
                case GpuSectionSite::ConditionalExpression:
                    where = "in one arm of a conditional expression";
                    before = "the statement"; break;
                case GpuSectionSite::ImpliedDo:
                    where = "in an implied do loop";
                    before = "the statement"; break;
                case GpuSectionSite::Forall:
                    where = "in a forall statement";
                    before = "the forall statement"; break;
                case GpuSectionSite::Where:
                    where = "in a where construct";
                    before = "the construct"; break;
                case GpuSectionSite::SelectType:
                    where = "in a select type construct";
                    before = "the construct"; break;
                case GpuSectionSite::SelectRank:
                    where = "in a select rank construct";
                    before = "the construct"; break;
                case GpuSectionSite::Statement:
                case GpuSectionSite::Construct:
                    where = "in this construct";
                    before = "the construct"; break;
            }
            std::string what = "the section of '" + decline.name
                + "' passed to a procedure " + where;
            switch (decline.conflict) {
                case GpuSectionConflict::ValueChanges:
                    return what + " is copied into a contiguous buffer "
                        "before " + before + ", but " + before
                        + " changes a value it depends on";
                case GpuSectionConflict::ImpureCondition:
                    return what + " is copied into a contiguous buffer "
                        "before " + before + " under the same condition, "
                        "but that condition calls a procedure that is not "
                        "pure";
                case GpuSectionConflict::NoPlace:
                    break;
            }
            return what + " has to be copied into a contiguous buffer, "
                "which is not supported there";
        }
        case GpuDeclineReason::DeviceFunctionInlining:
            return "a device function cannot be inlined";
        case GpuDeclineReason::DeviceFunctionImplementation:
            return "procedure '" + decline.name + "' has no device implementation";
        case GpuDeclineReason::DummyProcedureUnbound:
            return "dummy procedure '" + decline.name +
                "' is not associated with a routine known at compile time";
        case GpuDeclineReason::RecursiveDeviceFunction:
            return "recursive device procedure '" + decline.name +
                "' has no gpu lowering yet";
        case GpuDeclineReason::FunctionResultAllocation:
            return "the allocatable array result of '" + decline.name +
                "' has no single allocation the gpu can use";
        case GpuDeclineReason::NestedArraySection:
            return "a nested array section cannot be addressed on the gpu";
        case GpuDeclineReason::WorkspaceNotSizeableOnHost:
            if (!gpu_source_name(decline.name)) {
                return "a temporary array cannot be sized on the host";
            }
            return "workspace '" + decline.name +
                "' cannot be sized on the host";
        case GpuDeclineReason::HeapArrayUse:
            return "the array " + decline.name + " on the device heap is not "
                "supported yet";
        case GpuDeclineReason::ExitOfConstruct:
            return "an exit" + in_routine(decline) + " of a block or of "
                "another construct that is not a loop has no gpu lowering yet";
        case GpuDeclineReason::NamedCycleInNestedConcurrent:
            return "a named cycle inside a nested do concurrent"
                + in_routine(decline) + " has no gpu lowering yet";
        case GpuDeclineReason::StructComponentNotSizeable: {
            // `value%component`: a temporary value is not named.
            std::string component = decline.name;
            size_t at = component.find('%');
            if (at != std::string::npos &&
                    !gpu_source_name(component.substr(0, at))) {
                component = component.substr(at + 1);
            }
            return "the allocatable component '" + component +
                "' of a derived-type value of device code cannot be sized "
                "on the host";
        }

        case GpuDeclineReason::LocalTypeWidth:
            return "local '" + decline.name +
                "' has no gpu type of the same width";
        case GpuDeclineReason::SymbolTypeNotRepresentable:
            return unsupported + type_name + ", the type of '" +
                decline.name + "'";
        case GpuDeclineReason::WideTypeNotOnDevice:
            return unsupported + type_name + ", used by '" +
                decline.name + "'";

        case GpuDeclineReason::StatementIo:
            return unsupported + "input or output" + in_routine(decline);
        case GpuDeclineReason::StopCodeNotConstant:
            return unsupported + "a character stop code that is not a "
                "constant" + in_routine(decline);
        case GpuDeclineReason::StoppingProcedureShared:
            return unsupported + "procedure '" + decline.name + "', which "
                "can stop, passed as an argument or shared with the host";

        case GpuDeclineReason::LiveoutScalar:
            return unsupported + "the " + decline.type_name + " scalar '"
                + decline.name + "', whose value is kept after the loop";
        case GpuDeclineReason::LiveoutOptionalPassedOn:
            return unsupported + "passing the optional argument '"
                + decline.name + "', whose value is kept after the loop, on "
                "to an optional argument of a procedure";
        case GpuDeclineReason::LiveoutDerivedType:
            return unsupported + "giving each gpu thread a private copy "
                "of '" + decline.name + "', which the loop defines";

        case GpuDeclineReason::StructDeclarationUnknown:
            return unsupported +
                "a derived type whose declaration is not known";
        case GpuDeclineReason::StructNonDataMember:
            return unsupported + "a derived type with a non-data member";
        case GpuDeclineReason::StructPointerMember:
            return unsupported + "a derived type with a pointer member";
        case GpuDeclineReason::StructAllocatableArrayMember:
            return unsupported + "a derived type with an allocatable array "
                "member the gpu backend cannot decompose";
        case GpuDeclineReason::StructAssumedShapeArrayMember:
            return unsupported +
                "a derived type with an assumed shape array member";
        case GpuDeclineReason::StructMemberTypeWidth:
            return unsupported + "a derived type with " + article(type_name)
                + type_name + " member, which has no gpu type of the same "
                "width";
        case GpuDeclineReason::StructMemberNotNumeric:
            return unsupported +
                "a derived type with a member that is not a number";
        case GpuDeclineReason::StructConstantComponent:
            return unsupported + "a derived-type constant with component '" +
                decline.name + "', which is not an integer, real or logical "
                "scalar, an integer or real array, or a derived-type scalar "
                "of these";
        case GpuDeclineReason::StructArrayConstant:
            return unsupported + "a constant array of derived-type values";

        case GpuDeclineReason::ClassComponentArrayRank:
            return unsupported + "a polymorphic argument with a component "
                "array of no rank the gpu backend can copy";
        case GpuDeclineReason::ClassComponentArrayExtents:
            return unsupported + "a polymorphic argument with a component "
                "array whose extents are not known where it is passed";
        case GpuDeclineReason::ClassDeclarationUnknown:
            return unsupported +
                "a polymorphic argument whose declared type is not known";
        case GpuDeclineReason::ClassNonDataComponent:
            return unsupported +
                "a polymorphic argument with a non-data component";
        case GpuDeclineReason::ClassAllocatableComponent:
            return unsupported + "a polymorphic argument with an allocatable "
                "or pointer component the gpu backend cannot copy";
        case GpuDeclineReason::UnlimitedPolymorphicArgument:
            return unsupported + "an unlimited polymorphic argument";
        case GpuDeclineReason::PolymorphicArrayArgument:
            return unsupported + "an array of a polymorphic type";

        case GpuDeclineReason::ArrayElementTypeWidth:
            return unsupported + "an array of " + type_name +
                ", which has no gpu type of the same width";
        case GpuDeclineReason::ArrayElementNotNumeric:
            return unsupported + "an array whose elements are not numbers";
        case GpuDeclineReason::LaunchVlaExtentNotRebuildable:
            if (gpu_source_name(decline.name)) {
                return unsupported + "the per-thread workspace for `" +
                    decline.name + "`, whose extent cannot be rebuilt on "
                    "the host";
            }
            return unsupported + "a variable length array whose extent "
                "cannot be rebuilt on the host";
        case GpuDeclineReason::KernelArgumentCountMismatch:
            return unsupported +
                "a kernel that takes a different number of arguments";
        case GpuDeclineReason::NestedAllocatableComponent:
            return unsupported + "an allocatable component `" + decline.name +
                "` reached through another component, which has no buffer "
                "of its own";
        case GpuDeclineReason::AllocatableScalarComponentUse:
            return unsupported + "the allocatable scalar component `" +
                decline.name + "` on the device, which has no buffer of "
                "its own";
        case GpuDeclineReason::AllocatableScalarComponentCopy:
            return unsupported + "assigning a whole value of a derived type "
                "with the allocatable scalar component `" + decline.name +
                "` on the device, which cannot allocate it";
        case GpuDeclineReason::MissingArgument:
            return unsupported + "a missing argument";
        case GpuDeclineReason::ScalarTypeWidth:
            return unsupported + "a scalar of " + type_name +
                ", which has no gpu type of the same width";
        case GpuDeclineReason::ScalarNotNumeric:
            return unsupported +
                "a scalar that is not an integer, a real, or a logical";
        case GpuDeclineReason::ScalarKindMismatch:
            return unsupported +
                "a scalar whose kind differs from the kernel parameter";
    }
    return "";
}

} // namespace LCompilers
