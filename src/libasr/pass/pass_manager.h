#ifndef LCOMPILERS_PASS_MANAGER_H
#define LCOMPILERS_PASS_MANAGER_H

#include <iostream>

#include <libasr/asr.h>
#include <libasr/string_utils.h>
#include <libasr/alloc.h>

// TODO: Remove lpython/lfortran includes, make it compiler agnostic
#if __has_include(<lfortran/utils.h>)
    #include <lfortran/utils.h>
#endif

#if __has_include(<lpython/utils.h>)
    #include <lpython/utils.h>
#endif

#include <libasr/pass/replace_for_all.h>
#include <libasr/pass/while_else.h>
#include <libasr/pass/replace_init_expr.h>
#include <libasr/pass/global_init.h>
#include <libasr/pass/replace_implied_do_loops.h>
#include <libasr/pass/replace_array_op.h>
#include <libasr/pass/replace_select_case.h>
#include <libasr/pass/wrap_global_stmts.h>
#include <libasr/pass/replace_param_to_const.h>
#include <libasr/pass/replace_print_arr.h>
#include <libasr/pass/replace_where.h>
#include <libasr/pass/replace_print_list_tuple.h>
#include <libasr/pass/replace_flip_sign.h>
#include <libasr/pass/replace_div_to_mul.h>
#include <libasr/pass/replace_symbolic.h>
#include <libasr/pass/replace_intrinsic_function.h>
#include <libasr/pass/replace_intrinsic_subroutine.h>
#include <libasr/pass/loop_fusion.h>
#include <libasr/pass/replace_sign_from_value.h>
#include <libasr/pass/replace_class_constructor.h>
#include <libasr/pass/unused_functions.h>
#include <libasr/pass/inline_function_calls.h>
#include <libasr/pass/dead_code_removal.h>
#include <libasr/pass/replace_for_all.h>
#include <libasr/pass/replace_init_expr.h>
#include <libasr/pass/replace_select_case.h>
#include <libasr/pass/update_array_dim_intrinsic_calls.h>
#include <libasr/pass/array_by_data.h>
#include <libasr/pass/list_expr.h>
#include <libasr/pass/create_subroutine_from_function.h>
#include <libasr/pass/transform_optional_argument_functions.h>
#include <libasr/pass/nested_vars.h>
#include <libasr/pass/specialize_procedure_arguments.h>
#include <libasr/pass/specialize_frame_arguments.h>
#include <libasr/pass/unique_symbols.h>
#include <libasr/pass/intent_out_deallocate.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/function_result_scope.h>
#include <libasr/pass/conditional_expr.h>
#include <libasr/pass/replace_print_struct_type.h>
#include <libasr/pass/promote_allocatable_to_nonallocatable.h>
#include <libasr/pass/replace_function_call_in_declaration.h>
#include <libasr/pass/dtio_callbacks.h>
#include <libasr/pass/replace_array_passed_in_function_call.h>
#include <libasr/pass/string_length_arguments.h>
#include <libasr/pass/string_format_array_args.h>
#include <libasr/pass/replace_openmp.h>
#include <libasr/pass/parallel_canonicalize.h>
#include <libasr/pass/parallel_dispatch.h>
#include <libasr/pass/parallel_locality.h>
#include <libasr/pass/replace_gpu_offload.h>
#include <libasr/pass/device_partition.h>
#include <libasr/pass/device_launch_expand.h>
#include <libasr/pass/gpu_launch_sync.h>
#include <libasr/pass/gpu_sequential_unroll.h>
#include <libasr/pass/gpu_residue_unroll.h>
#include <libasr/pass/gpu_inline_loop_calls.h>
#include <libasr/pass/gpu_integer_powers.h>
#include <libasr/pass/gpu_dp4a.h>
#include <libasr/pass/gpu_device_guard_fold.h>
#include <libasr/pass/gpu_loop_fusion.h>
#include <libasr/pass/gpu_time_skew.h>
#include <libasr/pass/gpu_index_set_split.h>
#include <libasr/pass/gpu_array_statements.h>
#include <libasr/pass/gpu_call_guards.h>
#include <libasr/pass/dead_array_store.h>
#include <libasr/pass/gpu_vector_lanes.h>
#include <libasr/pass/gpu_wide_loads.h>
#include <libasr/pass/gpu_memory_space.h>
#include <libasr/pass/gpu_device_workspace.h>
#include <libasr/pass/gpu_device_struct_storage.h>
#include <libasr/pass/gpu_struct_component_args.h>
#include <libasr/pass/gpu_device_heap.h>
#include <libasr/pass/gpu_kernel_abi.h>
#include <libasr/pass/replace_with_compile_time_values.h>
#include <libasr/pass/replace_coarray.h>
#include <libasr/codegen/asr_to_fortran.h>
#include <libasr/asr_verify.h>
#include <libasr/pickle.h>

#include <map>
#include <vector>
#include <algorithm>
#include <fstream>
#include <chrono>

namespace LCompilers {

    typedef void (*pass_function)(Allocator&, ASR::TranslationUnit_t&,
                                  const LCompilers::PassOptions&);

    // When a pass of the default pipeline runs. A pass runs where it is
    // listed, when every condition it is marked with holds.
    enum PipelinePassCondition : unsigned {
        // Every compilation: what the program needs to run.
        RunAlways = 0,
        // Only with --fast: an optimization, which nothing the program
        // needs to run depends on.
        RunFast = 1 << 0,
        // Only when GPU offloading (--gpu=metal or --gpu=cuda/--gpu=hip) is enabled.
        RunGpu = 1 << 1,
        // Only when OpenMP (--openmp) is enabled.
        RunOpenMP = 1 << 2,
        // Only when coarrays (--coarray) are enabled.
        RunCoarray = 1 << 3,
        // Only without --gpu-cpu-fallback, which makes the
        // unsupported-construct check keep a loop on the host instead of
        // rejecting it.
        RunNoCpuFallback = 1 << 4,
    };

    struct PipelinePass {
        std::string name;
        unsigned when = RunAlways;
    };

    class PassManager {
        private:

        // The default pipeline, in the order its passes run. Without
        // --fast, only the passes that are not marked RunFast run.
        std::vector<PipelinePass> _pipeline;
        std::vector<std::string> _user_defined_passes;
        std::vector<std::string> _skip_passes, _c_skip_passes;
        std::map<std::string, pass_function> _passes_db = {
            {"replace_with_compile_time_values", &pass_replace_with_compile_time_values},
            {"while_else", &pass_while_else},
            {"global_stmts", &pass_wrap_global_stmts},
            {"implied_do_loops", &pass_replace_implied_do_loops},
            {"array_op", &pass_replace_array_op},
            {"allocate_on_assignment", &pass_allocate_on_assignment},
            {"symbolic", &pass_replace_symbolic},
            {"flip_sign", &pass_replace_flip_sign},
            {"intrinsic_function", &pass_replace_intrinsic_function},
            {"intrinsic_subroutine", &pass_replace_intrinsic_subroutine},
            {"print_arr", &pass_replace_print_arr},
            {"print_list_tuple", &pass_replace_print_list_tuple},
            {"class_constructor", &pass_replace_class_constructor},
            {"unused_functions", &pass_unused_functions},
            {"div_to_mul", &pass_replace_div_to_mul},
            {"loop_fusion", &pass_loop_fusion},
            {"sign_from_value", &pass_replace_sign_from_value},
            {"inline_function_calls", &pass_inline_function_calls},
            {"dead_code_removal", &pass_dead_code_removal},
            {"dead_branch_removal", &pass_dead_branch_removal},
            {"forall", &pass_replace_for_all},
            {"select_case", &pass_replace_select_case},
            {"array_dim_intrinsics_update", &pass_update_array_dim_intrinsic_calls},
            {"pass_list_expr", &pass_list_expr},
            {"pass_array_by_data", &pass_array_by_data},
            {"subroutine_from_function", &pass_create_subroutine_from_function},
            {"transform_optional_argument_functions", &pass_transform_optional_argument_functions},
            {"init_expr", &pass_replace_init_expr},
            {"global_init", &pass_global_init},
            {"global_init_wire", &pass_global_init_wire},
            {"nested_vars", &pass_nested_vars},
            {"specialize_procedure_arguments", &pass_specialize_procedure_arguments},
            {"specialize_frame_arguments", &pass_specialize_frame_arguments},
            {"where", &pass_replace_where},
            {"function_call_in_declaration", &pass_replace_function_call_in_declaration},
            {"dtio_callbacks", &pass_dtio_callbacks},
            {"array_passed_in_function_call", &pass_replace_array_passed_in_function_call},
            {"string_length_arguments", &pass_string_length_arguments},
            {"string_format_array_args", &pass_string_format_array_args},
            {"openmp", &pass_replace_openmp},
            {"parallel_canonicalize", &pass_parallel_canonicalize},
            {"parallel_dispatch", &pass_parallel_dispatch},
            {"parallel_locality", &pass_parallel_locality},
            {"dead_array_store", &pass_dead_array_store},
            {"gpu_array_statements", &pass_gpu_array_statements},
            {"gpu_call_guards", &pass_gpu_call_guards},
            {"omp_region_flatten", &pass_flatten_omp_regions},
            {"gpu_offload", &pass_replace_gpu_offload},
            {"device_partition", &pass_device_partition},
            {"gpu_launch_sync", &pass_gpu_launch_sync},
            {"gpu_sequential_unroll", &pass_gpu_sequential_unroll},
            {"gpu_integer_powers", &pass_gpu_integer_powers},
            {"gpu_dp4a", &pass_gpu_dp4a},
            {"gpu_loop_fusion", &pass_gpu_loop_fusion},
            {"gpu_private_map_forwarding", &pass_gpu_private_map_forwarding},
            {"gpu_private_reduction_fusion", &pass_gpu_private_reduction_fusion},
            {"gpu_residue_unroll", &pass_gpu_residue_unroll},
            {"gpu_device_guard_fold", &pass_gpu_device_guard_fold},
            {"gpu_inline_loop_calls", &pass_gpu_inline_loop_calls},
            {"gpu_time_skew", &pass_gpu_time_skew},
            {"gpu_index_set_split", &pass_gpu_index_set_split},
            {"gpu_loop_transforms", &pass_gpu_loop_transforms},
            {"device_launch_expand", &pass_device_launch_expand},
            {"gpu_device_workspace", &pass_gpu_device_workspace},
            {"gpu_struct_component_args", &pass_gpu_struct_component_args},
            {"gpu_device_heap", &pass_gpu_device_heap},
            {"gpu_memory_space", &pass_gpu_memory_space},
            {"gpu_kernel_finalize", &pass_gpu_kernel_finalize},
            {"gpu_kernel_storage", &pass_gpu_kernel_storage},
            {"gpu_vector_lanes", &pass_gpu_vector_lanes},
            {"gpu_wide_loads", &pass_gpu_wide_loads},
            {"print_struct_type", &pass_replace_print_struct_type},
            {"unique_symbols", &pass_unique_symbols},
            {"intent_out_deallocate", &pass_intent_out_deallocate},
            {"promote_allocatable_to_nonallocatable", &pass_promote_allocatable_to_nonallocatable},
            {"gpu_device_allocatable", &pass_promote_device_allocatable},
            {"gpu_struct_component_copies", &pass_gpu_struct_component_copies},
            {"conditional_expr", &pass_replace_conditional_expr},
            {"array_struct_temporary", &pass_array_struct_temporary},
            {"function_result_scope", &pass_function_result_scope},
            {"coarray", &pass_replace_coarray}
        };

        bool apply_default_passes;
        bool c_skip_pass; // This will contain the passes that are to be skipped in C
        // Whether the translation unit being processed has been through the
        // string_length_arguments pass, whose hidden character lengths the
        // verification after it and every later pass then requires.
        bool string_lengths_added = false;

        void ran_pass(pass_function pass) {
            if (pass == &pass_string_length_arguments) string_lengths_added = true;
        }

        public:
        // This should be removed after a refactor to `pass_manager.h` (This action should be done using more flexible function)
        std::vector<std::string> passes_to_skip_with_llvm;
        bool rtlib=false;
        void apply_passes(Allocator& al, ASR::TranslationUnit_t* asr,
                           std::vector<std::string>& passes, PassOptions &pass_options,
                           diag::Diagnostics &diagnostics,
                           double &cummulative_time_taken_by_passes_in_microseconds) {
            pass_options.diagnostics = &diagnostics;
            string_lengths_added = false;
            if (pass_options.pass_cumulative) {
                passes = cumulative_passes(passes);
            }
            // The verifier options for the ASR after each pass
            ASRVerifyOptions verify_options;
            verify_options.check_external = true;
            verify_options.skip_bodies_defined_elsewhere =
                pass_options.skip_bodies_defined_elsewhere;
            for (size_t i = 0; i < passes.size(); i++) {
                // TODO: rework the whole pass manager: construct the passes
                // ahead of time (not at the last minute), and remove this much
                // earlier
                // Note: this is not enough for rtlib, we also need to include
                // it

                if (rtlib && passes[i] == "unused_functions") continue;
                if( std::find(_skip_passes.begin(), _skip_passes.end(), passes[i]) != _skip_passes.end())
                    continue;
                if (c_skip_pass && std::find(_c_skip_passes.begin(),
                        _c_skip_passes.end(), passes[i]) != _c_skip_passes.end())
                    continue;
                if (pass_options.verbose) {
                    std::cerr << "ASR Pass starts: '" << passes[i] << "'\n";
                }
                auto t1 = std::chrono::high_resolution_clock::now();
                bool had_error = diagnostics.has_error();
                _passes_db[passes[i]](al, *asr, pass_options);
                if (!had_error && diagnostics.has_error()) return;
                ran_pass(_passes_db[passes[i]]);
                bool verify_after_pass = pass_options.verify_all_passes;
#if defined(WITH_LFORTRAN_ASSERT)
                verify_after_pass = true;
#endif
                if (passes[i] == "nested_vars") {
                    verify_options.nested_vars = true;
                }
                verify_options.string_length_arguments = string_lengths_added;
                if (verify_after_pass &&
                        !asr_verify(*asr, verify_options, diagnostics)) {
                    std::cerr << diagnostics.render2();
                    throw LCompilersException(
                        "pass=" + passes[i],
                        LFORTRAN_ASR_PASS_VERIFY_FAILED);
                }
                auto t2 = std::chrono::high_resolution_clock::now();
                if (pass_options.time_report) {
                    auto time_taken_by_current_pass = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
                    double time_in_milliseconds = (double) time_taken_by_current_pass / 1000.0;
                    std::string message = "";
                    if ( time_in_milliseconds >= 1.0 ) {
                        message = "[PASS]" + passes[i] + ": " + std::to_string(time_taken_by_current_pass / 1000) + "." + std::to_string(time_taken_by_current_pass % 1000) + " ms";
                    } else {
                        message = "[PASS]" + passes[i] + ": " + std::to_string(time_in_milliseconds) + " ms";
                    }
                    pass_options.vector_of_time_report.push_back(message);
                    cummulative_time_taken_by_passes_in_microseconds += (double) std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
                }
                if (pass_options.verbose) {
                    std::cerr << "ASR Pass ends: '" << passes[i] << "'\n";
                }
            }
        }

        void _parse_pass_arg(std::string& arg, std::vector<std::string>& passes) {
            if (arg == "") return;

            std::string current_pass = "";
            for( size_t i = 0; i < arg.size(); i++ ) {
                char ch = arg[i];
                if (ch != ' ' && ch != ',') {
                    current_pass.push_back(ch);
                }
                if (ch == ',' || i == arg.size() - 1) {
                    current_pass = to_lower(current_pass);
                    if( _passes_db.find(current_pass) == _passes_db.end() ) {
                        std::cerr << current_pass << " isn't supported yet.";
                        std::cerr << " Only the following passes are supported:- "<<std::endl;
                        for( auto it: _passes_db ) {
                            std::cerr << it.first << std::endl;
                        }
                        exit(1);
                    }
                    passes.push_back(current_pass);
                    current_pass.clear();
                }
            }
        }

        // Whether a pass of the default pipeline runs with these options.
        static bool pipeline_pass_runs(const PipelinePass &pass,
                const PassOptions &pass_options) {
            if ((pass.when & RunFast) && !pass_options.fast) return false;
            if ((pass.when & RunGpu) &&
                    !pass_options.gpu_offload_metal &&
                    !pass_options.gpu_offload_cuda) return false;
            if ((pass.when & RunOpenMP) && !pass_options.openmp) return false;
            if ((pass.when & RunCoarray) && !pass_options.coarray) return false;
            if ((pass.when & RunNoCpuFallback) &&
                    pass_options.gpu_allow_cpu_fallback) return false;
            return true;
        }

        // The passes of the default pipeline that run with these options,
        // in order.
        std::vector<std::string> default_passes(
                const PassOptions &pass_options) const {
            std::vector<std::string> passes;
            for (const PipelinePass &pass: _pipeline) {
                if (pipeline_pass_runs(pass, pass_options)) {
                    passes.push_back(pass.name);
                }
            }
            return passes;
        }

        // With --cumulative: every pass of the default pipeline up to the
        // first place each of `named` is listed, once.
        std::vector<std::string> cumulative_passes(
                const std::vector<std::string> &named) const {
            size_t end = 0;
            for (const std::string &name: named) {
                for (size_t i = 0; i < _pipeline.size(); i++) {
                    if (_pipeline[i].name == name) {
                        end = std::max(end, i + 1);
                        break;
                    }
                }
            }
            std::vector<std::string> passes;
            for (size_t i = 0; i < end; i++) {
                passes.push_back(_pipeline[i].name);
            }
            return passes;
        }

        PassManager(): apply_default_passes{false},
            c_skip_pass{false} {
            _pipeline = {
                {"global_stmts"},
                {"init_expr"},
                // A declaration initializer no target can lay out as static
                // data becomes an executable statement of a startup
                // initializer here, which the passes below lower like any
                // other procedure body.
                {"global_init"},
                // The bounds and the extent (never negative) of every
                // explicit-shape array are fixed on entry here, before any
                // pass below copies its type or sizes a temporary from it.
                {"function_call_in_declaration"},
                // With --fast, drop dead compile-time branches and side-effect-free
                // calls to empty subroutines before lowering passes materialize
                // temporaries, return slots, or split call-site arguments.
                {"dead_code_removal", RunFast},
                // With a GPU backend and without --gpu-cpu-fallback,
                // fold the IF and SELECT CASE constructs whose condition or
                // selector is known at compile time that dead_code_removal
                // can fold, which drops the branch or the cases that never
                // run: parallel_dispatch checks each parallel loop, and the
                // procedures it calls, for constructs the device cannot run,
                // and there it rejects a loop with one, which a statement
                // that never runs must not cause in one mode only. It is
                // dead_code_removal restricted to that folding, and it drops
                // no reference to a function the program defines. With
                // --fast, dead_code_removal has already run and removes more,
                // so a loop whose only unsupported construct is in what only
                // it removes is accepted only with --fast. A dead statement
                // that neither removes keeps its loop off the device in both
                // modes.
                // With --gpu-cpu-fallback the check rejects no loop,
                // and without --fast nothing is folded: a loop with a dead
                // statement the device cannot run stays on the host, where it
                // runs whatever else it holds. The check does not see
                // everything the device cannot run (#20868, #20869, #21065),
                // and a loop it wrongly passes fails to compile.
                {"dead_branch_removal", RunGpu | RunNoCpuFallback},
                // Each defined output procedure that a formatted output
                // statement uses gets a callback with the fixed interface
                // the runtime formatter calls, lowered by the passes below
                // like any other procedure.
                {"dtio_callbacks"},
                // Every parallel loop, however it was written, becomes one
                // canonical `OMPRegion` before anything decides how to lower
                // it, and the pass after that writes the decision into the
                // region.
                {"parallel_canonicalize"},
                {"parallel_dispatch"},
                // The GPU passes marked RunGpu | RunFast below are
                // optimizations: without --fast a kernel is the plain
                // lowering of its loop. They do not decide which loops go to
                // the device: parallel_dispatch decides that before them
                // (see dead_branch_removal above).
                // The GPU passes marked RunGpu alone are needed for some
                // valid program to compile at all.
                //
                // With --fast, a whole-array assignment that is assigned
                // again before anything reads it goes, before it can cost a
                // launch.
                {"dead_array_store", RunFast},
                // With --fast, a call its subroutine returns from at once on
                // a condition tests that condition itself, so that the host
                // need not wait for the device before evaluating its
                // arguments.
                {"gpu_call_guards", RunGpu | RunFast},
                // With --fast, parallel loops are fused, skewed and split
                // while they are still loops of the source
                // (gpu_loop_fusion.cpp, gpu_time_skew.cpp,
                // gpu_index_set_split.cpp), as the tuning of the execution
                // target of each (parallel_loop_tuning) allows: only the
                // device has any on, so without --gpu the pass returns at
                // once.
                {"gpu_loop_transforms", RunFast},
                // With --fast, a whole-array assignment in a host loop that
                // launches kernels, on the data they use, runs on the device
                // too.
                {"gpu_array_statements", RunGpu | RunFast},
                // Each statement that references a function whose result is
                // finalized after the statement becomes a BLOCK here, before
                // the passes below split it into several statements.
                {"function_result_scope"},
                {"implied_do_loops"},
                // Where each variable of a parallel loop lives is decided
                // once, for every consumer of the loop, and written into
                // the region. Nothing between this and the consumers
                // creates a region or a variable of one.
                {"parallel_locality"},
                // Every loop the dispatch assigned to the device becomes a
                // kernel and its launch. Nothing is kept to run it on the
                // host instead: a loop this cannot lower is an error.
                {"gpu_offload", RunGpu},
                {"openmp", RunOpenMP},
                // Whatever OpenMP construct no lowering claimed is unwrapped
                // here, so it runs serially instead of reaching a code
                // generator that cannot lower it.
                {"omp_region_flatten"},
                // With --openmp, the first implied_do_loops pass skips host
                // OpenMP regions so that compiler-created temporaries and
                // fill indices are materialized here inside each outlined
                // procedure rather than shared across threads from the host.
                {"implied_do_loops", RunOpenMP},
                // Everything a kernel reaches is device code, and the
                // passes below have to know which routines those are.
                {"device_partition", RunGpu},
                // A derived-type component holding device buffers becomes
                // an argument of its own wherever device code uses it.
                {"gpu_struct_component_args", RunGpu},
                {"gpu_device_allocatable", RunGpu},
                {"conditional_expr"},
                // A FORALL becomes a DO CONCURRENT loop before temporaries
                // are created, so that temporaries depending on its indices
                // are evaluated inside each iteration.
                {"forall"},
                {"array_struct_temporary"},
                {"coarray", RunCoarray},
                // Every pass that can create a startup initializer has run,
                // so the calls that make them run can be put in now.
                {"global_init_wire"},
                // An intent(out) dummy is finalized, deallocated and
                // default-initialized on entry only when it is present.  The
                // pass guards that with `present()`, so it runs while an
                // optional dummy is still optional; the pass after it turns
                // the dummy into a required one and `present()` into its
                // presence argument.
                {"intent_out_deallocate"},
                {"transform_optional_argument_functions"},
                {"select_case"},
                // With --fast, a call that passes an internal procedure to a
                // procedure of this file whose dummy only calls it becomes a
                // direct call of a copy of that procedure in the host, so
                // nested_vars below needs no procedure value for it.
                {"specialize_procedure_arguments", RunFast},
                // With --fast, a procedure of this file whose dummy
                // procedures are only called or passed on gets a copy that
                // takes each as a code pointer and the address of a frame,
                // so that nested_vars below passes an internal procedure to
                // it with the frame of its host instead of a thunk.
                {"specialize_frame_arguments", RunFast},
                {"nested_vars"},
                {"class_constructor"},
                {"pass_list_expr"},
                {"where"},
                {"array_op"},
                // A block-private map read element by element after it
                // is written needs no per-thread device storage at all.
                // In every mode: without it, a map whose workspace cannot
                // be sized on the host is rejected.
                {"gpu_private_map_forwarding", RunGpu},
                // A block-private map read once by an ordered scalar fold,
                // or by `sum`, needs only a scalar, not a per-thread device
                // workspace. In every mode, for the same reason.
                {"gpu_private_reduction_fusion", RunGpu},
                // With --fast, a device loop over packed data, reading
                // `(d + r)/K` and `modulo(d + r, K)` of its index, is
                // unrolled by K so that each copy has constant residues,
                // while `modulo` is still an intrinsic and the checks of
                // small functions are still IF and STOP statements.
                {"gpu_residue_unroll", RunGpu | RunFast},
                // A test of device code that the ranges of the integers it
                // compares decide goes, with its `stop`, while `modulo` and
                // the other intrinsics it reads are still intrinsics, and
                // before gpu_device_heap lowers the `stop`s that are left.
                // In every mode: the device has no lowering of a `stop`
                // whose code is not a constant, which such a test can hold.
                {"gpu_device_guard_fold", RunGpu},
                // With --fast, a kernel's call of a small pure function
                // that runs a loop is inlined, so that gpu_vector_lanes sees
                // the loop and can share it between the lanes of an
                // iteration.
                {"gpu_inline_loop_calls", RunGpu | RunFast},
                // With --fast, the portable sum of four byte products
                // becomes the dp4a instruction of an NVIDIA GPU, while
                // shifta and shiftl are still intrinsics and no call is
                // inlined or lowered.
                {"gpu_dp4a", RunGpu | RunFast},
                {"symbolic"},
                {"intrinsic_function"},
                {"intrinsic_subroutine"},
                {"subroutine_from_function"},
                // A pass above can add a routine of its own, such as the
                // shared lowering of an intrinsic, so the partition is
                // taken again before the device passes below read it.
                {"device_partition", RunGpu},
                // A routine's array result becomes an argument here, so a
                // device routine's result needs the shape of that argument.
                {"gpu_device_allocatable", RunGpu},
                {"array_op"},
                // An intrinsic assignment allocates its unallocated
                // allocatable variable, explicitly from here on.
                {"allocate_on_assignment"},
                {"pass_array_by_data"},
                {"array_passed_in_function_call"},
                {"print_struct_type"},
                {"print_arr"},
                {"print_list_tuple"},
                {"print_struct_type"},
                {"array_dim_intrinsics_update"},
                // A real power of device code with a small constant integer
                // exponent is the product the host computes, once the
                // passes above have written every one of them. In every
                // mode, so that host and device agree.
                {"gpu_integer_powers", RunGpu},
                // What the host cannot size before the launch is allocated
                // on the device heap, and every `stop` of device code is
                // lowered, once nothing else can add one.
                {"gpu_device_heap", RunGpu},
                // Heap images own their whole-value copies. Locals still
                // backed by separate component storage copy only values,
                // never the opaque host descriptors in the struct layout.
                {"gpu_struct_component_copies", RunGpu},
                // A run-time sized local of a device routine becomes an
                // argument its callers give it, up to the kernel, where the
                // host sizes it before the launch.
                {"gpu_device_workspace", RunGpu},
                // Place the actual lowered arrays before specializing device
                // calls by the address spaces of their storage.
                {"gpu_kernel_storage", RunGpu},
                // A device routine's address spaces are settled here, once
                // every array of device code has the type it is emitted
                // with. Decomposed component buffers needing specialization
                // become explicit array arguments with their storage's space.
                {"gpu_memory_space", RunGpu},
                // Lay out each kernel, now that shared lowering has given it
                // the shape the device code generators see.
                {"gpu_kernel_finalize", RunGpu},
                // With --fast, an iteration of a kernel with few runs on
                // the lanes of a SIMD-group, which share the loops inside
                // it.
                {"gpu_vector_lanes", RunGpu | RunFast},
                // With --fast, elements an iteration reads next to each
                // other are read as one vector, once every loop is in its
                // final form.
                {"gpu_wide_loads", RunGpu | RunFast},
                // A launch does not wait for its kernel: the host waits
                // where it next needs what a kernel wrote. In every mode:
                // it defines the names a using unit links against (the
                // `__gpu_deferred` twins) and replays a device `stop` on the
                // host.
                {"gpu_launch_sync", RunGpu},
                {"device_launch_expand", RunGpu},
                // Every array a StringFormat formats or a WRITE statement
                // transfers, and every internal file, is passed to the
                // runtime as its contiguous data. An array item of a READ is
                // passed so only when it is contiguous by construction;
                // otherwise the backend reads it in place through its
                // descriptor. This runs after every pass above that can
                // change the physical type of an array, and before its copy
                // loops are lowered.
                {"string_format_array_args"},
                // With --fast, the short loops of device code are unrolled
                // on the devices that ask for it (Metal and HIP).
                {"gpu_sequential_unroll", RunGpu | RunFast},
                {"while_else"},
                // Every call the passes above can create is in place, so each
                // character dummy gets its hidden length argument here, and
                // each call the length of its actual.
                {"string_length_arguments"},
                {"unused_functions"},
                {"unique_symbols"},
                // The optimizations that need no particular place in the
                // pipeline run after everything above.
                {"replace_with_compile_time_values", RunFast},
                {"dead_code_removal", RunFast},
                {"unused_functions", RunFast},
                {"sign_from_value", RunFast},
                {"div_to_mul", RunFast},
                {"inline_function_calls", RunFast},
                {"promote_allocatable_to_nonallocatable", RunFast},
                {"loop_fusion", RunFast},
            };

            // These are re-write passes which are already handled
            // appropriately in C backend.
            _c_skip_passes = {
                // The C backend prints the OpenMP constructs as pragmas and
                // lets the C compiler lower them, so the passes that take
                // them apart have nothing to do there.
                "parallel_canonicalize",
                "omp_region_flatten",
                "replace_with_compile_time_values",
                "pass_list_expr",
                "print_list_tuple",
                "select_case",
                "inline_function_calls",
                // Only the LLVM backend formats and transfers arrays
                // through their contiguous data; the C backend expands or
                // rejects them itself.
                "string_format_array_args",
                // The C backend allocates a derived-type scalar on
                // assignment itself and cannot lower the allocation status
                // check that the pass emits (#15949).
                "allocate_on_assignment"
            };
            _user_defined_passes.clear();
        }

        void parse_pass_arg(std::string& arg_pass, std::string& skip_pass) {
            _user_defined_passes.clear();
            _skip_passes.clear();
            _parse_pass_arg(arg_pass, _user_defined_passes);
            // A pass that --pass names runs even if the backend skips it in
            // its own pipeline.
            for (const std::string &pass: passes_to_skip_with_llvm) {
                if (std::find(_user_defined_passes.begin(),
                        _user_defined_passes.end(), pass)
                        == _user_defined_passes.end()) {
                    _skip_passes.push_back(pass);
                }
            }
            _parse_pass_arg(skip_pass, _skip_passes);
        }

        void apply_passes(Allocator& al, ASR::TranslationUnit_t* asr,
                          PassOptions& pass_options,
                          diag::Diagnostics &diagnostics) {
            double cummulative_time_taken_by_passes_in_microseconds = 0.0;
            auto t1 = std::chrono::high_resolution_clock::now();
            if( !_user_defined_passes.empty() ) {
                apply_passes(al, asr, _user_defined_passes, pass_options,
                    diagnostics, cummulative_time_taken_by_passes_in_microseconds);
            } else if( apply_default_passes ) {
                std::vector<std::string> passes = default_passes(pass_options);
                apply_passes(al, asr, passes, pass_options, diagnostics,
                    cummulative_time_taken_by_passes_in_microseconds);
            }
            auto t2 = std::chrono::high_resolution_clock::now();
            if (pass_options.time_report) {
                // The cumulative pass time is a sum of whole microsecond counts.
                auto overall_time_in_passes = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count()
                    - static_cast<std::chrono::microseconds::rep>(cummulative_time_taken_by_passes_in_microseconds);
                double time_in_milliseconds = (double) overall_time_in_passes / 1000.0;
                std::string message = "";
                if ( time_in_milliseconds >= 1.0 ) {
                    message = "[PASS]other processing time: " + std::to_string(overall_time_in_passes / 1000) + "." + std::to_string(overall_time_in_passes % 1000) + " ms";
                } else {
                    message = "[PASS]other processing time: " + std::to_string(time_in_milliseconds) + " ms";
                }
                pass_options.vector_of_time_report.push_back(message);
            }
        }

        void dump_all_passes(Allocator& al, ASR::TranslationUnit_t* asr,
                           PassOptions &pass_options,
                           diag::Diagnostics &diagnostics, LocationManager &lm) {
            struct DiagnosticsGuard {
                PassOptions &po;
                diag::Diagnostics *prev;
                ~DiagnosticsGuard() { po.diagnostics = prev; }
            } diag_guard{pass_options, pass_options.diagnostics};
            pass_options.diagnostics = &diagnostics;
            string_lengths_added = false;
            std::vector<std::string> passes = default_passes(pass_options);
            size_t pass_cnt_asr_dump = 0, pass_cnt_fortran_dump = 0;
            // The verifier options for the ASR after each pass
            ASRVerifyOptions verify_options;
            verify_options.check_external = true;
            verify_options.skip_bodies_defined_elsewhere =
                pass_options.skip_bodies_defined_elsewhere;
            for (size_t i = 0; i < passes.size(); i++) {
                // TODO: rework the whole pass manager: construct the passes
                // ahead of time (not at the last minute), and remove this much
                // earlier
                // Note: this is not enough for rtlib, we also need to include
                // it
                if( std::find(_skip_passes.begin(), _skip_passes.end(), passes[i]) != _skip_passes.end()) continue;
                if (pass_options.verbose) {
                    std::cerr << "ASR Pass starts: '" << passes[i] << "'\n";
                }
                bool had_error = diagnostics.has_error();
                _passes_db[passes[i]](al, *asr, pass_options);
                if (!had_error && diagnostics.has_error()) return;
                ran_pass(_passes_db[passes[i]]);
                if (pass_options.dump_all_passes) {
                    std::string str_i = std::to_string(pass_cnt_asr_dump+1);
                    if ( pass_cnt_asr_dump < 9 )  str_i = "0" + str_i;
                    ++pass_cnt_asr_dump;
                    if (pass_options.json) {
                        std::ofstream outfile ("pass_json_" + str_i + "_" + passes[i] + ".json");
                        outfile << pickle_json(*asr, lm, pass_options.no_loc, pass_options.with_intrinsic_mods) << "\n";
                        outfile.close();
                    }
                    if (pass_options.tree) {
                        std::ofstream outfile ("pass_tree_" + str_i + "_" + passes[i] + ".txt");
                        outfile << pickle_tree(*asr, false, pass_options.with_intrinsic_mods) << "\n";
                        outfile.close();
                    }
                    if (pass_options.visualize) {
                        std::string json = pickle_json(*asr, lm, pass_options.no_loc, pass_options.with_intrinsic_mods);
                        std::ofstream outfile ("pass_viz_" + str_i + "_" + passes[i] + ".html");
                        outfile << generate_visualize_html(json) << "\n";
                        outfile.close();
                    }
                    std::ofstream outfile ("pass_" + str_i + "_" + passes[i] + ".clj");
                    outfile << ";; ASR after applying the pass: " << passes[i]
                        << "\n" << pickle(*asr, false, true, pass_options.with_intrinsic_mods, false) << "\n";
                    outfile.close();
                }
                if (pass_options.dump_fortran) {
                    LCompilers::Result<std::string> fortran_code = asr_to_fortran(*asr, diagnostics, false, 4);
                    if (!fortran_code.ok) {
                        LCOMPILERS_ASSERT(diagnostics.has_error());
                        throw LCompilersException("Fortran code could not be generated after pass: "
                        + passes[i]);
                    }
                    std::string str_i = std::to_string(pass_cnt_fortran_dump+1);
                    if ( pass_cnt_fortran_dump < 9 )  str_i = "0" + str_i;
                    ++pass_cnt_fortran_dump;
                    std::ofstream outfile ("pass_fortran_" + str_i + "_" + passes[i] + ".f90");
                    outfile << "! Fortran code after applying the pass: " << passes[i]
                        << "\n" << fortran_code.result << "\n";
                    outfile.close();
                }
                bool verify_after_pass = pass_options.verify_all_passes;
#if defined(WITH_LFORTRAN_ASSERT)
                verify_after_pass = true;
#endif
                if (passes[i] == "nested_vars") {
                    verify_options.nested_vars = true;
                }
                verify_options.string_length_arguments = string_lengths_added;
                if (verify_after_pass &&
                        !asr_verify(*asr, verify_options, diagnostics)) {
                    std::cerr << diagnostics.render2();
                    throw LCompilersException(
                        "pass=" + passes[i],
                        LFORTRAN_ASR_PASS_VERIFY_FAILED);
                }
                if (pass_options.verbose) {
                    std::cerr << "ASR Pass ends: '" << passes[i] << "'\n";
                }
            }
        }

        void use_default_passes(bool _c_skip_pass=false) {
            apply_default_passes = true;
            c_skip_pass = _c_skip_pass;
        }

        void skip_c_passes() {
            c_skip_pass = true;
        }

        void do_not_use_default_passes() {
            apply_default_passes = false;
        }

        void skip_pass(const std::string &pass_name) {
            if( std::find(_skip_passes.begin(), _skip_passes.end(), pass_name)
                    == _skip_passes.end() ) {
                _skip_passes.push_back(pass_name);
            }
        }

        // The LLVM backend prints arrays and derived types itself, so it
        // skips the passes that lower these prints into per-item prints. A
        // pass that --pass names still runs (see parse_pass_arg).
        void skip_llvm_backend_passes() {
            for (const std::string pass: {"print_arr", "print_struct_type"}) {
                if (std::find(passes_to_skip_with_llvm.begin(),
                        passes_to_skip_with_llvm.end(), pass)
                        == passes_to_skip_with_llvm.end()) {
                    passes_to_skip_with_llvm.push_back(pass);
                }
                if (std::find(_user_defined_passes.begin(),
                        _user_defined_passes.end(), pass)
                        == _user_defined_passes.end()) {
                    skip_pass(pass);
                }
            }
        }

        bool has_user_defined_passes() const {
            return !_user_defined_passes.empty();
        }

        void use_fortran_passes() {
            _user_defined_passes.push_back("forall");
            _user_defined_passes.push_back("unique_symbols");
        }
    };

}
#endif
