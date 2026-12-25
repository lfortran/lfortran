#ifndef LFORTRAN_MODFILE_H
#define LFORTRAN_MODFILE_H

#include <string>
#include <vector>

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    struct ASRObjectCompileOptions {
        // PassOptions fields relevant to link-time passes, fallback module
        // loading, and lowering
        bool fast = false;
        bool fast_safe = false;
        bool no_fast_math = false;
        bool realloc_lhs_arrays = false;
        bool explicit_realloc_lhs = false;
        bool stack_arrays = false;
        bool bounds_checking = true;
        bool explicit_bounds_checking = false;
        bool strict_bounds_checking = false;
        bool logical_short_circuit = false;
        bool descriptor_index_64 = false;
        bool openmp = false;
        bool coarray = false;
        bool verify_all_passes = false;
        bool dump_all_passes = false;
        bool dump_fortran = false;
        bool pass_cumulative = false;
        bool verbose = false;
        bool module_name_mangling = false;
        bool intrinsic_module_name_mangling = false;
        bool global_symbols_mangling = false;
        bool intrinsic_symbols_mangling = false;
        bool all_symbols_mangling = false;
        bool bindc_mangling = false;
        bool fortran_mangling = false;
        bool mangle_underscore = false;
        bool mangle_underscore_external = false;
        bool gpu_offload_metal = false;
        bool gpu_offload_cuda = false;
        bool gpu_offload_hip = false;
        bool gpu_cuda_warps = false;
        bool gpu_offload_omp_loops = false;
        bool gpu_allow_cpu_fallback = false;
        std::string gpu_loop_transforms = "all";
        int64_t gpu_cache_bytes = -1;
        int64_t gpu_split_min_iterations = 131072;
        int64_t gpu_chunk_limit = 2147483647;
        int64_t internal_procedure_thunks = 8;
        std::string mod_files_dir;
        std::vector<std::string> include_dirs;

        // CompilerOptions fields relevant to codegen, target, runtime, and linking
        std::string target;
        std::string march;
        std::string mcpu;
        std::string mtune;
        CodeModel code_model = CodeModel::Default;
        RelocationModel relocation_model = RelocationModel::Default;
        bool emit_debug_info = false;
        bool detect_leaks = false;
        bool rtlib = false;
        bool use_runtime_colors = false;
        bool use_stacktrace_colors = true;
        bool explicit_color = false;
        int32_t fpe_traps = 0;
        std::string gpu_backend;
        bool gpu_cpu_emulation = false;
        bool gpu_hip = false;
        std::string device_compiler = "nvcc";
        std::string gpu_arch;
        bool gpu_lazy_init = false;
        bool gpu_overlap = false;
        std::string openmp_lib_dir;
        std::string coarray_lib_dir;
        std::vector<WarningControl> warning_controls;

        // PassManager CLI options (--pass, --skip-pass)
        std::string arg_pass;
        std::string skip_pass;
    };

    struct ASRObjectSubmoduleEntry {
        std::string root_module;
        std::string parent_module;
        std::string name;
    };

    struct ASRObjectManifest {
        std::vector<std::string> defined_modules;
        std::vector<ASRObjectSubmoduleEntry> defined_submodules;
        std::vector<std::string> defined_programs;
        // Link names, and what kind of definition some of them are:
        // `external:f` for an external procedure without a binding label,
        // `body:f` for a separate module procedure in a submodule,
        // `blockdata:b`, and `common:c` and `symbol:c_` for a common block and
        // its symbol that a block data initializes. The symbol is not always the
        // name plus an underscore: a binding label replaces it.
        std::vector<std::string> defined_globals;
        std::vector<std::string> needed_modules;
        std::vector<std::string> needed_intrinsic_modules;
        std::vector<std::string> needed_globals;
        ASRObjectCompileOptions compile_options;
    };

    // Save a module to a modfile
    std::string save_modfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm,
        bool omit_function_bodies = false, uint32_t loc_offset = 0, uint32_t loc_end = 0);

    std::string save_pycfile(const ASR::TranslationUnit_t &m, LCompilers::LocationManager lm);

    // Load a module from a modfile
    Result<ASR::TranslationUnit_t*, ErrorMessage> load_modfile(Allocator &al, const std::string &s,
        bool load_symtab_id, SymbolTable &symtab, LCompilers::LocationManager &lm);

    Result<ASR::TranslationUnit_t*, ErrorMessage> load_pycfile(Allocator &al, const std::string &s,
        bool load_symtab_id, LCompilers::LocationManager &lm);

    // Serialize a manifest + filtered pre-pass TranslationUnit_t (excluding
    // modules loaded from .mod files) for embedding in a monolithic `.o` file.
    std::string save_asr_object_payload(const ASR::TranslationUnit_t &tu,
        const LCompilers::LocationManager &lm, size_t max_lm_files = 1,
        const ASRObjectCompileOptions &compile_options = ASRObjectCompileOptions());

    // Read only the lightweight manifest header from an embedded monolithic ASR
    // object payload without deserializing its ASR.
    Result<ASRObjectManifest, ErrorMessage> read_asr_object_manifest(
        const std::string &payload);

    // Deserialize the TranslationUnit_t from an embedded monolithic ASR object
    // payload, appending its LocationManager entries into `lm` with shifted
    // offsets and assigning fresh SymbolTable counters.
    Result<ASR::TranslationUnit_t*, ErrorMessage> load_asr_object_payload(
        Allocator &al, const std::string &payload, SymbolTable &symtab,
        LCompilers::LocationManager &lm);

} // namespace LCompilers

#endif // LFORTRAN_MODFILE_H
