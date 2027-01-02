#ifndef LIBASR_UTILS_H
#define LIBASR_UTILS_H

#include <string>
#include <vector>
#include <filesystem>
#include <libasr/containers.h>
#include <libasr/warning_controls.h>

namespace LCompilers {

enum Platform {
    Linux,
    macOS_Intel,
    macOS_ARM,
    macOS_PowerPC,
    Windows,
    FreeBSD,
    OpenBSD,
};

// The relocation model of the generated code: the target's default,
// position independent code (`--pic`) or code for a position independent
// executable (`--pie`). `--pie` does not select a PIE link.
enum class RelocationModel {
    Default,
    PIC,
    PIE,
};

enum class OptLevel {
    O0,
    O1,
    O2,
    O3,
    Os,
};

enum class CodeModel {
    Default,
    Tiny,
    Small,
    Kernel,
    Medium,
    Large,
};

inline std::string code_model_to_string(CodeModel cm) {
    switch (cm) {
        case CodeModel::Default: return "default";
        case CodeModel::Tiny: return "tiny";
        case CodeModel::Small: return "small";
        case CodeModel::Kernel: return "kernel";
        case CodeModel::Medium: return "medium";
        case CodeModel::Large: return "large";
    }
    return "default";
}

std::string pf2s(Platform);
Platform get_platform();
// The kind of the real type that is C `long double` on the target given by
// its triple, or on the host when the triple is empty or not recognized
int get_c_long_double_kind(const std::string &target_triple);
int get_c_pointer_kind(const std::string &target_triple);
int get_c_long_kind(const std::string &target_triple);
// The C long double kind of the compilation in progress. Kind 10 is a
// distinct real kind only when this is 10 (x87 extended precision).
void set_active_c_long_double_kind(int kind);
int get_active_c_long_double_kind();

// A real kind with its decimal precision and decimal exponent range
struct RealKindSpec {
    int kind;
    int64_t precision;
    int64_t range;
};
// The real kinds of a target whose C long double has the given kind, in the
// order selected_real_kind searches them: increasing precision, then range,
// then kind. Kind 10 (x87 extended precision) is present only when the
// C long double is that type.
std::vector<RealKindSpec> get_supported_real_kinds(int c_long_double_kind);

std::string get_unique_ID();
int visualize_json(std::string &astr_data_json, LCompilers::Platform os);
std::string generate_visualize_html(std::string &astr_data_json);

namespace diag {
    struct Diagnostics;
}

struct PassOptions {
    std::filesystem::path mod_files_dir;
    std::vector<std::filesystem::path> include_dirs;

    int default_integer_kind = 4;
    // Kind of an undecorated REAL and of a default real literal.
    // -fdefault-real-8 sets this to 8.
    int default_real_kind = 4;
    // Kind of DOUBLE PRECISION and of a d-exponent literal (1.0d0).
    // -fdefault-double-8 keeps this at 8. -fdefault-real-8 does not
    // promote it to kind 16.
    int default_double_kind = 8;
    // The kind of C `long double` on the target, which the intrinsic
    // iso_c_binding module gives as `c_long_double`
    int c_long_double_kind = get_c_long_double_kind("");
    // The size of a pointer on the target, which the intrinsic iso_c_binding
    // module gives as `c_size_t`, `c_intptr_t` and `c_ptrdiff_t`
    int c_pointer_kind = get_c_pointer_kind("");
    // The size of C `long` on the target, which the intrinsic iso_c_binding
    // module gives as `c_long` (4 on ILP32 and Windows LLP64, 8 on LP64)
    int c_long_kind = get_c_long_kind("");

    std::string run_fun; // for global_stmts pass
    // TODO: Convert to std::filesystem::path (also change find_and_load_module())
    std::string runtime_library_dir;
    bool always_run = false; // for unused_functions pass
    bool inline_external_symbol_calls = true; // for inline_function_calls pass
    bool fast = false; // optimizations of --fast and --fast-safe
    OptLevel opt_level = OptLevel::O0; // LLVM optimization level (-O0/-O1/-O2/-O3/-Os)
    bool no_fast_math = false; // disable fast-math optimizations (NaN, Inf, etc.)
    // --fast-safe: the optimizations of --fast, with every runtime check
    // still on. LLVM is not told that a runtime error cannot happen.
    bool fast_safe = false;
    bool verbose = false; // For developer debugging
    bool dump_all_passes = false; // For developer debugging
    bool dump_fortran = false; // For developer debugging
    bool pass_cumulative = false; // Apply passes cumulatively
    bool verify_all_passes = false; // Verify ASR after every pass
    bool disable_main = false;
    bool realloc_lhs_arrays = false;
    bool stack_arrays = false;
    // The backend supports no allocatable arrays, so the forall pass uses
    // automatic arrays in a BLOCK for its temporaries.
    bool forall_automatic_arrays = false;
    // The backend supports no BLOCK or no array whose size is known only at
    // run time, so a FORALL construct with several statements is lowered to
    // one loop, which is right only if the statements are independent.
    bool forall_single_loop = false;
    // The backend can write an array of a derived type with array components
    // as the items of an output statement, in which the implied_do_loops pass
    // stores the values of a loop that one array cannot hold.
    bool supports_stored_io_items = true;
    // The backend prints array constructors with an implied DO, so the forall
    // pass does not lower the ones that use a FORALL index.
    bool forall_keep_constructors = false;
    // Each module is compiled into an object file of its own, so a module
    // read back from a `.mod` file is defined elsewhere and this translation
    // unit only refers to it.
    bool separate_compilation = false;
    // Keep externally visible module/global/bind(c) procedures and module
    // character globals exported, e.g. when building a shared library or
    // linking monolithic Fortran sources alongside foreign native objects,
    // archives, or libraries.
    bool export_public_symbols = false;
    // The code generator only declares a procedure that another translation
    // unit defines (`ASRUtils::is_defined_elsewhere`) and never emits its
    // body, so the passes need not lower that body. Only the LLVM backend
    // does so; the other code generators emit every body they are given.
    bool skip_bodies_defined_elsewhere = false;
    // The code generator lays out the initial value of a saved local array as
    // static data. Only the LLVM backend does so; the other code generators
    // need assignments (#20329).
    bool static_saved_arrays = false;
    // The code generator runs `TranslationUnit::m_global_init` at startup,
    // before main(). Only the LLVM backend does so.
    bool startup_initializer = false;
    std::vector<int64_t> skip_optimization_func_instantiation;
    bool module_name_mangling = false;
    bool intrinsic_module_name_mangling = false;
    bool global_symbols_mangling = false;
    bool intrinsic_symbols_mangling = false;
    bool all_symbols_mangling = false;
    bool bindc_mangling = false;
    bool fortran_mangling = false;
    bool mangle_underscore = false;
    bool mangle_underscore_external = false;
    bool json = false;
    bool clojure = false;
    bool no_member_names = false;
    bool no_loc = false;
    bool visualize = false;
    bool tree = false;
    bool with_intrinsic_mods = false;
    bool c_mangling = false;
    bool c_module_variable_mangling = false;
    bool enable_cpython = false;
    bool c_skip_bindpy_pass = false;
    bool openmp = false;
    bool gpu_offload_metal = false;
    bool gpu_offload_cuda = false;
    // The CUDA offload is compiled for an AMD GPU with HIP (`--gpu=hip`).
    bool gpu_offload_hip = false;
    // The CUDA device code runs on an NVIDIA GPU (--gpu=cuda), rather than
    // in the CPU emulation or on an AMD GPU through HIP: its threads run
    // together in warps, which the lanes of an iteration need
    // (gpu_vector_lanes.cpp).
    bool gpu_cuda_warps = false;
    // `!$omp parallel do` asks for host threads. Offloading one onto a device
    // is a choice the user has to make, so it is off unless asked for.
    bool gpu_offload_omp_loops = false;
    // A parallel loop that uses a construct on the unsupported list of the
    // selected device (see gpu_unsupported_check.h) runs on the CPU with a
    // warning instead of being a compile-time error. It never affects a
    // loop the offloading pipeline fails on.
    bool gpu_allow_cpu_fallback = false;
    // The device kernels are only being shown, not built. A loop that uses a
    // construct on the unsupported list then runs on the CPU with a warning,
    // so that the kernels of the other loops are still produced.
    bool gpu_kernel_source_only = false;
    // The loop transformations applied to parallel loops assigned to the
    // device before they are offloaded (gpu_loop_fusion.cpp and the passes
    // after it): "all", "none", or a comma separated list of `fuse`, `swap`,
    // `split`, `jam` and `skew`.
    std::string gpu_loop_transforms = "all";
    // The size in bytes of the device's last-level cache that the loop
    // transformations assume, or -1 to ask the device at run time.
    int64_t gpu_cache_bytes = -1;
    // The fewest iterations of a device loop that index-set splitting
    // splits at run time; 0 splits every one that has an interior.
    int64_t gpu_split_min_iterations = 131072;
    // The most iterations one launch of a kernel runs. A launch of more runs
    // its kernel once per chunk of at most this many (device_launch_expand).
    // Lowered only by tests, to run many chunks over small loops.
    int64_t gpu_chunk_limit = 2147483647;
    bool time_report = false;
    bool skip_removal_of_unused_procedures_in_pass_array_by_data = false;
    // Whether the target can lower descriptor-to-data views in retained entries.
    bool supports_descriptor_entry_wrappers = true;
    bool bounds_checking = true;
    bool strict_bounds_checking = false;
    // Short-circuit evaluation of logical .and./.or. (the standard permits
    // but does not require it); off by default.
    bool logical_short_circuit = false;
    bool descriptor_index_64 = false; // Use 64-bit indices in array descriptors
    bool coarray = false;
    std::vector<std::string> vector_of_time_report;
    // Set by the pass manager so that a pass can report a diagnostic. It is
    // null when the passes are run outside the pass manager.
    diag::Diagnostics *diagnostics = nullptr;
    // The number of activations of a host that can hold a procedure value of
    // one of its internal procedures at the same time (nested_vars)
    int64_t internal_procedure_thunks = 8;

    // --fast may tell LLVM that a runtime error cannot happen: signed
    // overflow is `nsw`, dummies are `noalias` with TBAA, and floating-point
    // math is `nnan` and `ninf`. --fast-safe keeps the optimizations and
    // does not.
    bool assume_no_runtime_errors() const {
        return fast && !fast_safe;
    }
};

// A `-D` or `-U` command line option of the C preprocessor
struct CPreprocessorMacroOption {
    // `-U text` if true, `-D text` otherwise
    bool undefine = false;
    std::string text;
};

struct CompilerOptions {
    std::vector<std::string> runtime_linker_paths;

    // TODO: Convert to std::filesystem::path (also change find_and_load_module())
    PassOptions po;

    bool fixed_form = false;
    // In fixed form, text after this column is ignored and a continued
    // character literal is padded with blanks to it; 0 means the whole line
    // is used, without padding (`-ffixed-line-length-N`, `-none`)
    int fixed_form_line_length = 72;
    bool interactive = false;
    // Emit the polls that let an interactive cell be interrupted (set by
    // FortranEvaluator when it can interrupt cells; see
    // doc/src/interactive_evaluation.md).
    bool cell_interrupts = false;
    bool c_preprocessor = false;
    // The -D and -U options, applied in command line order: `-DX -UX`
    // leaves X undefined and `-UX -DX` defines it
    std::vector<CPreprocessorMacroOption> c_preprocessor_macro_options;
    bool prescan = true;
    bool disable_main = false;
    bool symtab_only = false;
    bool show_stacktrace = false;
    bool use_colors = true;
    // Whether the stack trace of a program compiled with debug information
    // may be colored; the program colors it only when its stderr is a
    // terminal and NO_COLOR is not set.
    bool use_stacktrace_colors = true;
    bool use_runtime_colors = false;
    bool indent = true;
    bool json = false;
    bool tree = false;
    bool visualize = false;
    bool fast = false;
    bool openmp = false;
    std::string gpu_backend = "";
    std::string gpu_metal_source = "";
    std::string gpu_cuda_source = "";
    // Compile the generated device code as ordinary host code and run the
    // kernels on the CPU, so the GPU path is testable without a GPU.
    bool gpu_cpu_emulation = false;
    // Compile the generated device code as HIP and run it on an AMD GPU
    // through ROCm (`--gpu=hip`), with the CUDA runtime API of the GPU
    // runtime implemented with HIP.
    bool gpu_hip = false;
    // Toolchain driver used to compile and link GPU device code.
    std::string device_compiler = "nvcc";
    // GPU architecture the device code is compiled for, such as sm_120 or,
    // with --gpu=hip, gfx942. Empty means the GPUs of the machine that
    // compiles.
    std::string gpu_arch = "";
    // The CUDA runtime creates the context of the device at the first CUDA
    // call instead of before the program (`--gpu-lazy-init`).
    bool gpu_lazy_init = false;
    // With --gpu=cuda, a kernel may start while the one before it in the
    // stream finishes (programmatic dependent launch, `--gpu-overlap`).
    bool gpu_overlap = false;
    std::string openmp_lib_dir = "";
    std::string coarray_lib_dir = "";
    bool lookup_name = false;
    bool rename_symbol = false;
    std::string line = "";
    std::string column = "";
    bool continue_compilation = false;
    bool semantics_only = false;
    bool new_classes = true;
    /*
        Generates object code for modules as well as global procedures ( subroutines / functions )
        avialable in ASR. This needs to be explicity set to true.
    */
    bool separate_compilation = false;
    // The warning options in command line order
    std::vector<WarningControl> warning_controls;
    bool show_style_suggestions = true;
    bool logical_casting = false;
    bool show_error_banner = true;
    bool bounds_checking = true;
    std::string error_format = "human";
    bool new_parser = false;
    bool implicit_typing = false;
    bool implicit_interface = false;
    bool implicit_argument_casting = false;
    bool infer_mode = false;
    bool print_leading_space = false;
    bool rtlib = false;
    std::string target = "";
    std::string march = "";
    std::string mcpu = "";
    std::string mtune = "";
    CodeModel code_model = CodeModel::Default;
    RelocationModel relocation_model = RelocationModel::Default;
    std::string arg_o = "";
    bool emit_debug_info = false;
    bool enable_cpython = false;
    bool enable_symengine = false;
    bool link_numpy = false;
    bool run = false;
    bool legacy_array_sections = false;
    // Diagnose requirements of Fortran 2023 that earlier standards relax
    bool std_f23_conformance = false;
    bool ignore_pragma = false;
    bool internal_alloc_check = false;
    bool descriptor_index_64 = false; // Use 64-bit indices in array descriptors (implied by -fdefault-integer-8)
    bool wasm_html = false;
    bool time_report = false;
    int32_t fpe_traps = 0; // Bitmask of LCOMPILERS_FE_* flags
    std::string emcc_embed;
    std::vector<std::string> import_paths;
    Platform platform;
    bool detect_leaks = false;

    CompilerOptions () : platform{get_platform()} {};
};

bool present(Vec<char*> &v, const char* name);
bool present(char** const v, size_t n, const std::string name);
int initialize();

// Floating point exception trap flags (bitmask)
const int32_t LCOMPILERS_FE_INVALID   = 1;
const int32_t LCOMPILERS_FE_ZERO      = 2;
const int32_t LCOMPILERS_FE_OVERFLOW  = 4;
const int32_t LCOMPILERS_FE_UNDERFLOW = 8;
const int32_t LCOMPILERS_FE_INEXACT   = 16;
const int32_t LCOMPILERS_FE_DENORMAL  = 32;

// Whether device code built for `arch` (--gpu-arch; empty: the GPUs of the
// compiling machine) has the grid dependency instructions of --gpu-overlap:
// no architecture named, or sm_90 and newer. The runtime and the kernels
// must agree, so an older named architecture turns the option off.
inline bool gpu_overlap_arch_ok(const std::string &arch) {
    if (arch.empty()) return true;
    if (arch.compare(0, 3, "sm_") != 0) return false;
    int n = 0;
    for (size_t i = 3; i < arch.size() && arch[i] >= '0' && arch[i] <= '9'; i++) {
        n = n * 10 + (arch[i] - '0');
    }
    return n >= 90;
}

} // namespace LCompilers

#endif // LIBASR_UTILS_H
