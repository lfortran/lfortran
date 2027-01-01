#ifndef LFORTRAN_EVALUATOR_H
#define LFORTRAN_EVALUATOR_H

#include <complex>
#include <iostream>
#include <map>
#include <memory>
#include <set>

#include <libasr/alloc.h>
#include <libasr/asr_scopes.h>
#include <libasr/asr.h>
#include <libasr/utils.h>

// Forward declare all needed LLVM classes without importing any LLVM header
// files. Those are only imported in evaluator.cpp and nowhere else, to speed
// up compilation.
namespace llvm {
    class ExecutionEngine;
    class LLVMContext;
    class Module;
    class Function;
    class GlobalVariable;
    class TargetMachine;
    class DataLayout;
    namespace orc {
        class KaleidoscopeJIT;
    }
}

namespace mlir {
    class MLIRContext;
    class ModuleOp;
}

namespace LCompilers {

// When `MACOSX_DEPLOYMENT_TARGET` is set, a macOS triple names that release
// instead of the host OS. Object files and the link then record one minimum,
// which is what Apple's clang does. Other triples, and an unset variable,
// are returned unchanged.
std::string apply_macos_deployment_target(const std::string &triple);

// The macOS version a triple records, such as "15.0.0". Empty when `triple`
// is not a macOS or Darwin triple.
std::string macos_platform_version(const std::string &triple);

// GCC/Clang's default `-mlarge-data-threshold` (64 KiB) for x86-64 ELF
// medium/large code models.
constexpr uint64_t x86_64_large_data_threshold = 65536;

struct LLVMTargetConfig {
    std::string triple;
    std::string cpu = "generic";
    std::string tune_cpu;
    std::string features;
    std::string data_layout;
    CodeModel code_model = CodeModel::Default;
    RelocationModel relocation = RelocationModel::Default;
    bool emit_cpu_attribute = false;
    bool host_target = false;
    bool fast = false;
    OptLevel opt_level = OptLevel::O0;
    // `--fast` without `--no-fast-math`: the backend may fuse a multiply and
    // an add into an FMA, like `-ffp-contract=fast` in clang and flang.
    bool fast_math = false;

    bool uses_x86_64_elf_large_data() const;
    void apply_target_attributes(llvm::Module &module) const;
};

LLVMTargetConfig resolve_llvm_target_config(
    const CompilerOptions &compiler_options);

// The CPU model to use for a host that LLVM detects as `cpu`. LLVM reports
// "generic" for CPUs it does not recognize, and LLVM 11 reports "goldmont" for
// newer Intel CPUs without AVX-512. A real Goldmont has no AVX2, so "goldmont"
// with AVX2 is a wrong guess. The generic cost model prefers 512-bit vectors,
// but known models with the same instruction set use 256-bit vectors, which is
// faster for small loops. Any other name is returned unchanged.
std::string get_known_cpu_model(const std::string &cpu,
    bool has_avx2, bool has_avx512f);

class LLVMModule
{
public:
    std::unique_ptr<llvm::Module> m_m;
    LLVMModule(std::unique_ptr<llvm::Module> m);
    ~LLVMModule();
    std::string str();
    // Return a function return type as a string (real / integer)
    std::string get_return_type(const std::string &fn_name);
    llvm::Function *get_function(const std::string &fn_name);
    llvm::GlobalVariable *get_global(const std::string &global_name);
};

class MLIRModule {
public:
    std::unique_ptr<mlir::ModuleOp> mlir_m;
    std::unique_ptr<mlir::MLIRContext> mlir_ctx;
    std::unique_ptr<llvm::Module> llvm_m;
    std::unique_ptr<llvm::LLVMContext> llvm_ctx;
    MLIRModule(std::unique_ptr<mlir::ModuleOp> m,
        std::unique_ptr<mlir::MLIRContext> ctx);
    ~MLIRModule();
    std::string mlir_str();
    std::string llvm_str();
    void mlir_to_llvm(llvm::LLVMContext &ctx);
};

struct ASRObjectEmbedConfig {
    std::string module_name;
    std::string elf_section_name;
    std::string macho_section_name;
    std::string coff_section_name;
    std::string payload_symbol_name;
    std::string guard_symbol_name;
    std::string guard_ref_name;
};

class LLVMEvaluator
{
private:
    std::unique_ptr<llvm::orc::KaleidoscopeJIT> jit;
    std::unique_ptr<llvm::LLVMContext> context;
    LLVMTargetConfig target_config;
    std::unique_ptr<llvm::TargetMachine> TM;
    // What each module added to the JIT refers to and defines, so that what
    // running code would link can be checked without linking anything (see
    // undefined_symbols()).
    struct JITModule {
        std::vector<std::string> refs;
        // Everything it refers to, directly or through other modules, is
        // known to be defined.
        bool linkable;
    };
    std::vector<JITModule> jit_modules;
    // The module (index into `jit_modules`) that defines each symbol.
    std::map<std::string, size_t> jit_symbols;
    std::set<std::string> process_symbols;
    LLVMEvaluator(LLVMTargetConfig target_config);
    void configure_module(llvm::Module &module) const;
    bool is_process_symbol(const std::string &name);
public:
    LLVMEvaluator(const std::string &t = "");
    LLVMEvaluator(const CompilerOptions &compiler_options);
    ~LLVMEvaluator();
    std::unique_ptr<llvm::Module> parse_module(const std::string &source, const std::string &filename);
    std::unique_ptr<LLVMModule> parse_module2(const std::string &source, const std::string &filename);
    void add_module(const std::string &source);
    void add_module(std::unique_ptr<llvm::Module> mod);
    void add_module(std::unique_ptr<LLVMModule> m);
    // The symbols that running code of `m` would need and that are defined
    // nowhere, neither by a module added earlier nor by the host process. The
    // JIT links a module as a whole the first time a symbol of it is looked
    // up, and with it every module it refers to, so these include what such
    // a module refers to. If linking fails, the symbols involved stay failed
    // for the rest of the session, so nothing is looked up in the modules
    // here, and `m` is not added.
    std::vector<std::string> undefined_symbols(LLVMModule &m);
    intptr_t get_symbol_address(const std::string &name);
    std::string get_asm(llvm::Module &m);
    void save_asm_file(llvm::Module &m, const std::string &filename);
    void save_object_file(llvm::Module &m, const std::string &filename);
    void create_empty_object_file(const std::string &filename);
    void create_asr_object_file(const std::string &filename,
        const std::string &payload,
        const ASRObjectEmbedConfig &embed_config);
    void opt(llvm::Module &m);
    static std::string module_to_string(llvm::Module &m);
    static void print_version_message();
    static std::string llvm_version();
    llvm::LLVMContext &get_context();
    const llvm::DataLayout &get_jit_data_layout();
    const LLVMTargetConfig &get_target_config() const {
        return target_config;
    }
    const llvm::TargetMachine &get_target_machine() const {
        return *TM;
    }
    static void print_targets();
    static std::string get_default_target_triple();

    template<class T, class... Args>
    T execfn(const std::string &name, Args... args) {
        intptr_t addr = get_symbol_address(name);
        T (*f)(Args...) = (T (*)(Args...))addr;
        return f(args...);
    }

    // Cooperative interruption of one JIT call. run_interruptible() calls
    // fn(context) on this thread. Code compiled with
    // CompilerOptions::cell_interrupts polls a process-wide runtime flag at
    // loop back edges, backward gotos and procedure entry, and longjmps back
    // here when the flag is set (src/libasr/runtime/lfortran_interrupt.h).
    // A runtime error longjmps back here too, instead of ending the process.
    // It returns `interrupted` if an interrupt abandoned the call, or was
    // requested before it began, and `failed` if a runtime error did. The
    // abandoned frames are not unwound: what they allocated leaks, and what
    // they had done stays done. `fn` itself must not own anything that needs
    // a destructor while it calls JIT code. Supported on Linux and macOS,
    // x86-64 and AArch64; elsewhere `fn` runs to its end, and a runtime
    // error ends the process.
    enum class CallStatus { completed, interrupted, failed };
    static bool interrupt_supported();
    static CallStatus run_interruptible(void (*fn)(void *context), void *context);
    // Any thread. The running call notices it at its next poll. The request
    // is process-wide: only one interruptible call may run at a time.
    static void request_interrupt();
    // Clears the request, so that later calls run.
    static void clear_interrupt();
};


#ifdef __EMSCRIPTEN__

// WASM executor: replaces ORC JIT for incremental Fortran evaluation in the
// browser. Each cell is compiled to a wasm32 .o, linked into a side module via
// wasm-ld (lld), then loaded with dlopen so its symbols become globally visible.
class WasmLFortranExecutor
{
public:
    WasmLFortranExecutor();
    ~WasmLFortranExecutor();

    void add_module(std::unique_ptr<LLVMModule> m, int eval_count);
    std::unique_ptr<LLVMModule> parse_module2(const std::string &source, const std::string &filename);
    intptr_t get_symbol_address(const std::string &name);
    llvm::LLVMContext &get_context();

    template<class T, class... Args>
    T execfn(const std::string &name, Args... args) {
        intptr_t addr = get_symbol_address(name);
        T (*f)(Args...) = (T (*)(Args...))addr;
        return f(args...);
    }

private:
    std::unique_ptr<llvm::LLVMContext> context;
    std::string TempDir;
    // Definitions belong to this executor; imports of them from later modules
    // use the same names. Runtime imports remain in the process namespace.
    std::map<std::string, std::string> symbols;
    int m_id;
};

#endif // __EMSCRIPTEN__

} // namespace LCompilers

#endif // LFORTRAN_EVALUATOR_H
