#include <algorithm>
#include <csetjmp>
#include <cstdlib>
#include <deque>
#include <iostream>
#include <fstream>
#include <optional>
#include <type_traits>

#include <libasr/runtime/lfortran_interrupt.h>

#include <llvm/IR/LLVMContext.h>
#include <llvm/ADT/STLExtras.h>
#include <llvm/Analysis/ScalarEvolution.h>
#include <llvm/Analysis/Passes.h>
#include <llvm/Analysis/TargetTransformInfo.h>
#include <llvm/Analysis/TargetLibraryInfo.h>
#include <llvm/ExecutionEngine/ExecutionEngine.h>
#include <llvm/ExecutionEngine/GenericValue.h>
#include <llvm/ExecutionEngine/MCJIT.h>
#include <llvm/IR/Argument.h>
#include <llvm/IR/Attributes.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/LegacyPassManager.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/DynamicLibrary.h>
#include <llvm/Support/ManagedStatic.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/ADT/APFloat.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/ADT/STLExtras.h>
#include <llvm/ADT/StringMap.h>
#include <llvm/IR/Verifier.h>
#include <llvm/MC/MCSubtargetInfo.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/Target/TargetMachine.h>
#include <llvm/Transforms/Scalar.h>
#include <llvm/Transforms/Scalar/GVN.h>
#include <llvm/Transforms/InstCombine/InstCombine.h>
#include <llvm/Transforms/Scalar/InstSimplifyPass.h>
#include <llvm/Transforms/IPO.h>
#include <llvm/Transforms/IPO/AlwaysInliner.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>
#if LLVM_VERSION_MAJOR >= 9
#include <llvm/Transforms/Instrumentation/AddressSanitizer.h>
#include <llvm/Transforms/Instrumentation/ThreadSanitizer.h>
#endif
#include <llvm/ExecutionEngine/ObjectCache.h>
#include <llvm/Support/CommandLine.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/Path.h>
#include <llvm/AsmParser/Parser.h>
#include <llvm/Support/SourceMgr.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/Target/TargetOptions.h>
#if LLVM_VERSION_MAJOR >= 14
#    include <llvm/MC/TargetRegistry.h>
#else
#    include <llvm/Support/TargetRegistry.h>
#endif
#if LLVM_VERSION_MAJOR >= 17
    // TODO: removed from LLVM 17
    #include <llvm/Passes/PassBuilder.h>
    #include <llvm/Transforms/Scalar/LICM.h>
    #include <llvm/Transforms/Scalar/LoopPassManager.h>
    #include <llvm/Transforms/Scalar/SimpleLoopUnswitch.h>
    #include <llvm/Transforms/Scalar/SROA.h>
    #include <llvm/Transforms/Scalar/SimplifyCFG.h>
#else
#    include <llvm/Transforms/IPO/PassManagerBuilder.h>
#endif

// `llvm/ADT/Triple.h` and `llvm/Support/Host.h` moved to `llvm/TargetParser/`
// in LLVM 17; only `Host.h` was left behind as a forwarding header.
#if LLVM_VERSION_MAJOR >= 17
#    include <llvm/TargetParser/Host.h>
#    include <llvm/TargetParser/Triple.h>
#else
#    include <llvm/ADT/Triple.h>
#    include <llvm/Support/Host.h>
#endif
#if LLVM_VERSION_MAJOR < 18
#    include <llvm/Transforms/Vectorize.h>
#endif
// The per-architecture target parsers moved to `llvm/TargetParser/` in LLVM 16.
#ifdef HAVE_TARGET_AARCH64
#    if LLVM_VERSION_MAJOR >= 16
#        include <llvm/TargetParser/AArch64TargetParser.h>
#    else
#        include <llvm/Support/AArch64TargetParser.h>
#    endif
#endif
// `X86TargetParser.h` was only introduced in LLVM 11, so `--arch` cannot be
// resolved for x86 targets when building against an older LLVM.
#if defined(HAVE_TARGET_X86) && LLVM_VERSION_MAJOR >= 11
#    define LFORTRAN_HAVE_X86_TARGET_PARSER 1
#    if LLVM_VERSION_MAJOR >= 16
#        include <llvm/TargetParser/X86TargetParser.h>
#    else
#        include <llvm/Support/X86TargetParser.h>
#    endif
#endif

#include <libasr/codegen/KaleidoscopeJIT.h>
#include <libasr/codegen/evaluator.h>
#include <libasr/codegen/asr_to_llvm.h>
#include <libasr/codegen/llvm_execution_scopes.h>
#include <libasr/codegen/llvm_reductions.h>
#include <libasr/codegen/llvm_rsqrt.h>
#include <libasr/codegen/asr_to_cpp.h>
#include <libasr/exception.h>
#include <libasr/asr.h>
#include <libasr/string_utils.h>

#ifdef HAVE_LFORTRAN_MLIR
#include <mlir/IR/BuiltinOps.h>
#include <mlir/Target/LLVMIR/Export.h>
#endif

// LLD wasm driver — included at global scope so LLD_HAS_DRIVER declares
// ::lld::wasm::link in the global lld namespace, not inside LCompilers.
#ifdef __EMSCRIPTEN__
#include <atomic>
#include <dlfcn.h>
#include <lld/Common/Driver.h>
LLD_HAS_DRIVER(wasm)
#endif

namespace LCompilers {

namespace {

void initialize_llvm_targets()
{
    llvm::InitializeNativeTarget();
    llvm::InitializeNativeTargetAsmPrinter();
    llvm::InitializeNativeTargetAsmParser();

#ifdef HAVE_TARGET_AARCH64
    LLVMInitializeAArch64Target();
    LLVMInitializeAArch64TargetInfo();
    LLVMInitializeAArch64TargetMC();
    LLVMInitializeAArch64AsmPrinter();
    LLVMInitializeAArch64AsmParser();
#endif
#ifdef HAVE_TARGET_X86
    LLVMInitializeX86Target();
    LLVMInitializeX86TargetInfo();
    LLVMInitializeX86TargetMC();
    LLVMInitializeX86AsmPrinter();
    LLVMInitializeX86AsmParser();
#endif
#ifdef HAVE_TARGET_WASM
    LLVMInitializeWebAssemblyTarget();
    LLVMInitializeWebAssemblyTargetInfo();
    LLVMInitializeWebAssemblyTargetMC();
    LLVMInitializeWebAssemblyAsmPrinter();
    LLVMInitializeWebAssemblyAsmParser();
#endif
}

const llvm::Target *get_llvm_target(const std::string &triple)
{
    std::string error;
#if LLVM_VERSION_MAJOR >= 21
    const llvm::Target *target = llvm::TargetRegistry::lookupTarget(
        llvm::Triple(triple), error);
#else
    const llvm::Target *target = llvm::TargetRegistry::lookupTarget(
        triple, error);
#endif
    if (!target) {
        throw LCompilersException(error);
    }
    return target;
}

bool is_host_target(const llvm::Triple &target)
{
    llvm::Triple host(llvm::Triple::normalize(
        llvm::sys::getDefaultTargetTriple()));
    if (target.getArch() != host.getArch()) {
        return false;
    }
    if (target.getOS() == host.getOS()
            && target.getEnvironment() == host.getEnvironment()) {
        return true;
    }
    // Darwin and MacOSX name one Apple platform. MACOSX_DEPLOYMENT_TARGET
    // rewrites the default darwin triple to macosxMAJOR.MINOR.MICRO, and
    // that host is still the machine we are compiling on.
    return target.isMacOSX() && host.isMacOSX()
        && target.getVendor() == host.getVendor()
        && target.getEnvironment() == host.getEnvironment();
}

std::string join_features(const std::vector<std::string> &features)
{
    std::string result;
    for (size_t i = 0; i < features.size(); i++) {
        if (i > 0) {
            result += ",";
        }
        result += features[i];
    }
    return result;
}

std::vector<std::string> get_detected_host_features()
{
    std::vector<std::string> features;
#if LLVM_VERSION_MAJOR >= 19
    auto host_features = llvm::sys::getHostCPUFeatures();
#else
    llvm::StringMap<bool, llvm::MallocAllocator> host_features;
    llvm::sys::getHostCPUFeatures(host_features);
#endif
    features.reserve(host_features.size());
    for (const auto &feature: host_features) {
        features.push_back(
            std::string(feature.getValue() ? "+" : "-")
            + feature.getKey().str());
    }
    std::sort(features.begin(), features.end());
    return features;
}

bool host_has_feature(const char *name)
{
#if LLVM_VERSION_MAJOR >= 19
    auto host_features = llvm::sys::getHostCPUFeatures();
#else
    llvm::StringMap<bool, llvm::MallocAllocator> host_features;
    llvm::sys::getHostCPUFeatures(host_features);
#endif
    return host_features.lookup(name);
}

#if defined(HAVE_TARGET_AARCH64) && LLVM_VERSION_MAJOR >= 18
std::vector<std::string> get_aarch64_extension_features(
    const llvm::AArch64::ExtensionSet &extensions)
{
#if LLVM_VERSION_MAJOR == 18
    std::vector<llvm::StringRef> parsed_features;
    extensions.toLLVMFeatureList(parsed_features);
    std::vector<std::string> features;
    features.reserve(parsed_features.size());
    for (llvm::StringRef feature: parsed_features) {
        features.push_back(feature.str());
    }
    return features;
#else
    std::vector<std::string> features;
    extensions.toLLVMFeatureList(features);
    return features;
#endif
}
#endif

std::vector<std::string> get_aarch64_cpu_features(
    const std::string &cpu, const llvm::Triple &triple)
{
#ifdef HAVE_TARGET_AARCH64
#if LLVM_VERSION_MAJOR >= 18
    std::optional<llvm::AArch64::CpuInfo> cpu_info
        = llvm::AArch64::parseCpu(cpu);
    if (!cpu_info) {
        throw LCompilersException("unsupported cpu '" + cpu
            + "' for target '" + triple.str() + "'");
    }
    llvm::AArch64::ExtensionSet extensions;
    extensions.addCPUDefaults(*cpu_info);
    return get_aarch64_extension_features(extensions);
#else
#if LLVM_VERSION_MAJOR == 17
    std::optional<llvm::AArch64::CpuInfo> cpu_info
        = llvm::AArch64::parseCpu(cpu);
    if (!cpu_info) {
        throw LCompilersException("unsupported cpu '" + cpu
            + "' for target '" + triple.str() + "'");
    }
    std::vector<llvm::StringRef> parsed_features = {
        cpu_info->Arch.ArchFeature
    };
    llvm::AArch64::getExtensionFeatures(
        cpu_info->getImpliedExtensions(), parsed_features);
#elif LLVM_VERSION_MAJOR == 16
    const llvm::AArch64::CpuInfo &cpu_info
        = llvm::AArch64::parseCpu(cpu);
    if (cpu_info.Name == "invalid") {
        throw LCompilersException("unsupported cpu '" + cpu
            + "' for target '" + triple.str() + "'");
    }
    std::vector<llvm::StringRef> parsed_features = {
        cpu_info.Arch.ArchFeature
    };
    llvm::AArch64::getExtensionFeatures(
        llvm::AArch64::getDefaultExtensions(cpu, cpu_info.Arch),
        parsed_features);
#else
    llvm::AArch64::ArchKind arch = llvm::AArch64::parseCPUArch(cpu);
    if (arch == llvm::AArch64::ArchKind::INVALID) {
        throw LCompilersException("unsupported cpu '" + cpu
            + "' for target '" + triple.str() + "'");
    }
    std::vector<llvm::StringRef> parsed_features;
    llvm::AArch64::getArchFeatures(arch, parsed_features);
    llvm::AArch64::getExtensionFeatures(
        llvm::AArch64::getDefaultExtensions(cpu, arch), parsed_features);
#endif
    std::vector<std::string> features;
    features.reserve(parsed_features.size());
    for (llvm::StringRef feature: parsed_features) {
        features.push_back(feature.str());
    }
    return features;
#endif
#else
    (void)cpu;
    throw LCompilersException("cpu feature detection is not supported for target '"
        + triple.str() + "' by this LFortran build");
#endif
}

std::string get_host_cpu(const std::string &option,
    const LLVMTargetConfig &config)
{
    if (!config.host_target) {
        throw LCompilersException("`" + option
            + "=native` is only supported when targeting the host");
    }
    std::string cpu = llvm::sys::getHostCPUName().str();
    if (cpu.empty()) {
        throw LCompilersException("could not detect the host cpu for `"
            + option + "=native`");
    }
    return cpu;
}

bool is_valid_cpu(const llvm::Target &target, const llvm::Triple &triple,
    const std::string &cpu)
{
    if (cpu == "generic") {
        return true;
    }
    std::unique_ptr<llvm::MCSubtargetInfo> subtarget(
#if LLVM_VERSION_MAJOR >= 22
        target.createMCSubtargetInfo(triple, "generic", "")
#else
        target.createMCSubtargetInfo(triple.str(), "generic", "")
#endif
    );
    return subtarget && subtarget->isCPUStringValid(cpu);
}

void validate_cpu(const llvm::Target &target, const llvm::Triple &triple,
    const std::string &cpu, const std::string &option)
{
    if (!is_valid_cpu(target, triple, cpu)) {
        throw LCompilersException("unsupported cpu '" + cpu
            + "' for target '" + triple.str() + "' in `" + option + "`");
    }
}

// Resolve `native` for `--cpu` / `--tune`. LLVM reports "generic" when it
// cannot identify the host, and may name a CPU that this LLVM's code generator
// does not accept; falling back to "generic" keeps `--fast` and
// `<option>=native` working on such hosts instead of failing the compilation.
std::string resolve_native_cpu(const llvm::Target &target,
    const llvm::Triple &triple, const std::string &option,
    const LLVMTargetConfig &config)
{
    std::string cpu = get_host_cpu(option, config);
    if (!is_valid_cpu(target, triple, cpu)) {
        return "generic";
    }
    if (cpu == "generic") {
        // LLVM reports "generic" for CPUs it does not recognize. Its generic
        // cost model prefers 512-bit vectors, but known models with the same
        // instruction set use 256-bit vectors, which is faster for small
        // loops. Keep the detected features and only switch the CPU model.
        if (host_has_feature("avx512f")) {
            return "skylake-avx512";
        } else if (host_has_feature("avx2")) {
            return "haswell";
        }
    }
    return cpu;
}

std::vector<std::string> get_aarch64_arch_features(
    const std::string &march, const llvm::Triple &triple)
{
#ifdef HAVE_TARGET_AARCH64
    llvm::SmallVector<llvm::StringRef, 8> parts;
    llvm::StringRef(march).split(parts, '+', -1, false);
    if (parts.empty()) {
        throw LCompilersException("missing architecture in `--arch`");
    }

#if LLVM_VERSION_MAJOR >= 18
    const llvm::AArch64::ArchInfo *arch
        = llvm::AArch64::parseArch(parts[0]);
    if (!arch) {
        throw LCompilersException("unsupported architecture '" + march
            + "' for target '" + triple.str()
            + "'; use `--cpu` for processor names");
    }
    llvm::AArch64::ExtensionSet extensions;
    extensions.addArchDefaults(*arch);
    for (size_t i = 1; i < parts.size(); i++) {
        if (!extensions.parseModifier(parts[i])) {
            throw LCompilersException("unsupported architecture extension '"
                + parts[i].str() + "' in `--arch=" + march + "`");
        }
    }
    return get_aarch64_extension_features(extensions);
#else
#if LLVM_VERSION_MAJOR == 17
    std::optional<llvm::AArch64::ArchInfo> arch_info
        = llvm::AArch64::parseArch(parts[0]);
    if (!arch_info) {
        throw LCompilersException("unsupported architecture '" + march
            + "' for target '" + triple.str()
            + "'; use `--cpu` for processor names");
    }
    std::vector<llvm::StringRef> parsed_features = {
        arch_info->ArchFeature
    };
    llvm::AArch64::getExtensionFeatures(
        arch_info->DefaultExts, parsed_features);
#elif LLVM_VERSION_MAJOR == 16
    const llvm::AArch64::ArchInfo &arch
        = llvm::AArch64::parseArch(parts[0]);
    if (arch.Name == "invalid") {
        throw LCompilersException("unsupported architecture '" + march
            + "' for target '" + triple.str()
            + "'; use `--cpu` for processor names");
    }
    std::vector<llvm::StringRef> parsed_features = {
        arch.ArchFeature
    };
    llvm::AArch64::getExtensionFeatures(
        llvm::AArch64::getDefaultExtensions("", arch), parsed_features);
#else
    llvm::AArch64::ArchKind arch = llvm::AArch64::parseArch(parts[0]);
    if (arch == llvm::AArch64::ArchKind::INVALID) {
        throw LCompilersException("unsupported architecture '" + march
            + "' for target '" + triple.str()
            + "'; use `--cpu` for processor names");
    }
    std::vector<llvm::StringRef> parsed_features;
    llvm::AArch64::getArchFeatures(arch, parsed_features);
    llvm::AArch64::getExtensionFeatures(
        llvm::AArch64::getDefaultExtensions("", arch), parsed_features);
#endif
    std::vector<std::string> features;
    features.reserve(parsed_features.size() + parts.size() - 1);
    for (llvm::StringRef feature: parsed_features) {
        features.push_back(feature.str());
    }
    for (size_t i = 1; i < parts.size(); i++) {
        llvm::StringRef extension = parts[i];
        bool disable = extension.consume_front("no");
        llvm::StringRef feature
            = llvm::AArch64::getArchExtFeature(extension);
        if (feature.empty()) {
            throw LCompilersException("unsupported architecture extension '"
                + parts[i].str() + "' in `--arch=" + march + "`");
        }
        std::string feature_string = feature.str();
        if (disable) {
            if (!feature_string.empty() && feature_string[0] == '+') {
                feature_string[0] = '-';
            } else {
                feature_string = "-" + feature_string;
            }
        }
        features.push_back(feature_string);
    }
    return features;
#endif
#else
    (void)march;
    throw LCompilersException("`--arch` is not supported for target '"
        + triple.str() + "' by this LFortran build");
#endif
}

std::vector<std::string> get_x86_arch_features(
    const std::string &march, const llvm::Triple &triple)
{
#ifdef LFORTRAN_HAVE_X86_TARGET_PARSER
    bool only_64_bit = triple.getArch() == llvm::Triple::x86_64;
    if (llvm::X86::parseArchX86(march, only_64_bit)
            == llvm::X86::CK_None) {
        throw LCompilersException("unsupported architecture '" + march
            + "' for target '" + triple.str() + "'");
    }
    llvm::SmallVector<llvm::StringRef, 32> parsed_features;
#if LLVM_VERSION_MAJOR >= 22
    llvm::X86::getFeaturesForCPU(march, parsed_features, true);
#else
    llvm::X86::getFeaturesForCPU(march, parsed_features);
#endif
    std::vector<std::string> features;
    features.reserve(parsed_features.size());
    for (llvm::StringRef feature: parsed_features) {
#if LLVM_VERSION_MAJOR >= 22
        features.push_back(feature.str());
#else
        features.push_back("+" + feature.str());
#endif
    }
    return features;
#else
    (void)march;
    throw LCompilersException("`--arch` is not supported for target '"
        + triple.str() + "' by this LFortran build");
#endif
}

std::vector<std::string> get_arch_features(
    const std::string &march, const llvm::Triple &triple,
    const LLVMTargetConfig &config)
{
    if (march == "native") {
        std::string host_cpu = get_host_cpu("--arch", config);
        std::vector<std::string> features;
        // LLVM reports "generic" when it cannot identify the host, and a CPU
        // newer than this LLVM release is not in its architecture tables
        // either. Neither is a user error, so treat the table lookup as a
        // best-effort refinement: the detected feature set below is what
        // `native` actually promises.
        if (host_cpu != "generic") {
            try {
                if (triple.isAArch64()) {
                    features = get_aarch64_cpu_features(host_cpu, triple);
                } else if (triple.getArch() == llvm::Triple::x86
                        || triple.getArch() == llvm::Triple::x86_64) {
                    features = get_x86_arch_features(host_cpu, triple);
                }
            } catch (const LCompilersException &) {
                features.clear();
            }
        }
        std::vector<std::string> detected_features
            = get_detected_host_features();
        features.insert(features.end(), detected_features.begin(),
            detected_features.end());
        return features;
    }
    if (triple.isAArch64()) {
        return get_aarch64_arch_features(march, triple);
    }
    if (triple.getArch() == llvm::Triple::x86
            || triple.getArch() == llvm::Triple::x86_64) {
        return get_x86_arch_features(march, triple);
    }
    throw LCompilersException("`--arch` is not supported for target '"
        + triple.str() + "'");
}

#if LLVM_VERSION_MAJOR >= 18
using CodeGenOptLevel = llvm::CodeGenOptLevel;
#else
using CodeGenOptLevel = llvm::CodeGenOpt::Level;
#endif

bool is_wasm_triple(const llvm::Triple &triple)
{
    return triple.getArch() == llvm::Triple::wasm32
        || triple.getArch() == llvm::Triple::wasm64;
}

// Machine code generation follows clang and flang: the default mode is -O0,
// which selects the -O0 instruction selector and the fast register allocator;
// -O1 uses Less, -O2/-Os use Default, and -O3 / --fast use Aggressive.
CodeGenOptLevel codegen_opt_level(const LLVMTargetConfig &config)
{
    if (config.fast) {
        return CodeGenOptLevel::Aggressive;
    }
    switch (config.opt_level) {
        case OptLevel::O0:
            // At -O0 the WebAssembly backend skips register stackification and
            // coloring, so every virtual register becomes a separate local, and large
            // functions exceed the 50000 locals per function that engines accept.
            if (is_wasm_triple(llvm::Triple(config.triple))) {
                return CodeGenOptLevel::Default;
            }
            return CodeGenOptLevel::None;
        case OptLevel::O1:
            return CodeGenOptLevel::Less;
        case OptLevel::O2:
        case OptLevel::Os:
            return CodeGenOptLevel::Default;
        case OptLevel::O3:
            return CodeGenOptLevel::Aggressive;
    }
    return CodeGenOptLevel::None;
}

RM_OPTIONAL_TYPE<llvm::CodeModel::Model> to_llvm_code_model(
    CodeModel code_model)
{
    switch (code_model) {
        case CodeModel::Default: return {};
        case CodeModel::Tiny:
#if LLVM_VERSION_MAJOR >= 8
            return llvm::CodeModel::Tiny;
#else
            return {};
#endif
        case CodeModel::Small: return llvm::CodeModel::Small;
        case CodeModel::Kernel: return llvm::CodeModel::Kernel;
        case CodeModel::Medium: return llvm::CodeModel::Medium;
        case CodeModel::Large: return llvm::CodeModel::Large;
    }
    return {};
}

void validate_code_model(const llvm::Triple &triple, CodeModel code_model)
{
    if (code_model == CodeModel::Default) {
        return;
    }
#if LLVM_VERSION_MAJOR < 8
    if (code_model == CodeModel::Tiny) {
        throw LCompilersException(
            "code model 'tiny' is not supported by LLVM "
            + std::to_string(LLVM_VERSION_MAJOR));
    }
#endif
    if (triple.isAArch64()) {
        if (code_model == CodeModel::Small) {
            return;
        }
        if (code_model == CodeModel::Tiny) {
            if (triple.isOSBinFormatELF()) {
                return;
            }
            throw LCompilersException(
                "code model 'tiny' is only supported on ELF for target '"
                + triple.str() + "'");
        }
        if (code_model == CodeModel::Large) {
            if (!triple.isOSBinFormatCOFF()) {
                return;
            }
            throw LCompilersException(
                "code model 'large' is not supported on COFF for target '"
                + triple.str() + "'");
        }
        throw LCompilersException("unsupported code model '"
            + code_model_to_string(code_model) + "' for target '"
            + triple.str() + "'");
    }
    if (triple.getArch() == llvm::Triple::x86) {
        if (code_model == CodeModel::Small) {
            return;
        }
        throw LCompilersException("unsupported code model '"
            + code_model_to_string(code_model) + "' for target '"
            + triple.str() + "'");
    }
    if (triple.getArch() == llvm::Triple::x86_64) {
        if (code_model == CodeModel::Tiny) {
            throw LCompilersException("unsupported code model 'tiny' for target '"
                + triple.str() + "'");
        }
#if LLVM_VERSION_MAJOR < 11
        // The x86-64 backend of LLVM 7-10 crashes lowering a constant pool
        // load (e.g. a floating-point literal) in position independent code
        // under the medium model.
        if (code_model == CodeModel::Medium) {
            throw LCompilersException(
                "code model 'medium' is not supported for target '"
                + triple.str() + "' by LLVM "
                + std::to_string(LLVM_VERSION_MAJOR));
        }
#endif
        return;
    }
    if (code_model == CodeModel::Tiny || code_model == CodeModel::Kernel) {
        throw LCompilersException("unsupported code model '"
            + code_model_to_string(code_model) + "' for target '"
            + triple.str() + "'");
    }
}

std::unique_ptr<llvm::TargetMachine> create_target_machine(
    const LLVMTargetConfig &config)
{
    const llvm::Target *target = get_llvm_target(config.triple);
    llvm::TargetOptions options;
    // The IR of `--fast` already allows contraction (`fast` flags), but the
    // AArch64 backend of LLVM 11 only fuses with this option.
    if (config.fast_math) {
        options.AllowFPOpFusion = llvm::FPOpFusion::Fast;
    }
    llvm::Triple triple(config.triple);
    validate_code_model(triple, config.code_model);
    // ELF startup code runs .init_array. LLD leaves .ctors as its own section,
    // so constructors there never run. Clang emits .init_array on ELF.
    if (triple.isOSBinFormatELF()) {
        options.UseInitArray = true;
    }
    // WebAssembly objects are linked into static executables (wasm-ld for
    // WASI, emcc for Emscripten), which do not need position independent
    // code; clang also defaults to the static model there. In the PIC model
    // the WebAssembly backend lowers a call through a pointer that was just
    // loaded with a function's address as a direct `call` with a GOT
    // relocation, which produces an invalid module.
    bool is_wasm = is_wasm_triple(triple);
    RM_OPTIONAL_TYPE<llvm::Reloc::Model> relocation_model
        = is_wasm ? llvm::Reloc::Model::Static : llvm::Reloc::Model::PIC_;
    RM_OPTIONAL_TYPE<llvm::CodeModel::Model> code_model
        = to_llvm_code_model(config.code_model);
    llvm::TargetMachine *machine = target->createTargetMachine(
#if LLVM_VERSION_MAJOR >= 21
        llvm::Triple(config.triple),
#else
        config.triple,
#endif
        config.cpu, config.features, options, relocation_model, code_model,
        codegen_opt_level(config));
    if (!machine) {
        throw LCompilersException("could not create target machine for '"
            + config.triple + "'");
    }
#if LLVM_VERSION_MAJOR >= 18
    // Match GCC/Clang's 64 KiB large-data threshold on x86-64 ELF so small
    // globals keep PC-relative addressing while large arrays go to .lbss/.ldata.
    if (config.uses_x86_64_elf_large_data()) {
        machine->setLargeDataThreshold(x86_64_large_data_threshold);
    }
#endif
    // At -O0 the AArch64 backend selects GlobalISel (clang uses it too), whose
    // localizer scans a basic block linearly for each value it moves, so code
    // generation time is quadratic in the size of large blocks. Select
    // FastISel instead, as on x86-64; it falls back to SelectionDAG for what
    // it does not handle.
    if (machine->getOptLevel() == CodeGenOptLevel::None
            && triple.isAArch64()) {
        machine->setGlobalISel(false);
    }
    return std::unique_ptr<llvm::TargetMachine>(machine);
}

LLVMTargetConfig resolve_target_only(const std::string &target)
{
    CompilerOptions compiler_options;
    compiler_options.target = target;
    return resolve_llvm_target_config(compiler_options);
}

} // namespace

bool LLVMTargetConfig::uses_x86_64_elf_large_data() const
{
    if (code_model != CodeModel::Medium && code_model != CodeModel::Large) {
        return false;
    }
    llvm::Triple target_triple(triple);
    return target_triple.getArch() == llvm::Triple::x86_64
        && target_triple.isOSBinFormatELF();
}

void LLVMTargetConfig::apply_target_attributes(llvm::Module &module) const
{
#if LLVM_VERSION_MAJOR >= 8
    if (auto llvm_code_model = to_llvm_code_model(code_model)) {
        if (!module.getModuleFlag("Code Model")) {
            module.setCodeModel(*llvm_code_model);
        }
    }
#endif
#if LLVM_VERSION_MAJOR >= 18
    if (uses_x86_64_elf_large_data()
            && !module.getModuleFlag("Large Data Threshold")) {
        module.setLargeDataThreshold(x86_64_large_data_threshold);
    }
#endif
    // Native code uses the PIC relocation model in every case (WebAssembly
    // stays static, see `create_target_machine`). Like clang's `-fPIC` and
    // `-fPIE`, `--pic` and `--pie` record the PIC or PIE level, and `--pie`
    // lets the code reach its own definitions directly instead of through
    // the global offset table, because an executable cannot interpose them.
    if (relocation != RelocationModel::Default
            && !is_wasm_triple(llvm::Triple(triple))) {
        if (!module.getModuleFlag("PIC Level")) {
            module.setPICLevel(llvm::PICLevel::BigPIC);
        }
        if (relocation == RelocationModel::PIE) {
            if (!module.getModuleFlag("PIE Level")) {
                module.setPIELevel(llvm::PIELevel::Large);
            }
            for (llvm::GlobalValue &value : module.global_values()) {
                if (!value.isDeclarationForLinker()
                        && !value.isInterposable()
                        && !value.hasExternalWeakLinkage()) {
                    value.setDSOLocal(true);
                }
            }
        }
    }
    for (llvm::Function &function: module) {
        if (function.isDeclaration()) {
            continue;
        }
        if (emit_cpu_attribute) {
            function.addFnAttr("target-cpu", cpu);
        }
        if (!features.empty()) {
            function.addFnAttr("target-features", features);
        }
        if (!tune_cpu.empty()) {
            function.addFnAttr("tune-cpu", tune_cpu);
        }
    }
}

namespace {

// "15", "15.7" and "15.7.1" are accepted. Missing components are 0.
bool parse_macos_version(const char *text, unsigned &major, unsigned &minor,
        unsigned &micro) {
    major = 0;
    minor = 0;
    micro = 0;
    if (text == nullptr || *text == '\0') {
        return false;
    }
    char *end = nullptr;
    unsigned long value = std::strtoul(text, &end, 10);
    if (end == text) {
        return false;
    }
    major = static_cast<unsigned>(value);
    if (*end == '\0') {
        return true;
    }
    if (*end != '.') {
        return false;
    }
    text = end + 1;
    value = std::strtoul(text, &end, 10);
    if (end == text) {
        return false;
    }
    minor = static_cast<unsigned>(value);
    if (*end == '\0') {
        return true;
    }
    if (*end != '.') {
        return false;
    }
    text = end + 1;
    value = std::strtoul(text, &end, 10);
    if (end == text || *end != '\0') {
        return false;
    }
    micro = static_cast<unsigned>(value);
    return true;
}

std::string format_macos_version(unsigned major, unsigned minor, unsigned micro) {
    return std::to_string(major) + "." + std::to_string(minor) + "."
        + std::to_string(micro);
}

bool macos_version_numbers(const llvm::Triple &triple, unsigned &major,
        unsigned &minor, unsigned &micro) {
#if LLVM_VERSION_MAJOR >= 15
    llvm::VersionTuple version;
    if (!triple.getMacOSXVersion(version)) {
        return false;
    }
    major = version.getMajor();
    minor = version.getMinor() ? *version.getMinor() : 0;
    micro = version.getSubminor() ? *version.getSubminor() : 0;
    return true;
#else
    return triple.getMacOSXVersion(major, minor, micro);
#endif
}

} // namespace

std::string apply_macos_deployment_target(const std::string &triple) {
    const char *deployment = std::getenv("MACOSX_DEPLOYMENT_TARGET");
    unsigned major = 0;
    unsigned minor = 0;
    unsigned micro = 0;
    if (!parse_macos_version(deployment, major, minor, micro)) {
        return triple;
    }
    llvm::Triple rewritten(triple);
    if (!rewritten.isMacOSX()) {
        return triple;
    }
    rewritten.setOSName("macosx" + format_macos_version(major, minor, micro));
    return rewritten.str();
}

std::string macos_platform_version(const std::string &triple) {
    llvm::Triple parsed(triple);
    if (!parsed.isMacOSX()) {
        return "";
    }
    unsigned major = 0;
    unsigned minor = 0;
    unsigned micro = 0;
    if (!macos_version_numbers(parsed, major, minor, micro)) {
        return "";
    }
    return format_macos_version(major, minor, micro);
}

LLVMTargetConfig resolve_llvm_target_config(
    const CompilerOptions &compiler_options)
{
    initialize_llvm_targets();

    LLVMTargetConfig config;
    config.fast = compiler_options.po.fast;
    config.opt_level = compiler_options.po.fast
        ? OptLevel::O3 : compiler_options.po.opt_level;
    config.fast_math = compiler_options.po.assume_no_runtime_errors()
        && !compiler_options.po.no_fast_math;
    config.code_model = compiler_options.code_model;
    config.relocation = compiler_options.relocation_model;
    config.triple = compiler_options.target.empty()
        ? apply_macos_deployment_target(llvm::sys::getDefaultTargetTriple())
        : llvm::Triple::normalize(compiler_options.target);
    llvm::Triple triple(config.triple);
    config.host_target = is_host_target(triple);
    const llvm::Target *target = get_llvm_target(config.triple);
    validate_code_model(triple, config.code_model);

    std::string march = compiler_options.march;
    std::string mcpu = compiler_options.mcpu;
    std::string mtune = compiler_options.mtune;
    if (config.fast && compiler_options.target.empty()
            && march.empty() && mcpu.empty() && mtune.empty()) {
        mcpu = "native";
    }

    std::vector<std::string> features;
    if (!march.empty()) {
        features = get_arch_features(march, triple, config);
    }

    std::string resolved_cpu;
    if (!mcpu.empty()) {
        resolved_cpu = mcpu == "native"
            ? resolve_native_cpu(*target, triple, "--cpu", config)
            : mcpu;
        validate_cpu(*target, triple, resolved_cpu, "--cpu");
    }

    if (!march.empty()) {
        config.cpu = "generic";
        if (!resolved_cpu.empty()) {
            config.tune_cpu = resolved_cpu;
        }
    } else if (!resolved_cpu.empty()) {
        config.cpu = resolved_cpu;
        config.emit_cpu_attribute = true;
        if (mcpu == "native") {
            features = get_detected_host_features();
        }
    }

    if (!mtune.empty()) {
        config.tune_cpu = mtune == "native"
            ? resolve_native_cpu(*target, triple, "--tune", config)
            : mtune;
        validate_cpu(*target, triple, config.tune_cpu, "--tune");
    }

#if LLVM_VERSION_MAJOR < 10
    // The x86 backends of LLVM 7, 8 and 9 add the fp128 register class (XMM)
    // to an x86-64 subtarget only when it has MMX (X86ISelLowering.cpp:
    // `is64Bit() && hasMMX()`). Without it, fp128 arguments are expanded into
    // integer pairs, so real(16) arithmetic and comparisons call the libgcc
    // helpers (e.g. __subtf3, __lttf2) with fp128 in general purpose
    // registers, while libgcc and the psABI expect SSE registers, and every
    // real(16) result is wrong. The "generic" CPU that we use by default has
    // only x87 plus the 64-bit baseline SSE2, but no MMX. Target the x86-64
    // baseline, which clang uses by default and which includes MMX. LLVM 10
    // removed the MMX condition.
    if (march.empty() && resolved_cpu.empty()
            && triple.getArch() == llvm::Triple::x86_64) {
        config.cpu = "x86-64";
    }
#endif
#if LLVM_VERSION_MAJOR >= 19
    if (compiler_options.po.fast && triple.getArch() == llvm::Triple::x86_64) {
        features.push_back("+prefer-no-gather");
        features.push_back("+prefer-no-scatter");
    }
#endif
    config.features = join_features(features);
    std::unique_ptr<llvm::TargetMachine> machine
        = create_target_machine(config);
    config.data_layout
        = machine->createDataLayout().getStringRepresentation();
    return config;
}

// Extracts the integer from APInt.
// APInt does not seem to have this functionality, so we implement it here.
uint64_t APInt_getint(const llvm::APInt &i) {
    // The APInt::isSingleWord() is private, but we can emulate it:
    bool isSingleWord = !i.needsCleanup();
    if (isSingleWord) {
        return *i.getRawData();
    } else {
        throw std::runtime_error("APInt too large to fit uint64_t");
    }
}

LLVMModule::LLVMModule(std::unique_ptr<llvm::Module> m)
{
    m_m = std::move(m);
}

LLVMModule::~LLVMModule() = default;

std::string LLVMModule::str()
{
    return LLVMEvaluator::module_to_string(*m_m);
}

llvm::Function *LLVMModule::get_function(const std::string &fn_name) {
    llvm::Module *m = m_m.get();
    return m->getFunction(fn_name);
}

llvm::GlobalVariable *LLVMModule::get_global(const std::string &global_name) {
    llvm::Module *m = m_m.get();
    return m->getNamedGlobal(global_name);
}

std::string LLVMModule::get_return_type(const std::string &fn_name)
{
    llvm::Module *m = m_m.get();
    llvm::Function *fn = m->getFunction(fn_name);
    if (!fn) {
        return "none";
    }
    llvm::Type *type = fn->getReturnType();
    if (type->isFloatTy()) {
        return "real4";
    } else if (type->isDoubleTy()) {
        return "real8";
    } else if (type->isIntegerTy(1)) {
        return "logical";
    } else if (type->isIntegerTy(32)) {
        return "integer4";
    } else if (type->isIntegerTy(64)) {
        return "integer8";
    } else if (type->isStructTy()) {
        llvm::StructType *st = llvm::cast<llvm::StructType>(type);
        if (st->hasName()) {
            if (startswith(std::string(st->getName()), "complex_4")) {
                return "complex4";
            } else if (startswith(std::string(st->getName()), "complex_8")) {
                return "complex8";
            } else {
                throw LCompilersException("LLVMModule::get_return_type(): StructType return type `" + std::string(st->getName()) + "` not supported");
            }
        } else {
            throw LCompilersException("LLVMModule::get_return_type(): Noname struct return type not supported");
        }
    } else if (type->isVectorTy()) {
        // Used for passing complex_4 on some platforms
        return "complex4";
    } else if (type->isVoidTy()) {
        return "void";
    } else {
        throw LCompilersException("LLVMModule::get_return_type(): Return type not supported");
    }
}

#ifdef HAVE_LFORTRAN_MLIR
MLIRModule::MLIRModule(std::unique_ptr<mlir::ModuleOp> m,
        std::unique_ptr<mlir::MLIRContext> ctx) {
    mlir_m = std::move(m);
    mlir_ctx = std::move(ctx);
    llvm_ctx = std::make_unique<llvm::LLVMContext>();
}

MLIRModule::~MLIRModule() {
    llvm_m.reset();
    llvm_ctx.reset();
};

std::string MLIRModule::mlir_str() {
    std::string mlir_str;
    llvm::raw_string_ostream raw_os(mlir_str);
    mlir_m->print(raw_os);
    return mlir_str;
}

std::string MLIRModule::llvm_str() {
    std::string mlir_str;
    llvm::raw_string_ostream raw_os(mlir_str);
    llvm_m->print(raw_os, nullptr);
    return mlir_str;
}

void MLIRModule::mlir_to_llvm(llvm::LLVMContext &ctx) {
    std::unique_ptr<llvm::Module> llvmModule = mlir::translateModuleToLLVMIR(
        *mlir_m, ctx);
    if (llvmModule) {
        llvm_m = std::move(llvmModule);
    } else {
        throw LCompilersException("Failed to generate LLVM IR");
    }
}
#endif

extern "C" {

float _lfortran_stan(float x);

}

LLVMEvaluator::LLVMEvaluator(const std::string &target)
    : LLVMEvaluator(resolve_target_only(target))
{
}

LLVMEvaluator::LLVMEvaluator(const CompilerOptions &compiler_options)
    : LLVMEvaluator(resolve_llvm_target_config(compiler_options))
{
}

LLVMEvaluator::LLVMEvaluator(LLVMTargetConfig target_config_)
    : target_config(std::move(target_config_))
{
    context = std::make_unique<llvm::LLVMContext>();
    TM = create_target_machine(target_config);

    // For some reason the JIT requires a different TargetMachine
    jit = cantFail(llvm::orc::KaleidoscopeJIT::Create(
        codegen_opt_level(target_config)));

    _lfortran_stan(0.5);
}

LLVMEvaluator::~LLVMEvaluator()
{
    jit.reset();
    context.reset();
}

#if !defined(__EMSCRIPTEN__) && (defined(__linux__) || defined(__APPLE__)) \
        && (defined(__x86_64__) || defined(__aarch64__))
bool LLVMEvaluator::interrupt_supported() { return true; }

LLVMEvaluator::CallStatus LLVMEvaluator::run_interruptible(
        void (*fn)(void *), void *context) {
    if (_lfortran_cell_interrupt_requested()) return CallStatus::interrupted;
    jmp_buf env;
    // longjmp returns here: with 1 from an interrupt, with 2 from a runtime
    // error. A local changed after setjmp would be indeterminate, so this
    // buffer is not written again. setjmp's value may only be tested.
    switch (setjmp(env)) {
        case 0:
            break;
        case 2:
            _lfortran_set_interrupt_env(nullptr);
            return CallStatus::failed;
        default:
            _lfortran_set_interrupt_env(nullptr);
            return CallStatus::interrupted;
    }
    _lfortran_set_interrupt_env(&env);
    fn(context);
    _lfortran_set_interrupt_env(nullptr);
    return CallStatus::completed;
}
#else
bool LLVMEvaluator::interrupt_supported() { return false; }

LLVMEvaluator::CallStatus LLVMEvaluator::run_interruptible(
        void (*fn)(void *), void *context) {
    fn(context);
    return CallStatus::completed;
}
#endif

void LLVMEvaluator::request_interrupt() {
    _lfortran_set_cell_interrupt(1);
}

void LLVMEvaluator::clear_interrupt() {
    _lfortran_set_cell_interrupt(0);
}

void LLVMEvaluator::configure_module(llvm::Module &module) const
{
#if LLVM_VERSION_MAJOR >= 21
    module.setTargetTriple(llvm::Triple(target_config.triple));
#else
    module.setTargetTriple(target_config.triple);
#endif
    module.setDataLayout(target_config.data_layout);
    target_config.apply_target_attributes(module);
}

std::unique_ptr<llvm::Module> LLVMEvaluator::parse_module(const std::string &source, const std::string &filename="")
{
    llvm::SMDiagnostic err;
    std::unique_ptr<llvm::Module> module;
    if (!filename.empty()) {
        module = llvm::parseAssemblyFile(filename, err, *context);
    } else {
        module = llvm::parseAssemblyString(source, err, *context);
    }
    if (!module) {
        err.print("", llvm::errs());
        throw LCompilersException("parse_module(): Invalid LLVM IR");
    }
    bool v = llvm::verifyModule(*module);
    if (v) {
        throw LCompilersException("parse_module(): module failed verification.");
    };
    configure_module(*module);
    return module;
}

std::unique_ptr<LLVMModule> LLVMEvaluator::parse_module2(const std::string &source, const std::string &filename="") {
    return std::make_unique<LLVMModule>(parse_module(source, filename));
}

namespace {
// The symbols that `m` uses and that the JIT resolves elsewhere: those it
// does not define, and those it defines that `jit_symbols` already assigns to
// an earlier module, since the JIT keeps the first definition of a name (a
// redefinition whose body is dropped, a weak or linkonce duplicate). Those
// that need no definition (intrinsics, extern_weak) are not included, nor
// are uses by constant expressions that nothing uses, which make no
// relocation.
std::vector<std::string> external_refs(llvm::Module &m,
        const std::map<std::string, size_t> &jit_symbols) {
    std::vector<std::string> refs;
    for (llvm::GlobalValue &gv : m.global_values()) {
        if (!gv.hasName() || gv.hasExternalWeakLinkage()) continue;
        if (!gv.isDeclaration() && (gv.hasLocalLinkage()
                || jit_symbols.count(gv.getName().str()) == 0)) {
            continue;
        }
        if (llvm::Function *fn = llvm::dyn_cast<llvm::Function>(&gv)) {
            if (fn->isIntrinsic()) continue;
        }
        gv.removeDeadConstantUsers();
        if (gv.use_empty()) continue;
        refs.push_back(gv.getName().str());
    }
    return refs;
}
}

void LLVMEvaluator::add_module(const std::string &source) {
    std::unique_ptr<llvm::Module> module = parse_module(source);
    // TODO: apply LLVM optimizations here
    // Uncomment the below code to print the module to stdout:
    /*
    std::cout << "---------------------------------------------" << std::endl;
    std::cout << "LLVM Module IR:" << std::endl;
    std::cout << module_to_string(*module);
    std::cout << "---------------------------------------------" << std::endl;
    */
    add_module(std::move(module));
}

void LLVMEvaluator::add_module(std::unique_ptr<llvm::Module> mod) {
    // These are already set in parse_module(), but we set it here again for
    // cases when the Module was constructed directly, not via parse_module().
    configure_module(*mod);
    mod->setDataLayout(jit->getDataLayout());
    JITModule jm;
    jm.refs = external_refs(*mod, jit_symbols);
    jm.linkable = jm.refs.empty();
    std::vector<std::string> defined;
    for (llvm::GlobalValue &gv : mod->global_values()) {
        if (!gv.isDeclaration() && gv.hasName() && !gv.hasLocalLinkage()
                && !gv.hasAvailableExternallyLinkage()) {
            defined.push_back(gv.getName().str());
        }
    }
    llvm::Error err = jit->addModule(std::move(mod), context);
    if (err) {
        llvm::SmallVector<char, 128> buf;
        llvm::raw_svector_ostream dest(buf);
        llvm::logAllUnhandledErrors(std::move(err), dest, "");
        std::string msg = std::string(dest.str().data(), dest.str().size());
        if (msg[msg.size()-1] == '\n') msg = msg.substr(0, msg.size()-1);
        throw LCompilersException("addModule() returned an error: " + msg);
    }
    jit_modules.push_back(jm);
    for (const std::string &name : defined) {
        jit_symbols.emplace(name, jit_modules.size() - 1);
    }
}

void LLVMEvaluator::add_module(std::unique_ptr<LLVMModule> m) {
    add_module(std::move(m->m_m));
}

bool LLVMEvaluator::is_process_symbol(const std::string &name) {
    // Only called for symbols that no module of the JIT defines, so the
    // lookup goes to the host process and links nothing.
    if (process_symbols.count(name) > 0) return true;
#if LLVM_VERSION_MAJOR < 8
    llvm::JITSymbol s = jit->findSymbol(name);
    if (s) {
        process_symbols.insert(name);
        return true;
    }
    llvm::Error err = s.takeError();
    if (!err) return false;
#else
#if LLVM_VERSION_MAJOR < 17
    llvm::Expected<llvm::JITEvaluatedSymbol>
#else
    llvm::Expected<llvm::orc::ExecutorSymbolDef>
#endif
        s = jit->lookup(name);
    if (s) {
        process_symbols.insert(name);
        return true;
    }
    bool not_found = false;
    llvm::Error err = llvm::handleErrors(s.takeError(),
        [&](llvm::orc::SymbolsNotFound &) { not_found = true; });
    if (not_found && !err) return false;
#endif
    llvm::SmallVector<char, 128> buf;
    llvm::raw_svector_ostream dest(buf);
    llvm::logAllUnhandledErrors(std::move(err), dest, "");
    std::string msg = std::string(dest.str().data(), dest.str().size());
    if (!msg.empty() && msg[msg.size()-1] == '\n') {
        msg = msg.substr(0, msg.size()-1);
    }
    throw LCompilersException("lookup() failed to find the symbol '"
        + name + "', error: " + msg);
}

std::vector<std::string> LLVMEvaluator::undefined_symbols(LLVMModule &m) {
    std::vector<std::string> undefined;
    std::set<std::string> seen;
    std::vector<size_t> visited;
    std::deque<std::string> names;
    for (const std::string &name : external_refs(*m.m_m, jit_symbols)) {
        names.push_back(name);
    }
    // A name that `m` defines first resolves to `m`, added to the JIT next.
    for (llvm::GlobalValue &gv : m.m_m->global_values()) {
        if (!gv.isDeclaration() && gv.hasName() && !gv.hasLocalLinkage()
                && !gv.hasAvailableExternallyLinkage()
                && jit_symbols.count(gv.getName().str()) == 0) {
            seen.insert(gv.getName().str());
        }
    }
    while (!names.empty()) {
        std::string name = names.front();
        names.pop_front();
        if (!seen.insert(name).second) continue;
        auto it = jit_symbols.find(name);
        if (it != jit_symbols.end()) {
            JITModule &jm = jit_modules[it->second];
            if (!jm.linkable) {
                visited.push_back(it->second);
                names.insert(names.end(), jm.refs.begin(), jm.refs.end());
            }
        } else if (!is_process_symbol(name)) {
            undefined.push_back(name);
        }
    }
    if (undefined.empty()) {
        for (size_t i : visited) jit_modules[i].linkable = true;
    }
    return undefined;
}

intptr_t LLVMEvaluator::get_symbol_address(const std::string &name) {
#if LLVM_VERSION_MAJOR < 8
    // LLVM 7: Use findSymbol which returns JITSymbol
    llvm::JITSymbol s = jit->findSymbol(name);
    if (!s) {
        throw LCompilersException("findSymbol() failed to find the symbol '" + name + "'");
    }
    auto addr = s.getAddress();
    if (!addr) {
        llvm::Error e = addr.takeError();
        llvm::SmallVector<char, 128> buf;
        llvm::raw_svector_ostream dest(buf);
        llvm::logAllUnhandledErrors(std::move(e), dest, "");
        std::string msg = std::string(dest.str().data(), dest.str().size());
        if (msg[msg.size()-1] == '\n') msg = msg.substr(0, msg.size()-1);
        throw LCompilersException("getAddress() failed for symbol '"
            + name + "', error: " + msg);
    }
    return (intptr_t)addr.get();
#else
#if LLVM_VERSION_MAJOR < 17
    llvm::Expected<llvm::JITEvaluatedSymbol>
#else
    llvm::Expected<llvm::orc::ExecutorSymbolDef>
#endif
        s = jit->lookup(name);
    if (!s) {
        llvm::Error e = s.takeError();
        llvm::SmallVector<char, 128> buf;
        llvm::raw_svector_ostream dest(buf);
        llvm::logAllUnhandledErrors(std::move(e), dest, "");
        std::string msg = std::string(dest.str().data(), dest.str().size());
        if (msg[msg.size()-1] == '\n') msg = msg.substr(0, msg.size()-1);
        throw LCompilersException("lookup() failed to find the symbol '"
            + name + "', error: " + msg);
    }
#if LLVM_VERSION_MAJOR < 17
    llvm::Expected<uint64_t> addr0 = s->getAddress();
#else
    llvm::Expected<uint64_t> addr0 = s->getAddress().getValue();
#endif
    if (!addr0) {
        llvm::Error e = addr0.takeError();
        llvm::SmallVector<char, 128> buf;
        llvm::raw_svector_ostream dest(buf);
        llvm::logAllUnhandledErrors(std::move(e), dest, "");
        std::string msg = std::string(dest.str().data(), dest.str().size());
        if (msg[msg.size()-1] == '\n') msg = msg.substr(0, msg.size()-1);
        throw LCompilersException("JITSymbol::getAddress() returned an error: " + msg);
    }
    return (intptr_t)cantFail(std::move(addr0));
#endif
}

void write_file(const std::string &filename, const std::string &contents)
{
    std::ofstream out;
    out.open(filename);
    out << contents << std::endl;
}

std::string LLVMEvaluator::get_asm(llvm::Module &m)
{
    configure_module(m);
    llvm::legacy::PassManager pass;
#if LLVM_VERSION_MAJOR < 10
    llvm::LLVMTargetMachine::CodeGenFileType ft = llvm::LLVMTargetMachine::CGFT_AssemblyFile;
#elif LLVM_VERSION_MAJOR < 18
    llvm::CodeGenFileType ft = llvm::CGFT_AssemblyFile;
#else
    llvm::CodeGenFileType ft = llvm::CodeGenFileType::AssemblyFile;
#endif
    llvm::SmallVector<char, 128> buf;
    llvm::raw_svector_ostream dest(buf);
    if (TM->addPassesToEmitFile(pass, dest, nullptr, ft)) {
        throw std::runtime_error("TargetMachine can't emit a file of this type");
    }
    pass.run(m);
    return std::string(dest.str().data(), dest.str().size());
}

void LLVMEvaluator::save_asm_file(llvm::Module &m, const std::string &filename)
{
    write_file(filename, get_asm(m));
}

void LLVMEvaluator::save_object_file(llvm::Module &m, const std::string &filename) {
    configure_module(m);

    llvm::legacy::PassManager pass;
#if LLVM_VERSION_MAJOR < 10
    llvm::LLVMTargetMachine::CodeGenFileType ft = llvm::LLVMTargetMachine::CGFT_ObjectFile;
#elif LLVM_VERSION_MAJOR < 18
    llvm::CodeGenFileType ft = llvm::CGFT_ObjectFile;
#else
    llvm::CodeGenFileType ft = llvm::CodeGenFileType::ObjectFile;
#endif
    std::error_code EC;
    llvm::raw_fd_ostream dest(filename, EC, llvm::sys::fs::OF_None);
    if (EC) {
        throw std::runtime_error("raw_fd_ostream failed");
    }
    if (TM->addPassesToEmitFile(pass, dest, nullptr, ft)) {
        throw std::runtime_error("TargetMachine can't emit a file of this type");
    }
    pass.run(m);
    dest.flush();
}

void LLVMEvaluator::create_empty_object_file(const std::string &filename) {
    std::string source;
    std::unique_ptr<llvm::Module> module = parse_module(source);
    save_object_file(*module, filename);
}

void LLVMEvaluator::create_asr_object_file(const std::string &filename,
        const std::string &payload,
        const ASRObjectEmbedConfig &embed_config) {
    auto module = std::make_unique<llvm::Module>(embed_config.module_name, *context);
    const llvm::Triple triple(TM->getTargetTriple());
    const std::string *section_name = &embed_config.elf_section_name;
    if (triple.isOSBinFormatMachO()) {
        section_name = &embed_config.macho_section_name;
    } else if (triple.isOSBinFormatCOFF()) {
        section_name = &embed_config.coff_section_name;
    }

    llvm::Type *i8_ty = llvm::Type::getInt8Ty(*context);
    llvm::ArrayType *payload_ty = llvm::ArrayType::get(i8_ty, payload.size());
    llvm::Constant *payload_init = llvm::ConstantDataArray::getString(
        *context, llvm::StringRef(payload.data(), payload.size()), false);
    auto *payload_gv = new llvm::GlobalVariable(
        *module, payload_ty, true, llvm::GlobalValue::InternalLinkage,
        payload_init, embed_config.payload_symbol_name);
    payload_gv->setSection(*section_name);
#if LLVM_VERSION_MAJOR >= 10
    payload_gv->setAlignment(llvm::Align(1));
#else
    payload_gv->setAlignment(1);
#endif
    llvm::appendToCompilerUsed(*module, {payload_gv});

    // Emit an undefined reference to a descriptive guard symbol while defining
    // zero global symbols. Passing this stub object directly to an external
    // linker (gcc/clang/ld) fails with the guard name explaining how to link,
    // while mixed native+ASR static archives never extract stub members into
    // native-only links.
    auto *guard_decl = new llvm::GlobalVariable(
        *module, i8_ty, true, llvm::GlobalValue::ExternalLinkage, nullptr,
        embed_config.guard_symbol_name);
    llvm::Type *i8_ptr_ty = llvm::PointerType::getUnqual(i8_ty);
    auto *guard_ref = new llvm::GlobalVariable(
        *module, i8_ptr_ty, true, llvm::GlobalValue::InternalLinkage,
        guard_decl, embed_config.guard_ref_name);
    llvm::appendToUsed(*module, {payload_gv, guard_ref});

    save_object_file(*module, filename);
}

#if LLVM_VERSION_MAJOR >= 13
// Some x86 CPUs with AVX-512, such as AMD Zen 4 and Zen 5, prefer 512-bit
// vectors. The loop vectorizer gains from them in loops over long arrays. The
// SLP vectorizer, however, then packs two independent groups of four doubles
// of straight-line code into one 512-bit vector: values move between the two
// halves on the dependence chain, and a 512-bit load of two halves that were
// just stored as 256-bit vectors cannot be forwarded from the stores. While
// an object of this class exists, the SLP vectorizer uses at most 256-bit
// vectors on such targets, as it does on the x86 CPUs that prefer 256-bit
// vectors. LLVM has no per-pass setting for this, only a command line option,
// which the destructor resets.
class SLPVectorWidthLimit {
public:
    SLPVectorWidthLimit(llvm::Module &m, llvm::TargetMachine &tm) {
        if (!tm.getTargetTriple().isX86()) return;
        llvm::Function *definition = nullptr;
        for (llvm::Function &f : m) {
            if (!f.isDeclaration()) {
                definition = &f;
                break;
            }
        }
        if (!definition) return;
        llvm::TypeSize width = tm.getTargetTransformInfo(*definition)
            .getRegisterBitWidth(
                llvm::TargetTransformInfo::RGK_FixedWidthVector);
        if (width.getKnownMinValue() <= 256) return;
        auto &options = llvm::cl::getRegisteredOptions();
        auto it = options.find("slp-max-reg-size");
        if (it != options.end() && it->second->getNumOccurrences() == 0) {
            option = it->second;
            option->addOccurrence(0, "slp-max-reg-size", "256");
        }
    }
    ~SLPVectorWidthLimit() {
        if (option) option->reset();
    }
private:
    llvm::cl::Option *option = nullptr;
};
#endif

#if LLVM_VERSION_MAJOR >= 17
// Raise SimpleLoopUnswitch's cost threshold and the locally-hot (loop-nested)
// callsite inlining threshold during optimization without inflating cold or
// top-level callsite inlining. LLVM has no per-pass settings for these in
// PassBuilder, only command line options, which the destructor resets.
class LoopUnswitchThresholdGuard {
public:
    LoopUnswitchThresholdGuard() {
        auto &options = llvm::cl::getRegisteredOptions();
        auto set_opt = [&](const char *name, const char *val,
                           llvm::cl::Option *&slot) {
            auto it = options.find(name);
            if (it != options.end() && it->second->getNumOccurrences() == 0) {
                slot = it->second;
                slot->addOccurrence(0, name, val);
            }
        };
        set_opt("unswitch-threshold", "200", unswitch_option);
        set_opt("locally-hot-callsite-threshold", "800", hot_inline_option);
    }
    ~LoopUnswitchThresholdGuard() {
        if (unswitch_option) unswitch_option->reset();
        if (hot_inline_option) hot_inline_option->reset();
    }
private:
    llvm::cl::Option *unswitch_option = nullptr;
    llvm::cl::Option *hot_inline_option = nullptr;
};
#endif

#if LLVM_VERSION_MAJOR < 9
// IndVarSimplify in LLVM 7 and 8 can mark the increment of a loop counter
// that starts at -1 (a DO loop starting at 0) as `nuw`. Unrolling an inner
// loop by the upper bound of its trip count then trusts that flag, assumes at
// least two iterations and drops the first exit test, so a one-trip loop runs
// twice. LLVM 9 fixed this. X86 enables upper-bound unrolling for CPUs with a
// loop buffer, so the miscompile depends on the host CPU under `--fast`.
static void disable_upper_bound_unrolling() {
    llvm::StringMap<llvm::cl::Option*> &options
        = llvm::cl::getRegisteredOptions();
    auto option = options.find("unroll-max-upperbound");
    // The option may occur only once per process; opt() runs for every file
    // and REPL cell.
    if (option != options.end() && option->second->getNumOccurrences() == 0) {
        option->second->addOccurrence(0, "unroll-max-upperbound", "0");
    }
}
#endif

#if LLVM_VERSION_MAJOR >= 21 && defined(__linux__) && defined(__GLIBC__)
template <typename TargetMachineT>
static const llvm::MCSubtargetInfo *get_mc_subtarget_info(
        const TargetMachineT &tm) {
    const auto &sti = tm.getMCSubtargetInfo();
    if constexpr (std::is_pointer_v<std::decay_t<decltype(sti)>>) {
        return sti;
    } else {
        return &sti;
    }
}
#endif

#if LLVM_VERSION_MAJOR >= 17 && LLVM_VERSION_MAJOR < 22
template <typename T>
auto add_glibc_libmvec_impl(T &tlii, const llvm::Triple &triple, int)
    -> decltype(tlii.addVectorizableFunctionsFromVecLib(T::LIBMVEC, triple)) {
    tlii.addVectorizableFunctionsFromVecLib(T::LIBMVEC, triple);
}

template <typename T>
auto add_glibc_libmvec_impl(T &tlii, const llvm::Triple &triple, long)
    -> decltype(tlii.addVectorizableFunctionsFromVecLib(T::LIBMVEC_X86, triple)) {
    if (triple.isX86()) {
        tlii.addVectorizableFunctionsFromVecLib(T::LIBMVEC_X86, triple);
    }
}
#endif

#if LLVM_VERSION_MAJOR >= 17 && defined(__linux__) && defined(__GLIBC__)
static void add_glibc_libmvec(llvm::TargetLibraryInfoImpl &tlii,
        const llvm::Triple &triple) {
#if LLVM_VERSION_MAJOR >= 19 && \
    (__GLIBC__ < 2 || (__GLIBC__ == 2 && __GLIBC_MINOR__ < 35))
    // LLVM 19+ maps tan to libmvec on x86, but glibc only added the libmvec
    // tan variants in 2.35. Programs are linked against the glibc LFortran is
    // built with (e.g. the 2.28 sysroot of conda), so with an older glibc the
    // x86 entries LLVM uses are registered without tan.
    if (triple.isX86()) {
        auto desc = [](const char *scalar, const char *vector, unsigned vf,
                const char *vabi) -> llvm::VecDesc {
#if LLVM_VERSION_MAJOR >= 21
            return {scalar, vector, llvm::ElementCount::getFixed(vf), false,
                vabi, std::nullopt};
#else
            return {scalar, vector, llvm::ElementCount::getFixed(vf), false,
                vabi};
#endif
        };
        static const llvm::VecDesc glibc_2_22_libmvec_x86[] = {
            desc("sin", "_ZGVbN2v_sin", 2, "_ZGV_LLVM_N2v"),
            desc("sin", "_ZGVdN4v_sin", 4, "_ZGV_LLVM_N4v"),
            desc("sinf", "_ZGVbN4v_sinf", 4, "_ZGV_LLVM_N4v"),
            desc("sinf", "_ZGVdN8v_sinf", 8, "_ZGV_LLVM_N8v"),
            desc("llvm.sin.f64", "_ZGVbN2v_sin", 2, "_ZGV_LLVM_N2v"),
            desc("llvm.sin.f64", "_ZGVdN4v_sin", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.sin.f32", "_ZGVbN4v_sinf", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.sin.f32", "_ZGVdN8v_sinf", 8, "_ZGV_LLVM_N8v"),
            desc("cos", "_ZGVbN2v_cos", 2, "_ZGV_LLVM_N2v"),
            desc("cos", "_ZGVdN4v_cos", 4, "_ZGV_LLVM_N4v"),
            desc("cosf", "_ZGVbN4v_cosf", 4, "_ZGV_LLVM_N4v"),
            desc("cosf", "_ZGVdN8v_cosf", 8, "_ZGV_LLVM_N8v"),
            desc("llvm.cos.f64", "_ZGVbN2v_cos", 2, "_ZGV_LLVM_N2v"),
            desc("llvm.cos.f64", "_ZGVdN4v_cos", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.cos.f32", "_ZGVbN4v_cosf", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.cos.f32", "_ZGVdN8v_cosf", 8, "_ZGV_LLVM_N8v"),
            desc("pow", "_ZGVbN2vv_pow", 2, "_ZGV_LLVM_N2vv"),
            desc("pow", "_ZGVdN4vv_pow", 4, "_ZGV_LLVM_N4vv"),
            desc("powf", "_ZGVbN4vv_powf", 4, "_ZGV_LLVM_N4vv"),
            desc("powf", "_ZGVdN8vv_powf", 8, "_ZGV_LLVM_N8vv"),
            desc("llvm.pow.f64", "_ZGVbN2vv_pow", 2, "_ZGV_LLVM_N2vv"),
            desc("llvm.pow.f64", "_ZGVdN4vv_pow", 4, "_ZGV_LLVM_N4vv"),
            desc("llvm.pow.f32", "_ZGVbN4vv_powf", 4, "_ZGV_LLVM_N4vv"),
            desc("llvm.pow.f32", "_ZGVdN8vv_powf", 8, "_ZGV_LLVM_N8vv"),
            desc("exp", "_ZGVbN2v_exp", 2, "_ZGV_LLVM_N2v"),
            desc("exp", "_ZGVdN4v_exp", 4, "_ZGV_LLVM_N4v"),
            desc("expf", "_ZGVbN4v_expf", 4, "_ZGV_LLVM_N4v"),
            desc("expf", "_ZGVdN8v_expf", 8, "_ZGV_LLVM_N8v"),
            desc("llvm.exp.f64", "_ZGVbN2v_exp", 2, "_ZGV_LLVM_N2v"),
            desc("llvm.exp.f64", "_ZGVdN4v_exp", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.exp.f32", "_ZGVbN4v_expf", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.exp.f32", "_ZGVdN8v_expf", 8, "_ZGV_LLVM_N8v"),
            desc("log", "_ZGVbN2v_log", 2, "_ZGV_LLVM_N2v"),
            desc("log", "_ZGVdN4v_log", 4, "_ZGV_LLVM_N4v"),
            desc("logf", "_ZGVbN4v_logf", 4, "_ZGV_LLVM_N4v"),
            desc("logf", "_ZGVdN8v_logf", 8, "_ZGV_LLVM_N8v"),
            desc("llvm.log.f64", "_ZGVbN2v_log", 2, "_ZGV_LLVM_N2v"),
            desc("llvm.log.f64", "_ZGVdN4v_log", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.log.f32", "_ZGVbN4v_logf", 4, "_ZGV_LLVM_N4v"),
            desc("llvm.log.f32", "_ZGVdN8v_logf", 8, "_ZGV_LLVM_N8v"),
        };
        tlii.addVectorizableFunctions(glibc_2_22_libmvec_x86);
        return;
    }
#endif
#if LLVM_VERSION_MAJOR >= 22
    tlii.addVectorizableFunctionsFromVecLib(
        llvm::VectorLibrary::LIBMVEC, triple);
#else
    add_glibc_libmvec_impl(tlii, triple, 0);
#endif
}
#endif

#if LLVM_VERSION_MAJOR >= 17
struct NarrowComparisonsPass : public llvm::PassInfoMixin<NarrowComparisonsPass> {
    llvm::PreservedAnalyses run(llvm::Function &f, llvm::FunctionAnalysisManager &am) {
        return narrow_widened_comparisons(f, am.getResult<llvm::LoopAnalysis>(f),
            am.getResult<llvm::ScalarEvolutionAnalysis>(f))
            ? llvm::PreservedAnalyses::none() : llvm::PreservedAnalyses::all();
    }
};
#endif

#if LLVM_VERSION_MAJOR >= 17
struct ShortVectorLoadsPass : public llvm::PassInfoMixin<ShortVectorLoadsPass> {
    llvm::PreservedAnalyses run(llvm::Function &f, llvm::FunctionAnalysisManager &am) {
        return protect_short_vector_loads(f, am.getResult<llvm::LoopAnalysis>(f))
            ? llvm::PreservedAnalyses::none() : llvm::PreservedAnalyses::all();
    }
};
#endif

#if LLVM_VERSION_MAJOR >= 21
struct ExtremumIntrinsicsPass : public llvm::PassInfoMixin<ExtremumIntrinsicsPass> {
    llvm::PreservedAnalyses run(llvm::Function &f, llvm::FunctionAnalysisManager &am) {
        return use_extremum_intrinsics(am.getResult<llvm::LoopAnalysis>(f))
            ? llvm::PreservedAnalyses::none() : llvm::PreservedAnalyses::all();
    }
};
#endif

#if LLVM_VERSION_MAJOR < 17
// Before LLVM 17, the loop vectorizer takes `select(c, a op b, phi)` with a
// fast `op` for a conditional sum or product even if `a op b` does not use the
// phi. A loop that keeps the last value, such as `if (c) x = a - b`, then
// returns the sum of the partial results. The vectorizer requires all
// fast-math flags for this pattern, so it is enough to drop one of them.
struct ConditionalLastValuePass : public llvm::FunctionPass {
    static char ID;
    ConditionalLastValuePass() : llvm::FunctionPass(ID) {}

    void getAnalysisUsage(llvm::AnalysisUsage &usage) const override {
        // Losing the alias analysis would cost the vectorizer other loops
        usage.setPreservesAll();
    }

    bool runOnFunction(llvm::Function &f) override {
        bool changed = false;
        for (llvm::Instruction &inst : llvm::instructions(f)) {
            llvm::SelectInst *select = llvm::dyn_cast<llvm::SelectInst>(&inst);
            if (!select) continue;
            llvm::Value *previous = select->getFalseValue();
            llvm::Value *value = select->getTrueValue();
            if (!llvm::isa<llvm::PHINode>(previous)) std::swap(previous, value);
            llvm::BinaryOperator *op = llvm::dyn_cast<llvm::BinaryOperator>(value);
            if (!llvm::isa<llvm::PHINode>(previous) || !op
                    || !llvm::isa<llvm::FPMathOperator>(op) || !op->isFast()
                    || op->getOperand(0) == previous
                    || op->getOperand(1) == previous) {
                continue;
            }
            op->setHasAllowReassoc(false);
            changed = true;
        }
        return changed;
    }
};

char ConditionalLastValuePass::ID = 0;

// Adds this pass in front of the loop vectorizer. LLVM 16 has no extension
// points in its PassManagerBuilder any more, so this does not use them.
struct ConditionalLastValuePassAdder : public llvm::legacy::PassManagerBase {
    llvm::legacy::PassManagerBase &pm;
    ConditionalLastValuePassAdder(llvm::legacy::PassManagerBase &pm_) : pm(pm_) {}

    void add(llvm::Pass *pass) override {
        if (pass->getPassName() == "Loop Vectorization") {
            pm.add(new ConditionalLastValuePass());
        }
        pm.add(pass);
    }
};
#endif

// Check whether an aggregate (struct or fixed-size array) static alloca in the
// entry block has only non-escaping, constant-offset uses. Loops that write a
// local array or derived-type component (e.g. `a%v = 1.0`) block early SROA
// with variable-index GEPs; once loop unrolling or vectorization turns those
// accesses into constant offsets, a late SROA pass can promote the alloca and
// eliminate dead struct copies (`llvm.memcpy`).
bool is_promotable_aggregate_alloca(const llvm::AllocaInst &ai) {
    if (!ai.isStaticAlloca() || !ai.getAllocatedType()->isAggregateType()
            || ai.use_empty()) {
        return false;
    }
    llvm::SmallVector<const llvm::Value *, 16> worklist;
    llvm::SmallPtrSet<const llvm::Value *, 16> visited;
    worklist.push_back(&ai);
    visited.insert(&ai);
    while (!worklist.empty()) {
        const llvm::Value *cur = worklist.pop_back_val();
        for (const llvm::Use &u : cur->uses()) {
            const llvm::User *user = u.getUser();
            if (llvm::isa<llvm::BitCastInst>(user)
                    || llvm::isa<llvm::AddrSpaceCastInst>(user)) {
                if (visited.insert(user).second) {
                    worklist.push_back(user);
                }
            } else if (const auto *gep = llvm::dyn_cast<llvm::GetElementPtrInst>(user)) {
                if (u.getOperandNo() != 0 || !gep->hasAllConstantIndices()) {
                    return false;
                }
                if (visited.insert(gep).second) {
                    worklist.push_back(gep);
                }
            } else if (const auto *li = llvm::dyn_cast<llvm::LoadInst>(user)) {
                if (li->isVolatile()) {
                    return false;
                }
            } else if (const auto *si = llvm::dyn_cast<llvm::StoreInst>(user)) {
                if (si->isVolatile()
                        || u.getOperandNo() != llvm::StoreInst::getPointerOperandIndex()) {
                    return false;
                }
            } else if (const auto *mi = llvm::dyn_cast<llvm::MemIntrinsic>(user)) {
                if (mi->isVolatile() || !llvm::isa<llvm::ConstantInt>(mi->getLength())) {
                    return false;
                }
                if (llvm::isa<llvm::MemTransferInst>(mi)) {
                    if (u.getOperandNo() != 0 && u.getOperandNo() != 1) {
                        return false;
                    }
                } else if (llvm::isa<llvm::MemSetInst>(mi)) {
                    if (u.getOperandNo() != 0) {
                        return false;
                    }
                } else {
                    return false;
                }
            } else if (const auto *ii = llvm::dyn_cast<llvm::IntrinsicInst>(user)) {
                llvm::Intrinsic::ID id = ii->getIntrinsicID();
                if (id != llvm::Intrinsic::lifetime_start
                        && id != llvm::Intrinsic::lifetime_end) {
                    return false;
                }
            } else {
                return false;
            }
        }
    }
    return true;
}

bool has_late_sroa_candidate(const llvm::Function &f) {
    if (f.isDeclaration() || f.empty()) {
        return false;
    }
    for (const llvm::Instruction &inst : f.getEntryBlock()) {
        if (const auto *ai = llvm::dyn_cast<llvm::AllocaInst>(&inst)) {
            if (is_promotable_aggregate_alloca(*ai)) {
                return true;
            }
        }
    }
    return false;
}

void LLVMEvaluator::opt(llvm::Module &m) {
    configure_module(m);
    // Direct callers of opt() on a default evaluator (O0) request full O3
    // optimization; compilation pipelines skip calling opt() at O0.
    OptLevel level = target_config.opt_level == OptLevel::O0
        ? OptLevel::O3 : target_config.opt_level;
#if LLVM_VERSION_MAJOR >= 13
    SLPVectorWidthLimit slp_vector_width_limit(m, *TM);
#endif

#if LLVM_VERSION_MAJOR >= 17
    std::optional<LoopUnswitchThresholdGuard> unswitch_threshold_guard;
    if (level == OptLevel::O3) {
        unswitch_threshold_guard.emplace();
    }
    llvm::LoopAnalysisManager LAM;
    llvm::FunctionAnalysisManager FAM;
    llvm::CGSCCAnalysisManager CGAM;
    llvm::ModuleAnalysisManager MAM;
    // Set loop/SLP tuning options explicitly for parity with the legacy
    // PassManagerBuilder pipeline below (LLVM 17+ defaults LoopUnrolling and
    // LoopVectorization to true and SLPVectorization to false).
    llvm::PipelineTuningOptions PTO;
    PTO.LoopUnrolling = (level != OptLevel::O1);
    PTO.LoopVectorization = (level == OptLevel::O2 || level == OptLevel::O3);
    PTO.SLPVectorization = (level != OptLevel::O1);
    llvm::PassBuilder PB = llvm::PassBuilder(TM.get(), PTO);
#if defined(__linux__) && defined(__GLIBC__)
    const llvm::Triple &triple = TM->getTargetTriple();
    // libmvec is less accurate than libm (up to 4 ulp), so it is only used
    // where fast-math allows results to change.
    if (target_config.fast_math && triple.isOSLinux()
            && triple.isGNUEnvironment()) {
        bool use_libmvec = true;
        if (is_host_target(triple)) {
            // Ensure libmvec symbols are resolvable by OrcJIT (e.g. REPL or
            // JIT execution) and confirm libmvec.so.1 exists on this host
            // (AArch64 glibc < 2.38 does not ship libmvec). In AOT mode the
            // linker pulls libmvec.so.1 in via glibc's libm.so script.
            static const bool libmvec_available =
                !llvm::sys::DynamicLibrary::LoadLibraryPermanently(
                    "libmvec.so.1");
            use_libmvec = libmvec_available;
        }
        if (use_libmvec) {
            llvm::TargetLibraryInfoImpl TLII(triple);
            add_glibc_libmvec(TLII, triple);
#if LLVM_VERSION_MAJOR >= 21
            if (triple.isX86()
                    && get_mc_subtarget_info(*TM)->checkFeatures("+avx512f")) {
                // LLVM's LIBMVEC preset covers SSE2/AVX2 widths; register the
                // glibc 2.22+ AVX-512 entries explicitly for 512-bit loops.
                static const llvm::VecDesc avx512_libmvec[] = {
                    {"exp", "_ZGVeN8v_exp", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"llvm.exp.f64", "_ZGVeN8v_exp", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"expf", "_ZGVeN16v_expf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"llvm.exp.f32", "_ZGVeN16v_expf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"log", "_ZGVeN8v_log", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"llvm.log.f64", "_ZGVeN8v_log", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"logf", "_ZGVeN16v_logf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"llvm.log.f32", "_ZGVeN16v_logf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"sin", "_ZGVeN8v_sin", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"llvm.sin.f64", "_ZGVeN8v_sin", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"sinf", "_ZGVeN16v_sinf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"llvm.sin.f32", "_ZGVeN16v_sinf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"cos", "_ZGVeN8v_cos", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"llvm.cos.f64", "_ZGVeN8v_cos", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8v", std::nullopt},
                    {"cosf", "_ZGVeN16v_cosf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"llvm.cos.f32", "_ZGVeN16v_cosf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16v", std::nullopt},
                    {"pow", "_ZGVeN8vv_pow", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8vv", std::nullopt},
                    {"llvm.pow.f64", "_ZGVeN8vv_pow", llvm::ElementCount::getFixed(8), false, "_ZGV_LLVM_N8vv", std::nullopt},
                    {"powf", "_ZGVeN16vv_powf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16vv", std::nullopt},
                    {"llvm.pow.f32", "_ZGVeN16vv_powf", llvm::ElementCount::getFixed(16), false, "_ZGV_LLVM_N16vv", std::nullopt},
                };
                TLII.addVectorizableFunctions(avx512_libmvec);
            }
#endif
            FAM.registerPass([TLII = std::move(TLII)] {
                return llvm::TargetLibraryAnalysis(TLII);
            });
        }
    }
#endif
    PB.registerModuleAnalyses(MAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerLoopAnalyses(LAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
    llvm::OptimizationLevel llvm_opt_level = llvm::OptimizationLevel::O3;
    switch (level) {
        case OptLevel::O1: llvm_opt_level = llvm::OptimizationLevel::O1; break;
        case OptLevel::O2: llvm_opt_level = llvm::OptimizationLevel::O2; break;
        case OptLevel::O3: llvm_opt_level = llvm::OptimizationLevel::O3; break;
        case OptLevel::Os:
#if LLVM_VERSION_MAJOR >= 23
            // LLVM 23 removed OptimizationLevel::Os; optimize for size with
            // the O2 pipeline and the optsize attribute, like Clang does.
            llvm_opt_level = llvm::OptimizationLevel::O2;
            for (llvm::Function &f : m) {
                if (!f.isDeclaration()) {
                    f.addFnAttr(llvm::Attribute::OptimizeForSize);
                }
            }
#else
            llvm_opt_level = llvm::OptimizationLevel::Os;
#endif
            break;
        case OptLevel::O0: llvm_opt_level = llvm::OptimizationLevel::O3; break;
    }
    PB.registerVectorizerStartEPCallback([](llvm::FunctionPassManager &FPM,
            llvm::OptimizationLevel) {
        FPM.addPass(NarrowComparisonsPass());
#if LLVM_VERSION_MAJOR >= 21
        FPM.addPass(ExtremumIntrinsicsPass());
#endif
    });
    if (TM->getTargetTriple().isX86()) {
        PB.registerVectorizerStartEPCallback([](llvm::FunctionPassManager &FPM,
                llvm::OptimizationLevel) {
            FPM.addPass(ShortVectorLoadsPass());
        });
    }
    register_execution_scope_passes(PB);
    llvm::ModulePassManager MPM = PB.buildPerModuleDefaultPipeline(llvm_opt_level);
    if (level == OptLevel::O3) {
        // Late simplifications expose invariant conditions guarding descriptor loads.
        llvm::LoopPassManager LPM;
        LPM.addPass(llvm::SimpleLoopUnswitchPass(/*NonTrivial=*/true));
        LPM.addPass(llvm::LICMPass(llvm::LICMOptions()));
        MPM.addPass(llvm::createModuleToFunctionPassAdaptor(
            llvm::createFunctionToLoopPassAdaptor(std::move(LPM), /*UseMemorySSA=*/true)));
    }
    MPM.run(m, MAM);

#else
#if LLVM_VERSION_MAJOR < 9
    disable_upper_bound_unrolling();
#endif
    llvm::legacy::PassManager mpm;
    mpm.add(new llvm::TargetLibraryInfoWrapperPass(TM->getTargetTriple()));
    mpm.add(llvm::createTargetTransformInfoWrapperPass(TM->getTargetIRAnalysis()));
    llvm::legacy::FunctionPassManager fpm(&m);
    fpm.add(llvm::createTargetTransformInfoWrapperPass(TM->getTargetIRAnalysis()));
    int optLevel = 3;
    int sizeLevel = 0;
    bool disableUnroll = false;
    bool loopVectorize = true;
    bool slpVectorize = true;
    switch (level) {
        case OptLevel::O1:
            optLevel = 1;
            sizeLevel = 0;
            disableUnroll = true;
            loopVectorize = false;
            slpVectorize = false;
            break;
        case OptLevel::O2:
            optLevel = 2;
            sizeLevel = 0;
            break;
        case OptLevel::Os:
            optLevel = 2;
            sizeLevel = 1;
            loopVectorize = false;
            break;
        case OptLevel::O3:
        case OptLevel::O0:
            optLevel = 3;
            sizeLevel = 0;
            break;
    }
    llvm::PassManagerBuilder builder;
    builder.OptLevel = optLevel;
    builder.SizeLevel = sizeLevel;
    builder.Inliner = llvm::createFunctionInliningPass(optLevel, sizeLevel,
        false);
    builder.DisableUnrollLoops = disableUnroll;
    builder.LoopVectorize = loopVectorize;
    builder.SLPVectorize = slpVectorize;
    builder.populateFunctionPassManager(fpm);
    ConditionalLastValuePassAdder adder(mpm);
    builder.populateModulePassManager(adder);
    fpm.doInitialization();
    for (llvm::Function &func : m) {
        fpm.run(func);
    }
    fpm.doFinalization();
    mpm.add(llvm::createVerifierPass());
    mpm.run(m);
#endif
    // Run late SROA/GVN/InstCombine/SimplifyCFG cleanup on functions that
    // either may accept the horizontal reduction rewrite (x86 with AVX) or
    // still have a local aggregate alloca whose uses became constant-offset
    // after loop unrolling/vectorization (e.g. a derived type initialized by
    // an array assignment loop and copied with `llvm.memcpy`).
    std::vector<llvm::Function *> late_functions;
    std::vector<llvm::Function *> horizontal_functions;
    const bool check_late_sroa = (level == OptLevel::O2 || level == OptLevel::O3);
    for (llvm::Function &f : m) {
        bool horiz = may_recombine_horizontal_reductions(f, *TM);
        if (horiz) {
            horizontal_functions.push_back(&f);
        }
        if (horiz || (check_late_sroa && has_late_sroa_candidate(f))) {
            late_functions.push_back(&f);
        }
    }

    // SROA runs before the vectorizer, so a fixed-size local array that the
    // vectorized loop then accesses keeps its stack slot. Simplifying once
    // more promotes it and exposes the reductions the vectorizer built.
    // The loop passes after the last GVN also leave loads of memory that
    // was set from constants, such as the values a loop starts from; GVN
    // forwards them, so the horizontal reduction pass can see the
    // components that stay zero across the loop.
    if (!late_functions.empty()) {
#if LLVM_VERSION_MAJOR >= 17
        llvm::FunctionPassManager LateFPM;
        LateFPM.addPass(llvm::SROAPass(llvm::SROAOptions(
            llvm::SROAOptions::ModifyCFG)));
        LateFPM.addPass(llvm::GVNPass());
        LateFPM.addPass(llvm::InstCombinePass());
        LateFPM.addPass(llvm::SimplifyCFGPass());
        for (llvm::Function *f : late_functions) {
            LateFPM.run(*f, FAM);
        }
        // The functions changed outside of a module pass: drop the module
        // analyses (and through them the function ones) computed before.
        MAM.invalidate(m, llvm::PreservedAnalyses::none());
#else
        llvm::legacy::FunctionPassManager late(&m);
        late.add(llvm::createTargetTransformInfoWrapperPass(
            TM->getTargetIRAnalysis()));
        late.add(llvm::createSROAPass());
        late.add(llvm::createGVNPass());
        late.add(llvm::createInstructionCombiningPass());
        late.add(llvm::createCFGSimplificationPass());
        late.doInitialization();
        for (llvm::Function *f : late_functions) {
            late.run(*f);
        }
        late.doFinalization();
#endif
    }

    // The horizontal reduction pass finds the sums of squares of three
    // vector components that the SLP vectorizer builds, in whatever lane
    // layout, and rewrites them as pairwise horizontal additions. It only
    // matches fast math instructions, so ordinary compilations keep their
    // existing output.
    bool reduced = false;
    for (llvm::Function *f : horizontal_functions) {
        reduced |= recombine_horizontal_reductions(*f, *TM);
    }
    if (reduced) {
        // Simplify and schedule the rewritten reductions. This is LLVM's
        // module O1 pipeline, so it also revisits functions the matcher
        // left unchanged.
#if LLVM_VERSION_MAJOR >= 17
        llvm::ModulePassManager Final
            = PB.buildPerModuleDefaultPipeline(llvm::OptimizationLevel::O1);
        Final.run(m, MAM);
#else
        llvm::legacy::PassManager final_mpm;
        final_mpm.add(new llvm::TargetLibraryInfoWrapperPass(
            TM->getTargetTriple()));
        final_mpm.add(llvm::createTargetTransformInfoWrapperPass(
            TM->getTargetIRAnalysis()));
        llvm::legacy::FunctionPassManager final_fpm(&m);
        final_fpm.add(llvm::createTargetTransformInfoWrapperPass(
            TM->getTargetIRAnalysis()));
        llvm::PassManagerBuilder final_builder;
        final_builder.OptLevel = 1;
        final_builder.SizeLevel = 0;
        final_builder.Inliner = llvm::createFunctionInliningPass(1, 0, false);
        final_builder.populateFunctionPassManager(final_fpm);
        final_builder.populateModulePassManager(final_mpm);
        final_fpm.doInitialization();
        for (llvm::Function &func : m) {
            final_fpm.run(func);
        }
        final_fpm.doFinalization();
        final_mpm.run(m);
#endif
    }

    // The Newton step of a reciprocal square root is written in IR, and IR
    // optimizations (InstCombine in recent LLVM) fold it back into a bare
    // 1/sqrt(x), which the code generator is then told to estimate without
    // refinement. So the expansion runs after every IR optimization.
    for (llvm::Function &f : m) {
        expand_reciprocal_sqrt(f, TM->getTargetTriple());
        split_descriptor_loads(f);
        unprotect_short_vector_loads(f);
        separate_accumulated_products(f, *TM);
        expand_extremum_intrinsics(f);
    }
}

std::string LLVMEvaluator::module_to_string(llvm::Module &m) {
    std::string buf;
    llvm::raw_string_ostream os(buf);
    m.print(os, nullptr);
    os.flush();
    return buf;
}

void LLVMEvaluator::print_version_message()
{
    llvm::cl::PrintVersionMessage();
}

std::string LLVMEvaluator::llvm_version()
{
    return LLVM_VERSION_STRING;
}

llvm::LLVMContext &LLVMEvaluator::get_context()
{
    return *context;
}

const llvm::DataLayout &LLVMEvaluator::get_jit_data_layout() {
    return jit->getDataLayout();
}

void LLVMEvaluator::print_targets()
{
    llvm::InitializeNativeTarget();
#ifdef HAVE_TARGET_AARCH64
    LLVMInitializeAArch64TargetInfo();
#endif
#ifdef HAVE_TARGET_X86
    LLVMInitializeX86TargetInfo();
#endif
#ifdef HAVE_TARGET_WASM
    LLVMInitializeWebAssemblyTargetInfo();
#endif
    llvm::raw_ostream &os = llvm::outs();
    llvm::TargetRegistry::printRegisteredTargetsForVersion(os);
}

std::string LLVMEvaluator::get_default_target_triple()
{
    return LLVMGetDefaultTargetTriple();
}

#ifdef __EMSCRIPTEN__

WasmLFortranExecutor::~WasmLFortranExecutor() = default;

WasmLFortranExecutor::WasmLFortranExecutor()
{
    LLVMInitializeWebAssemblyTarget();
    LLVMInitializeWebAssemblyTargetInfo();
    LLVMInitializeWebAssemblyTargetMC();
    LLVMInitializeWebAssemblyAsmPrinter();
    LLVMInitializeWebAssemblyAsmParser();

    context = std::make_unique<llvm::LLVMContext>();

    llvm::SmallString<256> tmp;
    if (llvm::sys::fs::createUniqueDirectory("xlfortran-wasm-exec-", tmp))
        throw LCompilersException("WasmLFortranExecutor: failed to create temp dir");
    TempDir = tmp.str().str();

    // Side modules share the process's dynamic-linker namespace.
    static std::atomic<int> s_next_id{0};
    m_id = s_next_id.fetch_add(1);
}

llvm::LLVMContext &WasmLFortranExecutor::get_context()
{
    return *context;
}

std::unique_ptr<LLVMModule> WasmLFortranExecutor::parse_module2(
    const std::string &source, const std::string &/*filename*/)
{
    llvm::SMDiagnostic err;
    auto mod = llvm::parseAssemblyString(source, err, *context);
    if (!mod)
        throw LCompilersException("WasmLFortranExecutor::parse_module2: Invalid LLVM IR: "
                                  + err.getMessage().str());
    return std::make_unique<LLVMModule>(std::move(mod));
}

void WasmLFortranExecutor::add_module(std::unique_ptr<LLVMModule> lm, int eval_count)
{
    std::unique_ptr<llvm::Module> mod = std::move(lm->m_m);

    const std::string instance = "__exec" + std::to_string(m_id) + "_";
    const std::string unique_stem = instance + std::to_string(eval_count);

    // Isolate every exported definition, not just cell entry points. Otherwise
    // a function in one executor can interpose on a variable in another. Record
    // ownership before renaming so imports from this and later modules agree,
    // while unresolved runtime imports retain their external ABI names.
    for (const llvm::GlobalValue &g : mod->global_values()) {
        if (!g.isDeclaration() && !g.hasLocalLinkage() && !g.hasAppendingLinkage()) {
            std::string name = g.getName().str();
            symbols.emplace(name, instance + name);
        }
    }
    for (llvm::GlobalValue &g : mod->global_values()) {
        auto symbol = symbols.find(g.getName().str());
        if (symbol != symbols.end()) g.setName(symbol->second);
    }

    const std::string triple = "wasm32-unknown-emscripten";
    std::string err;
#if LLVM_VERSION_MAJOR >= 21
    const llvm::Target *Target = llvm::TargetRegistry::lookupTarget(llvm::Triple(triple), err);
#else
    const llvm::Target *Target = llvm::TargetRegistry::lookupTarget(triple, err);
#endif
    if (!Target)
        throw LCompilersException("WasmLFortranExecutor: failed to find wasm32 target: " + err);

    llvm::TargetOptions TO;
    std::unique_ptr<llvm::TargetMachine> TM(
#if LLVM_VERSION_MAJOR >= 21
        Target->createTargetMachine(llvm::Triple(triple), "", "", TO, llvm::Reloc::Model::PIC_)
#else
        Target->createTargetMachine(triple, "", "", TO, llvm::Reloc::Model::PIC_)
#endif
    );
    mod->setTargetTriple(llvm::Triple(triple));
    mod->setDataLayout(TM->createDataLayout());

    llvm::SmallString<256> objFile, wasmFile;
    objFile = TempDir;
    llvm::sys::path::append(objFile, unique_stem + ".o");
    wasmFile = TempDir;
    llvm::sys::path::append(wasmFile, unique_stem + ".wasm");

    std::error_code EC;
    llvm::raw_fd_ostream ObjOut(objFile, EC);
    if (EC)
        throw LCompilersException("WasmLFortranExecutor: cannot open obj file: " + EC.message());

    llvm::legacy::PassManager PM;
    if (TM->addPassesToEmitFile(PM, ObjOut, nullptr, llvm::CodeGenFileType::ObjectFile))
        throw LCompilersException("WasmLFortranExecutor: wasm32 backend cannot emit object file");
    PM.run(*mod);
    ObjOut.close();

    std::vector<const char *> LinkerArgs = {
        "wasm-ld", "-shared",
        "--import-memory", "--experimental-pic", "--stack-first", "--allow-undefined",
        objFile.c_str(), "-o", wasmFile.c_str()
    };
    std::string lld_errs;
    llvm::raw_string_ostream lld_errs_stream(lld_errs);
    const ::lld::DriverDef WasmDriver = {::lld::Flavor::Wasm, &::lld::wasm::link};
    ::lld::Result Result = ::lld::lldMain(LinkerArgs, llvm::outs(), lld_errs_stream, {WasmDriver});
    if (Result.retCode)
        throw LCompilersException("WasmLFortranExecutor: wasm-ld failed for "
                                  + unique_stem + ": " + lld_errs_stream.str());

    void *handle = dlopen(wasmFile.c_str(), RTLD_NOW | RTLD_GLOBAL);
    if (!handle)
        throw LCompilersException(std::string("WasmLFortranExecutor: dlopen failed: ") + dlerror());
    (void)handle; // side module stays live for the process lifetime via RTLD_GLOBAL
}

intptr_t WasmLFortranExecutor::get_symbol_address(const std::string &name)
{
    auto symbol = symbols.find(name);
    const std::string &actual = symbol == symbols.end() ? name : symbol->second;

    void *sym = dlsym(RTLD_DEFAULT, actual.c_str());
    if (!sym)
        throw LCompilersException("WasmLFortranExecutor: symbol not found: " + name);
    return reinterpret_cast<intptr_t>(sym);
}

#endif // __EMSCRIPTEN__

} // namespace LCompilers
