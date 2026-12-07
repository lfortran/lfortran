#include "cuda_link_helpers.h"

#include <algorithm>
#include <cstdlib>
#include <filesystem>
#include <iostream>
#include <set>
#include <string>
#include <vector>

#include <libasr/string_utils.h>

#ifdef HAVE_LFORTRAN_LLVM
#include <llvm/Config/llvm-config.h>
#include <llvm/Object/Archive.h>
#include <llvm/Object/Binary.h>
#include <llvm/Object/ObjectFile.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/Error.h>
#endif

std::string cuda_device_compiler_command(
    const std::string &device_compiler,
    bool emulate_cpu,
    bool hip,
    const std::string &gpu_arch)
{
    if (emulate_cpu) {
        return device_compiler;
    }
    std::string arch = gpu_arch.empty() ? "native" : gpu_arch;
    if (hip) {
        return device_compiler + " --offload-arch=" + arch;
    }
    return device_compiler + " -arch=" + arch;
}

// The executable of the device compiler driver `device_compiler`, the first
// word of the option: a path, or a bare name looked up in PATH as the shell
// does. Empty if it is not found. On Windows PATH is separated by ';', a
// path may use '\', and the shell also tries the name with ".exe".
static std::filesystem::path find_device_compiler(
    const std::string &device_compiler)
{
    size_t first = device_compiler.find_first_not_of(" \t");
    if (first == std::string::npos) return {};
    std::string compiler;
    if (device_compiler[first] == '"' || device_compiler[first] == '\'') {
        char quote = device_compiler[first];
        size_t close = device_compiler.find(quote, first + 1);
        compiler = close == std::string::npos
            ? device_compiler.substr(first + 1)
            : device_compiler.substr(first + 1, close - first - 1);
    } else {
        size_t sep = device_compiler.find_first_of(" \t", first);
        compiler = sep == std::string::npos
            ? device_compiler.substr(first)
            : device_compiler.substr(first, sep - first);
    }
    if (compiler.empty()) return {};
#ifdef _WIN32
    const char path_separator = ';';
    const char *directory_separators = "/\\";
    const std::vector<std::string> suffixes = {"", ".exe"};
#else
    const char path_separator = ':';
    const char *directory_separators = "/";
    const std::vector<std::string> suffixes = {""};
#endif
    std::error_code ec;
    if (compiler.find_first_of(directory_separators) != std::string::npos) {
        for (const auto &suffix : suffixes) {
            std::filesystem::path candidate = compiler + suffix;
            if (std::filesystem::is_regular_file(candidate, ec)) {
                return candidate;
            }
        }
        return compiler;
    }
    const char *env_path = std::getenv("PATH");
    std::string path_list = env_path ? env_path : "";
    size_t start = 0;
    while (start <= path_list.size()) {
        size_t end = path_list.find(path_separator, start);
        if (end == std::string::npos) end = path_list.size();
        std::string dir = path_list.substr(start, end - start);
#ifdef _WIN32
        if (dir.size() >= 2 && dir.front() == '"' && dir.back() == '"') {
            dir = dir.substr(1, dir.size() - 2);
        }
#endif
        for (const auto &suffix : suffixes) {
            std::filesystem::path candidate
                = std::filesystem::path(dir.empty() ? "." : dir)
                    / (compiler + suffix);
            if (std::filesystem::is_regular_file(candidate, ec)) {
                return candidate;
            }
        }
        start = end + 1;
    }
    return {};
}

bool hip_toolkit_dirs(const std::string &device_compiler,
    std::string &include_dir, std::string &lib_dir)
{
    std::filesystem::path hipcc = find_device_compiler(device_compiler);
    if (hipcc.empty()) return false;
    // A hipcc on PATH is often a link into the ROCm installation it belongs
    // to (/usr/bin/hipcc -> /opt/rocm-<version>/bin/hipcc), whose headers
    // and libraries are next to its real location.
    std::error_code ec;
    std::filesystem::path real = std::filesystem::canonical(hipcc, ec);
    if (ec) real = hipcc;
    std::filesystem::path root = real.parent_path().parent_path();
    std::filesystem::path include = root / "include";
    if (!std::filesystem::is_regular_file(
            include / "hip" / "hip_runtime_api.h", ec)) {
        return false;
    }
    include_dir = include.string();
    std::filesystem::path lib = root / "lib";
    lib_dir = std::filesystem::is_directory(lib, ec) ? lib.string() : "";
    return true;
}

std::string cuda_toolkit_include_dir(const std::string &device_compiler)
{
    std::error_code ec;
    std::filesystem::path nvcc = find_device_compiler(device_compiler);
    if (nvcc.empty()) return "";
    // nvcc is <toolkit>/bin/nvcc; the headers are in <toolkit>/include or,
    // in a layout with a target directory, <toolkit>/targets/<target>/include.
    std::filesystem::path toolkit = nvcc.parent_path().parent_path();
    std::filesystem::path include = toolkit / "include";
    if (std::filesystem::is_regular_file(include / "cuda_runtime.h", ec)) {
        return include.string();
    }
    std::filesystem::path targets = toolkit / "targets";
    if (std::filesystem::is_directory(targets, ec)) {
        std::vector<std::filesystem::path> candidates;
        for (const auto &target
                : std::filesystem::directory_iterator(targets, ec)) {
            std::filesystem::path candidate = target.path() / "include";
            if (std::filesystem::is_regular_file(
                    candidate / "cuda_runtime.h", ec)) {
                candidates.push_back(candidate);
            }
        }
        if (!candidates.empty()) {
            std::sort(candidates.begin(), candidates.end());
            return candidates.front().string();
        }
    }
    return "";
}

std::string cuda_toolkit_lib_dir(const std::string &device_compiler)
{
    std::error_code ec;
    std::filesystem::path nvcc = find_device_compiler(device_compiler);
    if (nvcc.empty()) return "";
    // nvcc is <toolkit>/bin/nvcc; on Windows the libraries are in
    // <toolkit>/lib/x64, as in the installer's and Conda's layouts.
    std::filesystem::path toolkit = nvcc.parent_path().parent_path();
    for (const char *dir : {"lib/x64", "lib"}) {
        std::filesystem::path lib = toolkit / dir;
        if (std::filesystem::is_regular_file(lib / "cudart_static.lib", ec)) {
            return lib.make_preferred().string();
        }
    }
    return "";
}

namespace {

bool append_cuda_sidecar(
    const std::filesystem::path &sidecar,
    std::set<std::string> &seen_sidecars,
    std::vector<std::string> &cuda_sources)
{
    if (!seen_sidecars.insert(sidecar.string()).second) {
        return true;
    }
    std::error_code ec;
    if (!std::filesystem::exists(sidecar, ec)) {
        if (ec) {
            std::cerr << "Failed to inspect CUDA sidecar '" << sidecar
                      << "': " << ec.message() << std::endl;
            return false;
        }
        return true;
    }
    if (!std::filesystem::is_regular_file(sidecar, ec)) {
        if (ec) {
            std::cerr << "Failed to inspect CUDA sidecar '" << sidecar
                      << "': " << ec.message() << std::endl;
        } else {
            std::cerr << "CUDA sidecar '" << sidecar
                      << "' is not a regular file" << std::endl;
        }
        return false;
    }

    std::string sidecar_source;
    if (!LCompilers::read_file(sidecar.string(), sidecar_source)) {
        std::cerr << "Failed to read CUDA sidecar '" << sidecar << "'"
                  << std::endl;
        return false;
    }
    cuda_sources.push_back(std::move(sidecar_source));
    return true;
}

#ifdef HAVE_LFORTRAN_LLVM
llvm::Expected<llvm::StringRef> cuda_section_name(
    const llvm::object::SectionRef &section)
{
#if LLVM_VERSION_MAJOR >= 10
    return section.getName();
#else
    llvm::StringRef name;
    if (auto error = section.getName(name)) {
        return llvm::errorCodeToError(error);
    }
    return name;
#endif
}

llvm::Expected<llvm::StringRef> cuda_section_contents(
    const llvm::object::SectionRef &section)
{
#if LLVM_VERSION_MAJOR >= 9
    return section.getContents();
#else
    llvm::StringRef contents;
    if (auto error = section.getContents(contents)) {
        return llvm::errorCodeToError(error);
    }
    return contents;
#endif
}

const char *cuda_source_section_name()
{
#ifdef HAVE_LFORTRAN_MACHO
    return "__lcgpu";
#else
    return ".lcompilers.gpu.cuda.source";
#endif
}

bool append_cuda_payload(
    const char *data,
    size_t size,
    std::vector<std::string> &cuda_sources)
{
    size_t pos = 0;
    while (pos < size) {
        size_t end = pos;
        while (end < size && data[end] != '\0') {
            end++;
        }
        if (end == size) {
            std::cerr << "Malformed CUDA metadata: missing NUL terminator"
                      << std::endl;
            return false;
        }
        if (end > pos) {
            cuda_sources.emplace_back(data + pos, end - pos);
        }
        pos = end + 1;
        while (pos < size && data[pos] == '\0') {
            pos++;
        }
    }
    return true;
}

bool append_cuda_section_from_object(
    llvm::object::ObjectFile &object,
    std::vector<std::string> &cuda_sources,
    bool &found_cuda_section)
{
    for (const auto &section : object.sections()) {
        auto section_name_or_err = cuda_section_name(section);
        if (!section_name_or_err) {
            std::cerr << "Failed to read CUDA section name: "
                      << llvm::toString(section_name_or_err.takeError())
                      << std::endl;
            return false;
        }
        if (*section_name_or_err != cuda_source_section_name()) {
            continue;
        }
        found_cuda_section = true;
        auto contents_or_err = cuda_section_contents(section);
        if (!contents_or_err) {
            std::cerr << "Failed to read CUDA section contents: "
                      << llvm::toString(contents_or_err.takeError())
                      << std::endl;
            return false;
        }
        if (!append_cuda_payload(contents_or_err->data(),
                contents_or_err->size(), cuda_sources)) {
            return false;
        }
    }
    return true;
}

bool append_cuda_source_from_input_impl(
    const std::string &input,
    std::set<std::string> &seen_sidecars,
    std::vector<std::string> &cuda_sources)
{
    auto binary_or_err = llvm::object::createBinary(input);
    if (!binary_or_err) {
        std::cerr << "Failed to open linker input '" << input << "': "
                  << llvm::toString(binary_or_err.takeError()) << std::endl;
        return false;
    }
    bool found_cuda_section = false;
    llvm::object::Binary *binary = binary_or_err->getBinary();
    if (auto *object = llvm::dyn_cast<llvm::object::ObjectFile>(binary)) {
        if (!append_cuda_section_from_object(*object, cuda_sources,
                found_cuda_section)) {
            return false;
        }
    } else if (auto *archive = llvm::dyn_cast<llvm::object::Archive>(binary)) {
        llvm::Error err = llvm::Error::success();
        for (auto child : archive->children(err)) {
            auto child_binary_or_err = child.getAsBinary();
            if (!child_binary_or_err) {
                std::cerr << "Failed to open archive member binary: "
                          << llvm::toString(child_binary_or_err.takeError())
                          << std::endl;
                return false;
            }
            if (auto *child_object = llvm::dyn_cast<llvm::object::ObjectFile>(
                    child_binary_or_err->get())) {
                bool child_found_cuda_section = false;
                if (!append_cuda_section_from_object(*child_object,
                        cuda_sources, child_found_cuda_section)) {
                    return false;
                }
                found_cuda_section = found_cuda_section || child_found_cuda_section;
            }
        }
        if (err) {
            std::cerr << "Failed to read archive member list: "
                      << llvm::toString(std::move(err)) << std::endl;
            return false;
        }
    }
    if (!found_cuda_section) {
        return append_cuda_sidecar(
            std::filesystem::path(input + ".cuda.cu"),
            seen_sidecars, cuda_sources);
    }
    return true;
}
#else
bool append_cuda_source_from_input_impl(
    const std::string &input,
    std::set<std::string> &seen_sidecars,
    std::vector<std::string> &cuda_sources)
{
    return append_cuda_sidecar(
        std::filesystem::path(input + ".cuda.cu"),
        seen_sidecars, cuda_sources);
}
#endif

} // namespace

bool append_cuda_source_from_input(
    const std::string &input,
    std::set<std::string> &seen_sidecars,
    std::vector<std::string> &cuda_sources)
{
    return append_cuda_source_from_input_impl(
        input, seen_sidecars, cuda_sources);
}

bool resolve_linker_library(
    const std::string &library_name,
    const std::vector<std::string> &lib_dirs,
    LCompilers::Platform platform,
    bool static_only,
    std::filesystem::path &resolved_path,
    bool &is_static_archive)
{
    std::vector<std::string> shared_suffixes;
    if (platform == LCompilers::Platform::macOS_Intel ||
            platform == LCompilers::Platform::macOS_ARM ||
            platform == LCompilers::Platform::macOS_PowerPC) {
        shared_suffixes = {".dylib", ".so", ".tbd"};
    } else if (platform == LCompilers::Platform::Windows) {
        shared_suffixes = {".dll"};
    } else {
        shared_suffixes = {".so"};
    }
    const std::vector<std::string> static_suffixes =
        (platform == LCompilers::Platform::Windows) ?
            std::vector<std::string>{".lib"} :
            std::vector<std::string>{".a"};
    const std::string library_prefix =
        (platform == LCompilers::Platform::Windows) ? "" : "lib";

    for (const auto &dir : lib_dirs) {
        const std::filesystem::path base_dir(dir);
        if (!static_only) {
            for (const auto &suffix : shared_suffixes) {
                const std::filesystem::path candidate =
                    base_dir / (library_prefix + library_name + suffix);
                std::error_code ec;
                if (std::filesystem::is_regular_file(candidate, ec) && !ec) {
                    resolved_path = candidate;
                    is_static_archive = false;
                    return true;
                }
            }
        }
        for (const auto &suffix : static_suffixes) {
            const std::filesystem::path candidate =
                base_dir / (library_prefix + library_name + suffix);
            std::error_code ec;
            if (std::filesystem::is_regular_file(candidate, ec) && !ec) {
                resolved_path = candidate;
                is_static_archive = true;
                return true;
            }
        }
    }
    return false;
}

bool append_cuda_source_from_library(
    const std::string &library_name,
    const std::vector<std::string> &lib_dirs,
    LCompilers::Platform platform,
    bool static_only,
    std::set<std::string> &seen_sidecars,
    std::vector<std::string> &cuda_sources)
{
    std::filesystem::path resolved_library;
    bool is_static_archive = false;
    if (!resolve_linker_library(library_name, lib_dirs, platform, static_only,
            resolved_library, is_static_archive)) {
        return true;
    }
    if (!is_static_archive) return true;
    return append_cuda_source_from_input(resolved_library.string(),
        seen_sidecars, cuda_sources);
}
