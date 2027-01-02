#include <libasr/config.h>

#ifdef HAVE_LFORTRAN_LLD

#include "lld_linker.h"

#include <cstdlib>
#include <iostream>
#include <sstream>

#include <algorithm>
#ifndef __APPLE__
#include <cctype>
#include <cmath>
#include <cstdio>
#include <dlfcn.h>
#include <limits>
#endif

#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/Config/llvm-config.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/Path.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/Support/raw_ostream.h>

// Included at global scope so LLD_HAS_DRIVER declares ::lld::elf::link outside
// any namespace. The signature of that entry point changed across LLVM
// versions; the calls below follow the headers of each version.
#include <lld/Common/Driver.h>
#if LLVM_VERSION_MAJOR >= 17
#ifdef __APPLE__
LLD_HAS_DRIVER(macho)
#else
LLD_HAS_DRIVER(elf)
#endif
#endif

#ifdef __APPLE__
#include <cstdio>
#include <llvm/Support/JSON.h>
#include <llvm/Support/MemoryBuffer.h>
#include <libasr/codegen/evaluator.h>
#else
#include <lfortran/utils.h>
#endif

namespace {

bool is_dir(const std::string &path) {
    return llvm::sys::fs::is_directory(path);
}

bool file_exists(const std::string &path) {
    // stat(), not access(): qemu-user redirects only the former into
    // QEMU_LD_PREFIX, so access() misses the emulated host's loader and libc.
    llvm::sys::fs::file_status status;
    return !llvm::sys::fs::status(path, status) && llvm::sys::fs::exists(status);
}

std::string runtime_library_path(const std::string &runtime_library_dir,
        const std::string &runtime_lib, bool static_executable) {
    if (runtime_library_dir.empty()) {
        return "";
    }
#ifdef __APPLE__
    const char *ext = static_executable ? ".a" : ".dylib";
#else
    const char *ext = static_executable ? ".a" : ".so";
#endif
    return runtime_library_dir + "/lib" + runtime_lib + ext;
}

std::string arch_of(const std::string &triple) {
    if (triple.find("aarch64") != std::string::npos
            || triple.find("arm64") != std::string::npos) {
        return "aarch64";
    }
    if (triple.find("x86_64") != std::string::npos
            || triple.find("amd64") != std::string::npos) {
        return "x86_64";
    }
    if (triple.find("riscv64") != std::string::npos) {
        return "riscv64";
    }
    if (triple.find("ppc64le") != std::string::npos
            || triple.find("powerpc64le") != std::string::npos) {
        return "ppc64le";
    }
    return "";
}

#ifndef __APPLE__

std::string strip_trailing_slashes(std::string path) {
    while (path.size() > 1 && path.back() == '/') {
        path.pop_back();
    }
    return path;
}

void push_unique(std::vector<std::string> &paths, const std::string &path) {
    if (path.empty()) {
        return;
    }
    for (const std::string &existing : paths) {
        if (existing == path) {
            return;
        }
    }
    paths.push_back(path);
}

void push_path_prefixes(std::vector<std::string> &prefixes) {
    const char *path_env = std::getenv("PATH");
    if (path_env == nullptr || path_env[0] == '\0') {
        return;
    }
    std::stringstream stream(path_env);
    std::string entry;
    while (std::getline(stream, entry, ':')) {
        entry = strip_trailing_slashes(std::move(entry));
        if (entry.empty() || !llvm::sys::path::is_absolute(entry)) {
            continue;
        }
        if (llvm::sys::path::filename(entry) != "bin") {
            continue;
        }
        std::string parent = strip_trailing_slashes(
            llvm::sys::path::parent_path(entry).str());
        if (parent.empty() || parent == "/") {
            continue;
        }
        push_unique(prefixes, parent);
    }
}

bool is_musl(llvm::StringRef target) {
    return target.rsplit('-').second == "musl";
}

std::string linux_multiarch(const std::string &target) {
    std::string arch = arch_of(target);
    if (arch.empty()) return "";
    if (arch == "ppc64le") arch = "powerpc64le";
    return arch + (is_musl(target) ? "-linux-musl" : "-linux-gnu");
}

std::vector<std::string> dynamic_linker_candidates(const std::string &arch) {
    if (arch == "x86_64") {
        return {"/lib64/ld-linux-x86-64.so.2",
            "/lib/x86_64-linux-gnu/ld-linux-x86-64.so.2"};
    }
    if (arch == "aarch64") {
        return {"/lib/ld-linux-aarch64.so.1",
            "/lib/aarch64-linux-gnu/ld-linux-aarch64.so.1"};
    }
    if (arch == "riscv64") {
        return {"/lib/ld-linux-riscv64-lp64d.so.1"};
    }
    if (arch == "ppc64le") {
        return {"/lib64/ld64.so.2"};
    }
    return {};
}

// Numeric comparison of directory names such as "15.3.0". A name that is not
// a version sorts last.
std::vector<int> version_parts(const std::string &text) {
    std::vector<int> parts;
    int current = 0;
    bool any = false;
    for (char c : text) {
        if (c >= '0' && c <= '9') {
            if (current > (std::numeric_limits<int>::max() - (c - '0')) / 10) {
                return {};
            }
            current = current * 10 + (c - '0');
            any = true;
        } else if (c == '.' && any) {
            parts.push_back(current);
            current = 0;
            any = false;
        } else {
            return {};
        }
    }
    if (any) {
        parts.push_back(current);
    }
    return parts;
}

bool version_less(const std::vector<int> &left, const std::vector<int> &right) {
    size_t n = std::max(left.size(), right.size());
    for (size_t i = 0; i < n; i++) {
        int l = i < left.size() ? left[i] : 0;
        int r = i < right.size() ? right[i] : 0;
        if (l != r) {
            return l < r;
        }
    }
    return false;
}

bool has_gcc_crt(const std::string &dir) {
    return file_exists(dir + "/crtbeginS.o") || file_exists(dir + "/crtbegin.o");
}

// The usable GCC library directories under <prefix>/lib/gcc for `target`,
// newest version first. A directory is usable when it has GCC's startup
// objects or its support library, so empty directories left behind by an
// incomplete installation are skipped. Library searches use all of them:
// a library missing from a partial newer installation is then still found
// in an older complete one.
std::vector<std::string> gcc_lib_dirs(const std::string &prefix, const std::string &target,
        llvm::StringRef required_triple = {}) {
    const std::string arch = arch_of(target);
    const bool musl = is_musl(target);
    std::string base = prefix + "/lib/gcc";
    std::error_code ec;
    if (!is_dir(base)) {
        return {};
    }
    std::vector<std::pair<std::vector<int>, std::string>> found;
    for (llvm::sys::fs::directory_iterator triple_it(base, ec), end;
            !ec && triple_it != end; triple_it.increment(ec)) {
        if (!is_dir(triple_it->path())) {
            continue;
        }
        auto triple = llvm::sys::path::filename(triple_it->path());
        if (!required_triple.empty() && triple != required_triple) {
            continue;
        }
        // Match the target libc as well as the architecture. In particular,
        // an x32 GCC uses the x86_64 name but supplies ELF32 objects.
        auto os_abi = triple.rsplit('-');
        bool linux_abi = os_abi.first.rsplit('-').second == "linux";
        bool gnu = os_abi.second == "linux" || (linux_abi && os_abi.second == "gnu");
        if (musl ? !(linux_abi && os_abi.second == "musl") : !gnu) {
            continue;
        }
        auto triple_arch = triple.split('-').first;
        if (!arch.empty() && triple_arch != arch
                && !(arch == "ppc64le" && triple_arch == "powerpc64le")) {
            continue;
        }
        std::error_code version_ec;
        for (llvm::sys::fs::directory_iterator version_it(triple_it->path(), version_ec),
                version_end;
                !version_ec && version_it != version_end;
                version_it.increment(version_ec)) {
            if (!is_dir(version_it->path())) {
                continue;
            }
            std::string dir = llvm::StringRef(version_it->path()).str();
            std::vector<int> version = version_parts(llvm::sys::path::filename(dir).str());
            if (version.empty()) {
                continue;
            }
            if (!has_gcc_crt(dir) && !file_exists(dir + "/libgcc.a")
                    && !file_exists(dir + "/libgcc_s.so")) {
                continue;
            }
            found.emplace_back(version, dir);
        }
    }
    std::stable_sort(found.begin(), found.end(), [](const auto &a, const auto &b) {
        return version_less(b.first, a.first);
    });
    std::vector<std::string> dirs;
    for (const auto &entry : found) {
        dirs.push_back(entry.second);
    }
    return dirs;
}

// The newest usable GCC library directory, with startup objects when
// `require_crt` is set. Startup objects always come from one directory.
std::string find_gcc_lib(const std::string &prefix, const std::string &target,
        bool require_crt = true, llvm::StringRef required_triple = {}) {
    for (const std::string &dir : gcc_lib_dirs(prefix, target, required_triple)) {
        if (!require_crt || has_gcc_crt(dir)) {
            return dir;
        }
    }
    return "";
}

std::vector<std::string> sysroot_lib_dirs(const std::string &sysroot,
        const std::string &target) {
    if (sysroot.empty()) {
        return {};
    }
    std::string root = sysroot == "/" ? "" : sysroot;
    std::vector<std::string> dirs;
    std::string multiarch = linux_multiarch(target);
    if (!multiarch.empty()) {
        dirs.push_back(root + "/usr/lib/" + multiarch);
        dirs.push_back(root + "/lib/" + multiarch);
    }
    dirs.push_back(root + "/usr/lib64");
    dirs.push_back(root + "/usr/lib");
    dirs.push_back(root + "/lib64");
    dirs.push_back(root + "/lib");
    return dirs;
}

std::string find_c_startup_dir(const std::vector<std::string> &dirs) {
    for (const std::string &dir : dirs) {
        if (file_exists(dir + "/crti.o")
                && (file_exists(dir + "/Scrt1.o") || file_exists(dir + "/crt1.o"))) {
            return dir;
        }
    }
    return "";
}

std::string find_sysroot_crt_dir(const std::string &sysroot, const std::string &target) {
    return find_c_startup_dir(sysroot_lib_dirs(sysroot, target));
}

std::string find_prefix_crt_dir(const std::string &prefix, const std::string &gcc_triple,
        const std::string &target) {
    std::vector<std::string> roots;
    if (!gcc_triple.empty()) {
        push_unique(roots, prefix + "/" + gcc_triple + "/sysroot");
    }
    std::string arch = arch_of(target);
    if (!arch.empty() && !is_musl(target)) {
        if (arch == "ppc64le") arch = "powerpc64le";
        push_unique(roots, prefix + "/" + arch + "-conda-linux-gnu/sysroot");
    }
    std::string multiarch = linux_multiarch(target);
    if (!multiarch.empty()) {
        push_unique(roots, prefix + "/" + multiarch + "/sysroot");
    }
    push_unique(roots, prefix + "/sysroot");
    for (const std::string &root : roots) {
        std::string dir = find_sysroot_crt_dir(root, target);
        if (!dir.empty()) {
            return dir;
        }
    }

    return multiarch.empty() ? "" : find_c_startup_dir({prefix + "/lib/" + multiarch});
}

std::string find_dynamic_linker(const std::string &sysroot, const std::string &target,
        const std::string &crt_dir = "") {
    auto candidates = dynamic_linker_candidates(arch_of(target));
    // Prefer the default load path so the binary runs outside a Conda prefix.
    for (const std::string &path : candidates) {
        if (file_exists(path)) {
            return path;
        }
    }
    auto dirs = sysroot_lib_dirs(sysroot, target);
    push_unique(dirs, crt_dir);
    for (const std::string &dir : dirs) {
        for (const std::string &candidate : candidates) {
            std::string path = dir + "/" + llvm::sys::path::filename(candidate).str();
            if (file_exists(path)) {
                return path;
            }
        }
    }
    return "";
}

bool has_shared_library(const std::vector<std::string> &dirs, const std::string &name) {
    for (const std::string &dir : dirs) {
        if (file_exists(dir + "/lib" + name + ".so")) {
            return true;
        }
    }
    return false;
}

bool has_static_library(const std::vector<std::string> &dirs, const std::string &name) {
    for (const std::string &dir : dirs) {
        if (file_exists(dir + "/lib" + name + ".a")) {
            return true;
        }
    }
    return false;
}

std::string find_runtime_shared_lib(const std::string &soname,
        const std::string &arch, const void *probe_symbol) {
    if (probe_symbol != nullptr) {
        Dl_info info;
        if (dladdr(probe_symbol, &info) != 0 && info.dli_fname != nullptr) {
            std::string path(info.dli_fname);
            if (path.find(soname) != std::string::npos && file_exists(path)) {
                return path;
            }
        }
    }
    std::vector<std::string> dirs;
    std::string multiarch = linux_multiarch(arch);
    if (!multiarch.empty()) {
        dirs.push_back("/lib/" + multiarch);
        dirs.push_back("/usr/lib/" + multiarch);
    }
    dirs.push_back("/lib64");
    dirs.push_back("/usr/lib64");
    dirs.push_back("/lib");
    dirs.push_back("/usr/lib");
    for (const std::string &dir : dirs) {
        std::string candidate = dir + "/" + soname;
        if (file_exists(candidate)) {
            return candidate;
        }
    }
    return "";
}

struct CompilerRtFiles {
    std::string crtbegin;
    std::string crtend;
    std::string builtins;
    std::string lib_dir;
};

// Never combine objects from different targets, LLVM versions or prefixes.
CompilerRtFiles compiler_rt_in_dir(const std::string &dir, const std::string &arch) {
    if (!is_dir(dir)) {
        return {};
    }
    std::vector<std::string> suffixes = {"-" + arch};
    if (arch == "ppc64le") {
        suffixes.push_back("-powerpc64le");
    }
    suffixes.push_back("");
    for (const std::string &suffix : suffixes) {
        CompilerRtFiles rt = {
            dir + "/clang_rt.crtbegin" + suffix + ".o",
            dir + "/clang_rt.crtend" + suffix + ".o",
            dir + "/libclang_rt.builtins" + suffix + ".a", dir
        };
        if (llvm::sys::fs::is_regular_file(rt.crtbegin)
                && llvm::sys::fs::is_regular_file(rt.crtend)
                && llvm::sys::fs::is_regular_file(rt.builtins)) {
            return rt;
        }
    }
    return {};
}

CompilerRtFiles find_compiler_rt(const std::string &runtime_library_dir,
        const std::vector<std::string> &prefixes, const std::string &arch) {
    // CMake stages the same relative layout in the build and install trees.
    auto bundled = compiler_rt_in_dir(runtime_library_dir + "/crt", arch);
    if (!bundled.builtins.empty()) {
        return bundled;
    }

    std::string exe = llvm::sys::fs::getMainExecutable("", nullptr);
    std::vector<std::string> roots;
    if (!exe.empty()) {
        push_unique(roots, llvm::sys::path::parent_path(
            llvm::sys::path::parent_path(exe)).str());
    }
    for (const auto &prefix : prefixes) {
        push_unique(roots, prefix);
    }
    const std::string target = arch == "ppc64le" ? "powerpc64le" : arch;
    const std::vector<std::string> layouts = {
        target + "-unknown-linux-gnu", target + "-pc-linux-gnu",
        target + "-conda-linux-gnu", linux_multiarch(arch), "linux"
    };
    for (const auto &prefix : roots) {
        auto packaged = compiler_rt_in_dir(prefix + "/lib/lfortran/crt", arch);
        if (!packaged.builtins.empty()) {
            return packaged;
        }

        std::vector<std::string> bases = {prefix + "/lib/clang", prefix + "/lib64/clang"};
        // Debian also installs Clang under /usr/lib/llvm-<version>.
        std::error_code ec;
        for (llvm::sys::fs::directory_iterator it(prefix + "/lib", ec), end;
                !ec && it != end; it.increment(ec)) {
            if (llvm::sys::path::filename(it->path()).take_front(5) == "llvm-") {
                bases.push_back(it->path() + "/lib/clang");
            }
        }
        CompilerRtFiles best;
        std::vector<int> best_version;
        for (const auto &base : bases) {
            std::error_code ver_ec;
            for (llvm::sys::fs::directory_iterator it(base, ver_ec), end;
                    !ver_ec && it != end; it.increment(ver_ec)) {
                auto ver = version_parts(llvm::sys::path::filename(it->path()).str());
                if (ver.empty() || (!best.builtins.empty() && !version_less(best_version, ver))) {
                    continue;
                }
                for (const auto &layout : layouts) {
                    auto rt = compiler_rt_in_dir(it->path() + "/lib/" + layout, arch);
                    if (!rt.builtins.empty()) {
                        best = std::move(rt);
                        best_version = ver;
                        break;
                    }
                }
            }
        }
        if (!best.builtins.empty()) {
            return best;
        }
    }
    return {};
}

std::vector<std::string> collect_search_prefixes(bool verbose = false) {
    std::vector<std::string> prefixes;
    if (const char *conda = std::getenv("CONDA_PREFIX")) {
        if (conda[0] != '\0') {
            push_unique(prefixes, strip_trailing_slashes(conda));
        }
    }
    if (const char *prefix = std::getenv("PREFIX")) {
        if (prefix[0] != '\0') {
            push_unique(prefixes, strip_trailing_slashes(prefix));
        }
    }
    push_path_prefixes(prefixes);
    push_unique(prefixes, "/usr/local");
    push_unique(prefixes, "/usr");
    // An absolute invocation can bypass activation and PATH entirely.
    std::string installed = LCompilers::LFortran::get_installed_prefix();
    push_unique(prefixes, installed);

    if (verbose && !installed.empty()) {
        std::cout << "ELF toolchain prefixes:";
        for (const std::string &prefix : prefixes) {
            std::cout << " " << prefix;
        }
        std::cout << std::endl;
    }
    return prefixes;
}

void append_prefix_lib_dirs(std::vector<std::string> &dirs, const std::string &prefix) {
    if (!prefix.empty() && prefix != "/usr" && prefix != "/usr/local") {
        push_unique(dirs, prefix + "/lib");
        push_unique(dirs, prefix + "/lib64");
    }
}

void append_standard_lib_dirs(std::vector<std::string> &dirs, const std::string &target) {
    if (const char *conda = std::getenv("CONDA_PREFIX")) {
        if (conda[0] != '\0') {
            push_unique(dirs, strip_trailing_slashes(conda) + "/lib");
        }
    }
    std::string multiarch = linux_multiarch(target);
    if (!multiarch.empty()) {
        push_unique(dirs, "/usr/lib/" + multiarch);
        push_unique(dirs, "/lib/" + multiarch);
    }
    push_unique(dirs, "/usr/lib64");
    push_unique(dirs, "/lib64");
    push_unique(dirs, "/usr/lib");
    push_unique(dirs, "/lib");
}

void filter_existing_dirs(std::vector<std::string> &dirs) {
    std::vector<std::string> existing;
    for (const std::string &dir : dirs) {
        if (is_dir(dir)) {
            push_unique(existing, dir);
        }
    }
    dirs.swap(existing);
}

std::string infer_sysroot_from_path(const std::string &path) {
    if (path == "sysroot" || path.compare(0, 8, "sysroot/") == 0) {
        return "sysroot";
    }
    const std::string mark = "/sysroot/";
    std::string::size_type at = path.find(mark);
    if (at != std::string::npos) {
        return path.substr(0, at + mark.size() - 1);
    }
    const std::string tail = "/sysroot";
    if (path.size() >= tail.size()
            && path.compare(path.size() - tail.size(), tail.size(), tail) == 0) {
        return path;
    }
    return "";
}

// Prefixes that can hold the GCC installation matching a sysroot: one inside
// the sysroot (<sysroot>/usr/lib/gcc or <sysroot>/lib/gcc), then one beside
// it, as Conda installs <prefix>/<triple>/sysroot next to <prefix>/lib/gcc.
std::string find_adjacent_gcc_lib(const std::string &sysroot, const std::string &target,
        bool require_crt = true) {
    if (sysroot.empty()) {
        return "";
    }
    std::string root = sysroot == "/" ? "" : sysroot;
    std::vector<std::string> prefixes = {root + "/usr"};
    if (!root.empty()) {
        prefixes.push_back(root);
    }
    auto parent = llvm::sys::path::parent_path(sysroot);
    bool named_sysroot = llvm::sys::path::filename(sysroot) == "sysroot";
    if (named_sysroot && parent != "/") {
        prefixes.push_back(parent.empty() ? "." : parent.str());
    }
    for (const std::string &prefix : prefixes) {
        std::string gcc_lib = find_gcc_lib(prefix, target, require_crt);
        if (!gcc_lib.empty()) {
            return gcc_lib;
        }
    }
    auto triple = llvm::sys::path::filename(parent);
    auto grandparent = llvm::sys::path::parent_path(parent);
    if (named_sysroot && triple.contains("-linux-") && grandparent != "/") {
        return find_gcc_lib(grandparent.empty() ? "." : grandparent.str(), target,
            require_crt, triple);
    }
    return "";
}

bool path_within(const std::string &path, const std::string &root) {
    if (root.empty() || root == "/") {
        return !root.empty();
    }
    return path.size() > root.size() && path.compare(0, root.size(), root) == 0
        && path[root.size()] == '/';
}

// <prefix>/lib/gcc/<triple>/<version> -> <prefix>
std::string gcc_prefix_of(const std::string &gcc_lib) {
    llvm::StringRef prefix = gcc_lib;
    for (int i = 0; i < 4; i++) {
        prefix = llvm::sys::path::parent_path(prefix);
    }
    return prefix.str();
}

// The GCC directory chosen for the startup objects first, then the other
// usable versions of the same installation for library searches.
void push_gcc_lib_dirs(std::vector<std::string> &dirs, const std::string &gcc_lib) {
    if (gcc_lib.empty()) {
        return;
    }
    push_unique(dirs, gcc_lib);
    auto triple = llvm::sys::path::filename(llvm::sys::path::parent_path(gcc_lib));
    for (const std::string &dir : gcc_lib_dirs(gcc_prefix_of(gcc_lib), triple.str(), triple)) {
        push_unique(dirs, dir);
    }
}

std::string find_runtime_file_in_dirs(const std::string &name,
        const std::vector<std::string> &dirs) {
    for (const std::string &dir : dirs) {
        std::string candidate = dir + "/" + name;
        if (llvm::sys::fs::is_regular_file(candidate)) {
            return candidate;
        }
    }
    return "";
}

// Only use an archive from the selected host libc. Some distributions
// install libc.so.6 in /lib and the development archive in /usr/lib.
std::string find_libc_nonshared(const std::string &libc, const std::string &arch) {
    const std::string dir = llvm::sys::path::parent_path(libc).str();
    if (!dir.empty() && file_exists(dir + "/libc_nonshared.a")) {
        return dir + "/libc_nonshared.a";
    }
    for (const auto &lib : sysroot_lib_dirs("/", arch)) {
        if (lib.compare(0, 4, "/lib") != 0) {
            continue;
        }
        const std::string usr_lib = "/usr" + lib;
        const std::string archive = usr_lib + "/libc_nonshared.a";
        if (!file_exists(archive)) {
            continue;
        }
        const std::string usr_libc = usr_lib + "/libc.so.6";
        const std::string host_libc = file_exists(usr_libc) ? usr_libc : lib + "/libc.so.6";
        if (llvm::sys::fs::equivalent(libc, host_libc)) {
            return archive;
        }
    }
    return "";
}

struct ElfToolchain {
    std::string prefix;
    std::string gcc_lib;
    std::string crt_dir;
    std::string crt1;
    std::string crti;
    std::string crtbegin;
    std::string crtend;
    std::string crtn;
    std::string sysroot;
    std::string dynamic_linker;
    std::vector<std::string> library_dirs;
    std::string builtins_lib;
    std::string gcc_fallback;
    std::string nonshared_lib;
    std::string host_nonshared_lib;
    bool use_gcc_libs = false;
    bool use_runtime_so_libc = false;
    bool explicit_sysroot_mode = false;
    std::string runtime_libc;
    std::string runtime_libm;
    std::string runtime_libmvec;
    std::string runtime_libpthread;
    std::string runtime_libdl;
    std::string runtime_librt;
    std::string runtime_libgcc_s;
};

ElfToolchain discover_gcc_elf_toolchain(const std::string &triple,
        const std::string &effective_sysroot, bool strict_sysroot, bool verbose,
        std::string &error) {
    ElfToolchain toolchain;
    toolchain.explicit_sysroot_mode = strict_sysroot;
    std::vector<std::string> prefixes = collect_search_prefixes(verbose);

    if (!effective_sysroot.empty()) {
        std::string crt_dir = find_sysroot_crt_dir(effective_sysroot, triple);
        if (crt_dir.empty()) {
            error = "could not find C startup files (crt1.o/Scrt1.o, crti.o) under sysroot '"
                + effective_sysroot + "'";
            return toolchain;
        }
        std::string gcc_lib = find_adjacent_gcc_lib(effective_sysroot, triple);
        std::string gcc_prefix;
        if (!gcc_lib.empty()) {
            // A GCC inside the sysroot is part of the target, not a prefix
            // whose libraries the program should load at run time.
            if (!path_within(gcc_lib, effective_sysroot)) {
                gcc_prefix = gcc_prefix_of(gcc_lib);
            }
        } else if (!strict_sysroot) {
            for (const std::string &prefix : prefixes) {
                gcc_lib = find_gcc_lib(prefix, triple);
                if (!gcc_lib.empty()) {
                    gcc_prefix = prefix;
                    break;
                }
            }
        }
        if (gcc_lib.empty()) {
            error = "could not find a GCC library directory (crtbegin*.o)";
            if (strict_sysroot) {
                error += " in or beside sysroot '" + effective_sysroot + "'";
            }
            return toolchain;
        }
        toolchain.prefix = gcc_prefix;
        toolchain.gcc_lib = gcc_lib;
        toolchain.crt_dir = crt_dir;
        toolchain.sysroot = effective_sysroot;
    } else {
        for (const std::string &prefix : prefixes) {
            std::string gcc_lib = find_gcc_lib(prefix, triple);
            if (gcc_lib.empty()) {
                continue;
            }
            std::string gcc_triple = llvm::sys::path::filename(
                llvm::sys::path::parent_path(gcc_lib)).str();
            std::string crt_dir = find_prefix_crt_dir(prefix, gcc_triple, triple);
            if (crt_dir.empty()) {
                crt_dir = find_sysroot_crt_dir("/", triple);
                if (crt_dir.empty()) {
                    continue;
                }
            }
            toolchain.prefix = prefix;
            toolchain.gcc_lib = gcc_lib;
            toolchain.crt_dir = crt_dir;
            break;
        }
        if (toolchain.gcc_lib.empty() || toolchain.crt_dir.empty()) {
            error = "could not find the GCC C runtime (crtbegin and Scrt1.o/crt1.o). "
                "Looked in CONDA_PREFIX, PATH prefixes, and /usr for a GCC library "
                "directory and the matching startup objects";
            return toolchain;
        }
        toolchain.sysroot = infer_sysroot_from_path(toolchain.crt_dir);
    }

    toolchain.dynamic_linker = find_dynamic_linker(toolchain.sysroot, triple, toolchain.crt_dir);
    push_gcc_lib_dirs(toolchain.library_dirs, toolchain.gcc_lib);
    push_unique(toolchain.library_dirs, toolchain.crt_dir);
    for (const std::string &dir : sysroot_lib_dirs(toolchain.sysroot, triple)) {
        push_unique(toolchain.library_dirs, dir);
    }
    if (!strict_sysroot) {
        append_prefix_lib_dirs(toolchain.library_dirs, toolchain.prefix);
        append_standard_lib_dirs(toolchain.library_dirs, triple);
    }
    filter_existing_dirs(toolchain.library_dirs);
    return toolchain;
}

#endif

struct ArgList {
    std::vector<std::string> store;

    void add(std::string argument) {
        store.push_back(std::move(argument));
    }

    std::vector<const char *> pointers() const {
        std::vector<const char *> out;
        out.reserve(store.size());
        for (const std::string &argument : store) {
            out.push_back(argument.c_str());
        }
        return out;
    }

    std::string command() const {
        std::string text;
        for (size_t i = 0; i < store.size(); i++) {
            if (i > 0) {
                text += " ";
            }
            text += store[i];
        }
        return text;
    }
};

using LCompilers::LinkInput;

// The link inputs as linker arguments, in command line order
std::vector<std::string> ordered_linker_args(const std::vector<LinkInput> &inputs) {
    std::vector<std::string> args;
    for (const LinkInput &input : inputs) {
        switch (input.kind) {
            case LinkInput::Kind::LibraryDir:
                args.push_back("-L" + input.value);
                break;
            case LinkInput::Kind::Library:
                args.push_back("-l" + input.value);
                break;
            case LinkInput::Kind::File:
            case LinkInput::Kind::LinkerArg:
                args.push_back(input.value);
                break;
        }
    }
    return args;
}

#ifndef __APPLE__

struct ElfLinkerOptions {
    std::vector<std::string> args;
    std::vector<std::string> library_dirs;
    std::string sysroot;
    bool pie = false;
};

// The arguments for the link inputs, in command line order. The linker
// arguments that select PIE or a sysroot are applied here instead. The
// library directories of -L come before forwarded ones when searching for
// the sysroot and runtime libraries.
ElfLinkerOptions resolve_elf_linker_options(const std::vector<LinkInput> &inputs,
        const std::string &sysroot, bool allow_pie, std::string &error) {
    ElfLinkerOptions options;
    options.sysroot = strip_trailing_slashes(sysroot);
    const auto forwarded = ordered_linker_args(inputs);
    std::vector<std::string> forwarded_dirs;
    // A split linker option takes its operand from the next linker argument
    auto has_operand = [&](size_t i) {
        return i + 1 < forwarded.size()
            && inputs[i + 1].kind == LinkInput::Kind::LinkerArg;
    };
    for (size_t i = 0; i < forwarded.size(); i++) {
        const std::string &flag = forwarded[i];
        if (inputs[i].kind == LinkInput::Kind::File) {
            options.args.push_back(flag);
            continue;
        }
        if (inputs[i].kind == LinkInput::Kind::Library) {
            options.args.push_back(flag);
            continue;
        }
        if (inputs[i].kind == LinkInput::Kind::LibraryDir) {
            options.library_dirs.push_back(inputs[i].value);
            options.args.push_back(flag);
            continue;
        }
        if (flag == "--") {
            options.args.insert(options.args.end(), forwarded.begin() + i, forwarded.end());
            break;
        }
        // Skip the operands of common split linker options. For example,
        // -rpath can take a string beginning with -L or --sysroot=, and
        // -y/--trace-symbol or --init can take a symbol name like -pie.
        if (flag == "-rpath" || flag == "--rpath" || flag == "-rpath-link"
                || flag == "--rpath-link" || flag == "-R" || flag == "-T"
                || flag == "--script" || flag == "-l" || flag == "--library"
                || flag == "-z" || flag == "-u" || flag == "--undefined"
                || flag == "-soname" || flag == "--soname" || flag == "-h"
                || flag == "-m" || flag == "-e" || flag == "--entry"
                || flag == "-o" || flag == "--output" || flag == "--dynamic-linker"
                || flag == "-dynamic-linker" || flag == "--version-script"
                || flag == "--defsym" || flag == "--wrap"
                || flag == "-y" || flag == "--trace-symbol" || flag == "-trace-symbol"
                || flag == "--exclude-libs" || flag == "-exclude-libs"
                || flag == "--init" || flag == "-init") {
            options.args.push_back(flag);
            if (has_operand(i)) {
                options.args.push_back(forwarded[++i]);
            }
            continue;
        }
        // Use the same PIE choice for the startup objects and the linker.
        llvm::StringRef option = flag;
        if (option.consume_front("-")) {
            option.consume_front("-");
            if (option == "pie" || option == "pic-executable") {
                options.pie = allow_pie;
                continue;
            }
            if (option == "no-pie" || option == "no-pic-executable") {
                options.pie = false;
                continue;
            }
        }
        llvm::StringRef value = flag;
        const bool library_path = flag == "--library-path" || flag == "-library-path"
            || value.consume_front("--library-path=") || value.consume_front("-library-path=")
            || value.consume_front("-L");
        const bool sysroot_path = !library_path && (flag == "--sysroot" || flag == "-sysroot"
            || value.consume_front("--sysroot=") || value.consume_front("-sysroot="));
        if (!library_path && !sysroot_path) {
            options.args.push_back(flag);
            continue;
        }
        if (flag == "-L" || value == flag) {
            value = has_operand(i) ? llvm::StringRef(forwarded[++i]) : llvm::StringRef();
        }
        if (value.empty()) {
            error = "missing path for forwarded linker option '" + flag + "'";
            return options;
        }
        if (library_path) {
            forwarded_dirs.push_back(value.str());
            options.args.push_back("-L" + forwarded_dirs.back());
        } else {
            std::string root = strip_trailing_slashes(value.str());
            if (options.sysroot.empty()) {
                options.sysroot = std::move(root);
            } else if (options.sysroot != root && !llvm::sys::fs::equivalent(options.sysroot, root)) {
                error = "conflicting sysroot directories '" + options.sysroot + "' and '" + root + "'";
                return options;
            }
        }
    }
    options.library_dirs.insert(options.library_dirs.end(),
        forwarded_dirs.begin(), forwarded_dirs.end());
    return options;
}

void add_lib_if_present(ArgList &args, const std::vector<std::string> &dirs,
        const std::string &name, bool static_link, const std::string &fallback = "") {
    bool present = static_link
        ? has_static_library(dirs, name)
        : (has_shared_library(dirs, name) || has_static_library(dirs, name));
    if (present) {
        args.add("-l" + name);
    } else if (!fallback.empty()) {
        args.add(fallback);
    }
}

// Whether `-lgcc_s` can be resolved in `dirs`. A GCC toolchain installs
// libgcc_s.so as the linker script `GROUP ( libgcc_s.so.1 -lgcc )`, often
// found in a user's -L directory such as a conda environment's lib, and
// that script needs a libgcc.a which a link without GCC does not have.
bool gcc_s_is_linkable(const std::vector<std::string> &dirs) {
    for (const std::string &dir : dirs) {
        std::string path = dir + "/libgcc_s.so";
        if (!file_exists(path)) continue;
        auto buffer = llvm::MemoryBuffer::getFile(path);
        if (!buffer) return true;
        llvm::StringRef text = (*buffer)->getBuffer();
        if (text.substr(0, 4) == "\x7f" "ELF") return true;
        size_t pos = 0;
        while ((pos = text.find("-lgcc", pos)) != llvm::StringRef::npos) {
            pos += 5;
            bool is_gcc = pos == text.size() || !(std::isalnum(
                static_cast<unsigned char>(text[pos])) || text[pos] == '_');
            if (is_gcc && !has_static_library(dirs, "gcc")) return false;
        }
        return true;
    }
    return false;
}

// Links libgcc_s: `-lgcc_s` when it can be resolved in `dirs`, otherwise
// the runtime libgcc_s.so.1 itself.
void add_gcc_s(ArgList &args, const std::vector<std::string> &dirs,
        const std::string &runtime_libgcc_s) {
    if (gcc_s_is_linkable(dirs) || runtime_libgcc_s.empty()) {
        add_lib_if_present(args, dirs, "gcc_s", false, runtime_libgcc_s);
    } else {
        args.add(runtime_libgcc_s);
    }
}

int invoke_elf_link(const std::vector<const char *> &arguments) {
#if LLVM_VERSION_MAJOR >= 17
    const ::lld::DriverDef drivers[] = {
        {::lld::Gnu, &::lld::elf::link},
    };
    ::lld::Result result = ::lld::lldMain(
        arguments, llvm::outs(), llvm::errs(), drivers);
    return result.retCode;
#elif LLVM_VERSION_MAJOR >= 14
    bool ok = ::lld::elf::link(arguments, llvm::outs(), llvm::errs(),
        /*exitEarly=*/false, /*disableOutput=*/false);
    return ok ? 0 : 1;
#elif LLVM_VERSION_MAJOR >= 10
    bool ok = ::lld::elf::link(arguments, /*canExitEarly=*/false,
        llvm::outs(), llvm::errs());
    return ok ? 0 : 1;
#else
    // LLVM 7–9 take one diagnostic stream.
    bool ok = ::lld::elf::link(arguments, /*canExitEarly=*/false,
        llvm::errs());
    return ok ? 0 : 1;
#endif
}

ElfToolchain resolve_elf_toolchain(
        const std::string &triple,
        const std::string &runtime_library_dir,
        bool static_executable,
        bool shared_executable,
        bool pie,
        const std::vector<std::string> &lib_dirs,
        const std::string &linker_crt_arg,
        const std::string &explicit_sysroot_arg,
        bool verbose,
        std::string &error) {
    ElfToolchain tc;
    std::string crt_mode = linker_crt_arg.empty() ? "lfortran" : linker_crt_arg;
    if (crt_mode != "lfortran" && crt_mode != "gcc" && crt_mode != "compiler-rt") {
        error = "unknown --linker-crt value '" + crt_mode
            + "' (expected 'lfortran', 'gcc', or 'compiler-rt')";
        return tc;
    }

    std::string arch = arch_of(triple);
    std::string explicit_sysroot = strip_trailing_slashes(explicit_sysroot_arg);
    if (!explicit_sysroot.empty() && !is_dir(explicit_sysroot)) {
        error = "sysroot directory does not exist: '" + explicit_sysroot + "'";
        return tc;
    }

    // Resolve sysroot upfront before choosing CRT, DSOs, or library dirs so
    // we never mix host runtime DSOs with a target sysroot.
    std::string inferred_sysroot;
    if (explicit_sysroot.empty()) {
        for (const std::string &dir : lib_dirs) {
            std::string root = infer_sysroot_from_path(strip_trailing_slashes(dir));
            std::string crt_dir = find_sysroot_crt_dir(root, triple);
            if (!crt_dir.empty() && file_exists(crt_dir + "/crtn.o")
                    && (shared_executable || file_exists(crt_dir + (pie ? "/Scrt1.o" : "/crt1.o")))) {
                inferred_sysroot = root;
                break;
            }
        }
    }
    const std::string effective_sysroot = !explicit_sysroot.empty()
        ? explicit_sysroot : inferred_sysroot;
    const bool strict_sysroot = !explicit_sysroot.empty();
    tc.explicit_sysroot_mode = strict_sysroot;

    const auto prefixes = collect_search_prefixes();
    CompilerRtFiles rt;
    if (crt_mode != "gcc") {
        rt = find_compiler_rt(runtime_library_dir, prefixes, arch);
    }

    if (crt_mode == "compiler-rt" && rt.builtins.empty()) {
        error = "could not find LLVM compiler-rt (clang_rt.crtbegin, clang_rt.crtend "
            "and libclang_rt.builtins) in the LFortran runtime or Clang resource directories";
        return tc;
    }

    // Check the companion files before selecting compiler-rt. A runtime
    // directory from an older installation can still work with GCC.
    if (!rt.builtins.empty()) {
        const std::string division = runtime_library_dir + "/liblfortran_runtime_div.a";
#if LLVM_VERSION_MAJOR < 16
        // Older LLD can misrelocate compiler-rt's .eh_frame reference. Use
        // the local crtbegin instead, without rebinding user frame symbols.
        if (!static_executable || crt_mode == "compiler-rt") {
            rt.crtbegin = runtime_library_dir + "/lfortran_crtbegin.o";
        }
#endif
        const bool have_crtbegin = llvm::sys::fs::is_regular_file(rt.crtbegin);
        if (!have_crtbegin || !llvm::sys::fs::is_regular_file(division)) {
            if (crt_mode == "compiler-rt") {
                error = "missing compiler-rt link input: " + (have_crtbegin ? division : rt.crtbegin);
                return tc;
            }
            rt = {};
        }
    }
    tc.crtbegin = rt.crtbegin;
    tc.crtend = rt.crtend;
    tc.builtins_lib = rt.builtins;

    if (crt_mode == "compiler-rt" || (crt_mode == "lfortran" && !static_executable
            && !rt.builtins.empty() && !effective_sysroot.empty())) {
        tc.sysroot = effective_sysroot;
        if (!tc.sysroot.empty()) {
            tc.crt_dir = find_sysroot_crt_dir(tc.sysroot, triple);
        } else {
            for (const std::string &prefix : prefixes) {
                tc.crt_dir = find_prefix_crt_dir(prefix, "", triple);
                if (!tc.crt_dir.empty()) {
                    break;
                }
            }
            if (tc.crt_dir.empty()) {
                tc.crt_dir = find_sysroot_crt_dir("/", triple);
            }
            tc.sysroot = infer_sysroot_from_path(tc.crt_dir);
        }
        if (tc.crt_dir.empty()) {
            error = "could not find C startup files (crt1.o/Scrt1.o, crti.o)";
            error += tc.sysroot.empty() ? " for --linker-crt=compiler-rt"
                : " under sysroot '" + tc.sysroot + "'";
            return tc;
        }

        if (!shared_executable) {
            tc.crt1 = tc.crt_dir + (pie ? "/Scrt1.o" : "/crt1.o");
            if (!file_exists(tc.crt1)) {
                error = "requested " + std::string(pie ? "PIE" : "non-PIE")
                    + " link requires " + tc.crt1;
                return tc;
            }
        }
        tc.crti = tc.crt_dir + "/crti.o";
        tc.crtn = tc.crt_dir + "/crtn.o";
        if (!file_exists(tc.crti) || !file_exists(tc.crtn)) {
            error = "missing crti.o or crtn.o under " + tc.crt_dir;
            return tc;
        }

        tc.dynamic_linker = find_dynamic_linker(tc.sysroot, triple, tc.crt_dir);
        // The CRT inputs are already passed by path. A resource directory
        // outside an explicit sysroot must not supply unrelated libraries.
        if (crt_mode == "compiler-rt" && !strict_sysroot) {
            push_unique(tc.library_dirs, rt.lib_dir);
        }
        push_unique(tc.library_dirs, tc.crt_dir);
        for (const std::string &dir : sysroot_lib_dirs(tc.sysroot, triple)) {
            push_unique(tc.library_dirs, dir);
        }
        if (tc.sysroot.empty()) {
            append_standard_lib_dirs(tc.library_dirs, triple);
            for (const std::string &prefix : prefixes) {
                for (const std::string &dir : gcc_lib_dirs(prefix, triple)) {
                    push_unique(tc.library_dirs, dir);
                }
            }
        } else {
            tc.gcc_lib = find_adjacent_gcc_lib(tc.sysroot, triple, false);
            std::vector<std::string> gcc_dirs;
            push_gcc_lib_dirs(gcc_dirs, tc.gcc_lib);
            for (const auto &dir : gcc_dirs) {
                push_unique(tc.library_dirs, dir);
            }
            if (crt_mode == "lfortran") {
                tc.gcc_fallback = find_runtime_file_in_dirs("libgcc.a", gcc_dirs);
            }
            if (!tc.gcc_lib.empty() && !path_within(tc.gcc_lib, tc.sysroot)) {
                tc.prefix = gcc_prefix_of(tc.gcc_lib);
                // A matching GCC private directory can supply libstdc++.
                // An explicit sysroot must not expose every sibling library.
                if (!strict_sysroot) {
                    append_prefix_lib_dirs(tc.library_dirs, tc.prefix);
                }
            }
        }
        filter_existing_dirs(tc.library_dirs);
        if (!static_executable) {
            tc.runtime_libgcc_s = find_runtime_file_in_dirs("libgcc_s.so.1", tc.library_dirs);
        }
        return tc;
    }

    if (crt_mode == "lfortran" && !static_executable && !rt.builtins.empty()) {
        tc.nonshared_lib = runtime_library_dir + "/liblfortran_nonshared.a";
        if (!shared_executable) {
            tc.crt1 = runtime_library_dir + "/lfortran_crt1.o";
        }
        // Executables and shared libraries both need the .init and .fini
        // prologues and epilogues, and _init and _fini for DT_INIT and DT_FINI.
        tc.crti = runtime_library_dir + "/lfortran_crti.o";
        tc.crtn = runtime_library_dir + "/lfortran_crtn.o";
        if (llvm::sys::fs::is_regular_file(tc.nonshared_lib)
                && llvm::sys::fs::is_regular_file(tc.crti)
                && llvm::sys::fs::is_regular_file(tc.crtn)
                && (shared_executable || llvm::sys::fs::is_regular_file(tc.crt1))) {
            tc.runtime_libc = find_runtime_shared_lib(
                "libc.so.6", arch, reinterpret_cast<const void *>(&std::puts));
            const auto libc_dir = llvm::sys::path::parent_path(tc.runtime_libc).str();
            tc.dynamic_linker = find_dynamic_linker("", triple, libc_dir);
        }
    }
    // If the host has no usable interpreter, try the complete GCC toolchain
    // below rather than mixing its sysroot loader with the host's libc.
    if (!tc.runtime_libc.empty() && (shared_executable || !tc.dynamic_linker.empty())) {
        double (*sin_fn)(double) = &std::sin;
        tc.runtime_libm = find_runtime_shared_lib(
            "libm.so.6", arch, reinterpret_cast<const void *>(sin_fn));
        const std::string libc_dir = llvm::sys::path::parent_path(tc.runtime_libc).str();
        const std::string libm_dir = llvm::sys::path::parent_path(tc.runtime_libm).str();
        tc.host_nonshared_lib = find_libc_nonshared(tc.runtime_libc, arch);
        if (!tc.runtime_libm.empty() && file_exists(libm_dir + "/libmvec.so.1")) {
            tc.runtime_libmvec = libm_dir + "/libmvec.so.1";
        }
        if (file_exists(libc_dir + "/libpthread.so.0")) {
            tc.runtime_libpthread = libc_dir + "/libpthread.so.0";
        }
        if (file_exists(libc_dir + "/libdl.so.2")) {
            tc.runtime_libdl = libc_dir + "/libdl.so.2";
        }
        if (file_exists(libc_dir + "/librt.so.1")) {
            tc.runtime_librt = libc_dir + "/librt.so.1";
        }
        tc.use_runtime_so_libc = true;
        // Pixi launchers can expose the environment through PATH alone. Keep
        // the first matching GCC prefix for project libraries and RUNPATH,
        // even though compiler-rt supplies the startup objects.
        std::vector<std::string> gcc_dirs;
        for (const std::string &prefix : prefixes) {
            for (const std::string &dir : gcc_lib_dirs(prefix, triple)) {
                if (tc.prefix.empty() && has_gcc_crt(dir)) {
                    tc.prefix = prefix;
                }
                gcc_dirs.push_back(dir);
            }
        }
        append_prefix_lib_dirs(tc.library_dirs, tc.prefix);
        append_standard_lib_dirs(tc.library_dirs, triple);
        for (const std::string &dir : gcc_dirs) {
            push_unique(tc.library_dirs, dir);
        }
        // The fallback scripts search by soname. Also expose host glibc
        // libraries found by dladdr outside the usual library directories.
        push_unique(tc.library_dirs, libc_dir);
        push_unique(tc.library_dirs, libm_dir);
        filter_existing_dirs(tc.library_dirs);

        // Runtime DSO libgcc_s.so.1 (always present on Linux / conda libgcc,
        // no gcc/libgcc-devel needed) supplies _Unwind_Resume for C++ inputs
        // under --as-needed without adding DT_NEEDED to pure Fortran binaries.
        tc.runtime_libgcc_s = find_runtime_file_in_dirs("libgcc_s.so.1", tc.library_dirs);
        tc.gcc_fallback = find_runtime_file_in_dirs("libgcc.a", gcc_dirs);
        return tc;
    }

    // Static links need glibc startup and an unwinder. GCC also supplies a
    // fallback when the host runtime or compiler-rt is incomplete.
    tc = discover_gcc_elf_toolchain(triple, effective_sysroot, strict_sysroot, verbose, error);
    if (!error.empty()) {
        if (crt_mode == "lfortran" && !static_executable) {
            error = "could not find a usable host runtime with compiler-rt or a complete GCC toolchain: " + error;
        }
        return tc;
    }
    tc.use_gcc_libs = true;
    tc.crti = tc.crt_dir + "/crti.o";
    tc.crtn = tc.crt_dir + "/crtn.o";
    if (shared_executable) {
        tc.crtbegin = file_exists(tc.gcc_lib + "/crtbeginS.o")
            ? tc.gcc_lib + "/crtbeginS.o" : tc.gcc_lib + "/crtbegin.o";
        tc.crtend = file_exists(tc.gcc_lib + "/crtendS.o")
            ? tc.gcc_lib + "/crtendS.o" : tc.gcc_lib + "/crtend.o";
    } else if (static_executable) {
        tc.crt1 = tc.crt_dir + "/crt1.o";
        tc.crtbegin = file_exists(tc.gcc_lib + "/crtbeginT.o")
            ? tc.gcc_lib + "/crtbeginT.o" : tc.gcc_lib + "/crtbegin.o";
        tc.crtend = tc.gcc_lib + "/crtend.o";
    } else if (pie) {
        tc.crt1 = tc.crt_dir + "/Scrt1.o";
        tc.crtbegin = tc.gcc_lib + "/crtbeginS.o";
        tc.crtend = tc.gcc_lib + "/crtendS.o";
        if (!file_exists(tc.crt1) || !file_exists(tc.crtbegin) || !file_exists(tc.crtend)) {
            error = "requested PIE link requires Scrt1.o, crtbeginS.o, and crtendS.o under "
                + tc.crt_dir + " and " + tc.gcc_lib;
            return tc;
        }
    } else {
        tc.crt1 = tc.crt_dir + "/crt1.o";
        tc.crtbegin = tc.gcc_lib + "/crtbegin.o";
        tc.crtend = tc.gcc_lib + "/crtend.o";
    }
    if (!file_exists(tc.crti) || !file_exists(tc.crtn) || !file_exists(tc.crtbegin)
            || !file_exists(tc.crtend) || (!shared_executable && !file_exists(tc.crt1))) {
        error = "could not find every C startup file under "
            + tc.crt_dir + " and " + tc.gcc_lib;
        return tc;
    }
    if (static_executable) {
        tc.builtins_lib = rt.builtins;
    }
    return tc;
}

int link_elf(
        const std::vector<LinkInput> &inputs,
        const std::vector<std::string> &extra_objects,
        const std::string &outfile,
        const std::string &runtime_library_dir,
        const std::string &runtime_lib,
        bool static_executable, bool shared_executable, bool verbose,
        const std::vector<std::string> &extra_libs,
        const std::string &openmp_lib_dir, bool openmp,
        const std::string &triple,
        const std::string &linker_crt_arg,
        const std::string &explicit_sysroot,
        bool lto_o3) {
    // Clang, the previous default driver, links a normal executable as
    // non-PIE. A PIE link rejects objects compiled without -fPIC, which is
    // how C files beside the Fortran are usually built. --linker-arg=-pie still
    // selects a position-independent executable.
    std::string error;
    const ElfLinkerOptions link_opts = resolve_elf_linker_options(inputs,
        explicit_sysroot, !static_executable && !shared_executable, error);
    if (!error.empty()) {
        std::cerr << error << std::endl;
        return 10;
    }
    const bool pie = link_opts.pie;
    ElfToolchain tc = resolve_elf_toolchain(
        triple, runtime_library_dir, static_executable, shared_executable,
        pie, link_opts.library_dirs, linker_crt_arg, link_opts.sysroot, verbose, error);
    if (!error.empty()) {
        std::cerr << error << std::endl;
        return 10;
    }

    if (!static_executable && !shared_executable && tc.dynamic_linker.empty()) {
        std::cerr << "could not find the dynamic linker for " << triple << std::endl;
        return 10;
    }

    ArgList args;
    args.add("ld.lld");
    if (static_executable) {
        args.add("-static");
    } else if (shared_executable) {
        args.add("-shared");
    } else if (pie) {
        args.add("-pie");
        args.add("-dynamic-linker");
        args.add(tc.dynamic_linker);
    } else {
        args.add("-dynamic-linker");
        args.add(tc.dynamic_linker);
        args.add("-no-pie");
    }
    args.add("--eh-frame-hdr");
    args.add("-z");
    args.add("relro");
    args.add("-z");
    args.add("now");
    // GNU ld allows undefined symbols in shared libraries. LLD reports them
    // for executables unless asked not to, which rejects libraries the system
    // driver accepts.
    args.add("--allow-shlib-undefined");
    if (!tc.sysroot.empty()) {
        args.add("--sysroot=" + tc.sysroot);
    }
    args.add("-o");
    args.add(outfile);

    if (!shared_executable && !tc.crt1.empty()) {
        args.add(tc.crt1);
    }
    if (!tc.crti.empty()) {
        args.add(tc.crti);
    }
    if (!tc.crtbegin.empty()) {
        args.add(tc.crtbegin);
    }
    // The objects, libraries and linker arguments in command line order, so
    // that options such as --whole-archive apply to the inputs they precede
    for (const std::string &arg : link_opts.args) {
        args.add(arg);
    }
    for (const std::string &object : extra_objects) {
        args.add(object);
    }

    if (!static_executable) {
        args.add("-rpath");
        args.add(runtime_library_dir);
        std::vector<std::string> rpath_libs;
        if (!tc.explicit_sysroot_mode && !tc.prefix.empty() && tc.prefix != "/usr"
                && tc.prefix != "/usr/local") {
            for (const char *subdir : {"/lib", "/lib64"}) {
                std::string prefix_lib = tc.prefix + subdir;
                if (is_dir(prefix_lib)) {
                    push_unique(rpath_libs, prefix_lib);
                }
            }
        }
        if (!tc.explicit_sysroot_mode) {
            if (const char *conda = std::getenv("CONDA_PREFIX")) {
                if (conda[0] != '\0') {
                    std::string conda_lib = strip_trailing_slashes(conda) + "/lib";
                    if (is_dir(conda_lib)) {
                        push_unique(rpath_libs, conda_lib);
                    }
                }
            }
        }
        for (const std::string &dir : rpath_libs) {
            args.add("-rpath");
            args.add(dir);
            args.add("-rpath-link");
            args.add(dir);
        }
    }
    if (lto_o3) {
        args.add("--lto-O3");
    }
    // Mirror LLD's -L=/dir expansion for both archive and DSO probes.
    std::vector<std::string> dirs = link_opts.library_dirs;
    for (std::string &dir : dirs) {
        llvm::StringRef path = dir;
        if (path.consume_front("=")) {
            llvm::SmallString<128> resolved(tc.sysroot);
            llvm::sys::path::append(resolved, path);
            dir = resolved.str().str();
        }
    }
    if (openmp && !openmp_lib_dir.empty() && !tc.explicit_sysroot_mode) {
        args.add("-L" + openmp_lib_dir);
    }
    // LLD collects -L options before resolving libraries. Give forwarded
    // search paths priority over the compiler's automatic directories.
    for (const std::string &dir : tc.library_dirs) {
        args.add("-L" + dir);
    }
    // The directories above can hold another LFortran's runtime, such as a
    // distribution package in /usr/lib. Link this compiler's own runtime
    // by path so that a library search cannot pick a different one.
    const std::string runtime_path = runtime_library_path(
        runtime_library_dir, runtime_lib, static_executable);
    if (tc.explicit_sysroot_mode) {
        // An installed runtime can share its directory with host libraries.
        // Link only the LFortran runtime from that directory.
        args.add(runtime_path);
    } else {
        args.add("-L" + runtime_library_dir);
        if (tc.use_runtime_so_libc) {
            // Search the packaged soname aliases after user and system libraries.
            args.add("-L" + runtime_library_dir + "/crt/host-libs");
        }
        args.add(file_exists(runtime_path) ? runtime_path : "-l" + runtime_lib);
    }

    if (openmp) {
        const auto user_omp = std::find_if(dirs.begin(), dirs.end(), [&](const std::string &dir) {
            return (!static_executable && file_exists(dir + "/libomp.so"))
                || file_exists(dir + "/libomp.a");
        });
        if (!openmp_lib_dir.empty() && !static_executable
                && (user_omp == dirs.end() || llvm::sys::fs::equivalent(
                    *user_omp + "/libomp.so", openmp_lib_dir + "/libomp.so"))) {
            args.add("-rpath");
            args.add(openmp_lib_dir);
        }
        // A discovered OpenMP directory can also contain a host libc.
        // Keep it out of the general search path for explicit sysroots.
        if (!tc.explicit_sysroot_mode || user_omp != dirs.end() || openmp_lib_dir.empty()) {
            args.add("-lomp");
        } else if (!static_executable && file_exists(openmp_lib_dir + "/libomp.so")) {
            args.add(openmp_lib_dir + "/libomp.so");
        } else if (file_exists(openmp_lib_dir + "/libomp.a")) {
            args.add(openmp_lib_dir + "/libomp.a");
        } else {
            args.add("-lomp");
        }
    }
    for (const std::string &library : extra_libs) {
        if (library == "-lrt" && !static_executable && tc.use_runtime_so_libc) {
            args.add("--push-state");
            args.add("--as-needed");
            add_lib_if_present(args, dirs, "rt", false, tc.runtime_librt);
            args.add("--pop-state");
        } else {
            args.add(library);
        }
    }

    if (!tc.builtins_lib.empty()) {
        args.add(runtime_library_dir + "/liblfortran_runtime_div.a");
    }
    auto add_dynamic_builtins = [&]() {
        args.add(tc.builtins_lib);
        // Mixed GCC objects can need static-only helpers such as __morestack.
        // Search the matching archive only after compiler-rt, if installed.
        if (linker_crt_arg != "compiler-rt" && has_static_library(dirs, "gcc")) {
            args.add("-l:libgcc.a");
        } else if (!tc.gcc_fallback.empty()) {
            args.add(tc.gcc_fallback);
        }
    };
    if (static_executable) {
        // Only LLD can tell whether an explicit archive or script already
        // supplies libc or the unwinder, so let it diagnose missing symbols.
        dirs.insert(dirs.end(), tc.library_dirs.begin(), tc.library_dirs.end());
        args.add("--start-group");
        add_lib_if_present(args, dirs, "m", true);
        add_lib_if_present(args, dirs, "pthread", true);
        add_lib_if_present(args, dirs, "dl", true);
        if (!tc.builtins_lib.empty()) {
            args.add(tc.builtins_lib);
        }
        if (tc.use_gcc_libs) {
            add_lib_if_present(args, dirs, "gcc", true);
            add_lib_if_present(args, dirs,
                has_static_library(dirs, "gcc_eh") ? "gcc_eh" : "unwind", true);
        } else {
            add_lib_if_present(args, dirs, "unwind", true);
            add_lib_if_present(args, dirs, "gcc_eh", true);
        }
        add_lib_if_present(args, dirs, "c", true);
        args.add("--end-group");
    } else if (tc.use_runtime_so_libc) {
        add_dynamic_builtins();
        // Keep implicit -l requests overridable by user libraries and
        // linker scripts without requiring development files on the host.
        add_lib_if_present(args, dirs, "m", false, tc.runtime_libm);
        args.add("--as-needed");
        add_lib_if_present(args, dirs, "mvec", false, tc.runtime_libmvec);
        add_lib_if_present(args, dirs, "pthread", false, tc.runtime_libpthread);
        add_lib_if_present(args, dirs, "dl", false, tc.runtime_libdl);
        add_gcc_s(args, dirs, tc.runtime_libgcc_s);
        args.add("--no-as-needed");
        args.add("--start-group");
        add_lib_if_present(args, dirs, "c", false, tc.runtime_libc);
        if (!tc.host_nonshared_lib.empty()) {
            args.add(tc.host_nonshared_lib);
        }
        // Resolve native symbols first, including the stat family on glibc 2.33+.
        args.add(tc.nonshared_lib);
        if (!tc.dynamic_linker.empty()) {
            // glibc's libc.so script exposes loader symbols such as __tls_get_addr
            // on demand. Use the same loader as the executable's interpreter.
            args.add("--push-state");
            args.add("--as-needed");
            args.add(tc.dynamic_linker);
            args.add("--pop-state");
        }
        args.add("--end-group");
    } else {
        auto library_dirs = dirs;
        library_dirs.insert(library_dirs.end(), tc.library_dirs.begin(), tc.library_dirs.end());
        add_lib_if_present(args, library_dirs, "m", false);
        add_lib_if_present(args, library_dirs, "pthread", false);
        add_lib_if_present(args, library_dirs, "dl", false);
        if (!tc.builtins_lib.empty()) {
            add_dynamic_builtins();
            // A toolchain libgcc_s.so script can pull in -lgcc. Prefer the
            // runtime DSO over such scripts, but not over a user library.
            args.add("--as-needed");
            add_gcc_s(args, dirs, tc.runtime_libgcc_s);
            args.add("--no-as-needed");
            args.add("-lc");
            args.add(tc.builtins_lib);
        } else {
            args.add("-lgcc");
            args.add("--as-needed");
            args.add("-lgcc_s");
            args.add("--no-as-needed");
            args.add("-lc");
            args.add("-lgcc");
            args.add("--as-needed");
            args.add("-lgcc_s");
            args.add("--no-as-needed");
        }
    }
    if (!tc.crtend.empty()) {
        args.add(tc.crtend);
    }
    if (!tc.crtn.empty()) {
        args.add(tc.crtn);
    }

    if (verbose) {
        std::cout << args.command() << std::endl;
    }
    std::vector<const char *> pointers = args.pointers();
    int status = invoke_elf_link(pointers);
    if (status != 0) {
        std::cerr << "The built-in LLD linker failed." << std::endl;
        return 10;
    }
    return 0;
}

#else

// The first line `command` prints, or "" if it fails.
std::string first_output_line(const std::string &command) {
    FILE *pipe = popen(command.c_str(), "r");
    if (pipe == nullptr) {
        return "";
    }
    char buffer[4096];
    std::string line;
    if (fgets(buffer, sizeof(buffer), pipe) != nullptr) {
        line = buffer;
    }
    if (pclose(pipe) != 0) {
        return "";
    }
    while (!line.empty() && (line.back() == '\n' || line.back() == '\r')) {
        line.pop_back();
    }
    return line;
}

// The SDK that Apple's compiler driver would use: SDKROOT, then the one
// xcrun selects (which follows xcode-select), then the usual install paths.
std::string find_macos_sdk() {
    if (const char *sdkroot = std::getenv("SDKROOT")) {
        if (is_dir(sdkroot)) {
            return sdkroot;
        }
    }
    std::string sdk = first_output_line("xcrun --sdk macosx --show-sdk-path 2>/dev/null");
    if (!sdk.empty() && is_dir(sdk)) {
        return sdk;
    }
    for (const char *path : {
            "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
            "/Applications/Xcode.app/Contents/Developer/Platforms/"
                "MacOSX.platform/Developer/SDKs/MacOSX.sdk"}) {
        if (is_dir(path)) {
            return path;
        }
    }
    return "";
}

// The SDK version recorded in the executable, such as "26.2".
std::string macos_sdk_version(const std::string &sdk) {
    auto buffer = llvm::MemoryBuffer::getFile(sdk + "/SDKSettings.json");
    if (!buffer) {
        return "";
    }
    llvm::Expected<llvm::json::Value> value
        = llvm::json::parse((*buffer)->getBuffer());
    if (!value) {
        llvm::consumeError(value.takeError());
        return "";
    }
    if (const llvm::json::Object *object = value->getAsObject()) {
        if (auto version = object->getString("Version")) {
            return version->str();
        }
    }
    return "";
}

int invoke_macho_link(const std::vector<const char *> &arguments) {
#if LLVM_VERSION_MAJOR >= 17
    const ::lld::DriverDef drivers[] = {
        {::lld::Darwin, &::lld::macho::link},
    };
    ::lld::Result result = ::lld::lldMain(
        arguments, llvm::outs(), llvm::errs(), drivers);
    return result.retCode;
#else
    // CMake enables the Mach-O port from LLVM 15 on.
    bool ok = ::lld::macho::link(arguments, llvm::outs(), llvm::errs(),
        /*exitEarly=*/false, /*disableOutput=*/false);
    return ok ? 0 : 1;
#endif
}

int link_macho(
        const std::vector<LinkInput> &inputs,
        const std::vector<std::string> &extra_objects,
        const std::string &outfile,
        const std::string &runtime_library_dir,
        const std::string &runtime_lib,
        bool static_executable, bool shared_executable, bool verbose,
        const std::vector<std::string> &extra_libs,
        const std::string &openmp_lib_dir, bool openmp,
        const std::string &triple, bool lto_o3) {
    std::string sdk = find_macos_sdk();
    if (sdk.empty()) {
        std::cerr << "could not find the macOS SDK. Set SDKROOT or install "
            "the Xcode Command Line Tools" << std::endl;
        return 10;
    }
    // The same release recorded in the object files. An explicit
    // MACOSX_DEPLOYMENT_TARGET is already part of `triple`; otherwise this
    // is the version the triple implies, which is Apple clang's default.
    std::string min_version = LCompilers::macos_platform_version(triple);
    if (min_version.empty()) {
        std::cerr << "could not determine the macOS deployment target from '"
            << triple << "'" << std::endl;
        return 10;
    }
    std::string sdk_version = macos_sdk_version(sdk);
    if (sdk_version.empty()) {
        sdk_version = min_version;
    }
    std::string arch = arch_of(triple);

    // The arguments Apple's clang passes to ld64. A macOS executable is
    // always dynamically linked against libSystem, so a static link (which
    // only selects the static Fortran runtime) is an ordinary link here.
    ArgList args;
    args.add("ld64.lld");
    args.add("-arch");
    args.add(arch == "aarch64" ? "arm64" : arch);
    args.add("-platform_version");
    args.add("macos");
    args.add(min_version);
    args.add(sdk_version);
    args.add("-syslibroot");
    args.add(sdk);
    if (shared_executable) {
        args.add("-dylib");
    }
    args.add("-o");
    args.add(outfile);
    // The objects, libraries and linker arguments in command line order.
    // ld64 searches each -l in all -L directories, wherever they are given.
    for (const std::string &arg : ordered_linker_args(inputs)) {
        args.add(arg);
    }
    for (const std::string &object : extra_objects) {
        args.add(object);
    }
    if (openmp && !openmp_lib_dir.empty()) {
        args.add("-L" + openmp_lib_dir);
    }
    args.add("-L" + runtime_library_dir);
    if (is_dir("/usr/local/lib")) {
        args.add("-L/usr/local/lib");
    }
    args.add("-rpath");
    args.add(runtime_library_dir);
    if (lto_o3) {
        args.add("--lto-O3");
    }
    // The directories above (such as a discovered OpenMP directory or
    // /usr/local/lib) can hold another LFortran's runtime. Link this
    // compiler's own runtime by path so that a library search cannot pick
    // a different one.
    const std::string runtime_path = runtime_library_path(
        runtime_library_dir, runtime_lib, static_executable);
    args.add(file_exists(runtime_path) ? runtime_path : "-l" + runtime_lib);
    args.add("-lm");
    if (openmp) {
        if (!openmp_lib_dir.empty()) {
            args.add("-rpath");
            args.add(openmp_lib_dir);
        }
        args.add("-lomp");
    }
    for (const std::string &library : extra_libs) {
        args.add(library);
    }
    args.add("-lSystem");

    if (verbose) {
        std::cout << args.command() << std::endl;
    }
    std::vector<const char *> pointers = args.pointers();
    int status = invoke_macho_link(pointers);
    if (status != 0) {
        std::cerr << "The built-in LLD linker failed." << std::endl;
        return 10;
    }
    return 0;
}

#endif

} // namespace

bool lld_selected(const std::string &triple, const std::string &host_triple,
        const std::string &requested_linker) {
    if (!requested_linker.empty() && requested_linker != "lld") {
        return false;
    }
#ifdef __APPLE__
    if (triple.find("darwin") == std::string::npos
            && triple.find("macos") == std::string::npos) {
        return false;
    }
#else
    if (triple.find("linux") == std::string::npos) {
        return false;
    }
#endif
    std::string arch = arch_of(triple);
    if (arch.empty() || arch != arch_of(host_triple)) {
        return false;
    }
    return true;
}

int link_with_lld(
        const std::vector<LinkInput> &inputs,
        const std::vector<std::string> &extra_objects,
        const std::string &outfile,
        const std::string &runtime_library_dir,
        const std::string &runtime_lib,
        bool static_executable, bool shared_executable, bool verbose,
        const std::vector<std::string> &extra_libs,
        const std::string &openmp_lib_dir, bool openmp,
        const std::string &triple,
        const std::string &linker_crt,
        const std::string &sysroot,
        bool lto_o3) {
    // Link-only invocations (e.g. `lfortran -flto a.o b.o -o prog`) do not
    // construct an LLVMEvaluator, so initialize the native target before LLD
    // runs LTO code generation on LLVM bitcode inputs.
    llvm::InitializeNativeTarget();
    llvm::InitializeNativeTargetAsmPrinter();
    llvm::InitializeNativeTargetAsmParser();
#ifdef __APPLE__
    if (!linker_crt.empty()) {
        std::cerr << "error: --linker-crt=" << linker_crt
            << " is only supported with the built-in Linux ELF LLD linker"
            << std::endl;
        return 10;
    }
    if (!sysroot.empty()) {
        std::cerr << "error: --sysroot=" << sysroot
            << " is only supported with the built-in Linux ELF LLD linker"
            << std::endl;
        return 10;
    }
    return link_macho(inputs, extra_objects, outfile,
        runtime_library_dir, runtime_lib, static_executable,
        shared_executable, verbose, extra_libs, openmp_lib_dir, openmp,
        triple, lto_o3);
#else
    return link_elf(inputs, extra_objects, outfile,
        runtime_library_dir, runtime_lib, static_executable,
        shared_executable, verbose, extra_libs, openmp_lib_dir, openmp,
        triple, linker_crt, sysroot, lto_o3);
#endif
}

#endif
