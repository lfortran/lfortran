#ifndef LFORTRAN_LINK_INPUT_H
#define LFORTRAN_LINK_INPUT_H

#include <initializer_list>
#include <string>
#include <vector>

namespace LCompilers {

// An input of the link in command line order: an object, archive or other
// file, a library directory (`-L`), a library (`-l`) or an argument for the
// linker itself (`--linker-arg`)
struct LinkInput {
    enum class Kind {
        File,
        LibraryDir,
        Library,
        LinkerArg,
    };
    Kind kind;
    std::string value;
};

// Whether the linker argument `arg` is an option that takes the next linker
// argument as its operand in both GNU ld and LLD, other than the library and
// sysroot paths (see `linker_path_option_takes_operand`) and `-G` (see
// `is_gpsize_operand`)
inline bool linker_option_takes_operand(const std::string &arg) {
    // The options with a one letter name, and `-dT`
    for (const char *option : {"-a", "-A", "-b", "-c", "-dT", "-e", "-f",
            "-F", "-h", "-I", "-l", "-m", "-o", "-O", "-P", "-R", "-T",
            "-u", "-y", "-Y", "-z"}) {
        if (arg == option) return true;
    }
    if (arg.size() < 3 || arg[0] != '-') return false;
    // A longer name can follow one dash or two, but `-o` takes the rest of
    // `-output`
    std::string name = arg.substr(arg[1] == '-' ? 2 : 1);
    if (name.empty() || (arg[1] != '-' && name[0] == 'o')) return false;
    for (const char *option : {"android-memtag-mode", "architecture",
            "assert", "audit", "auxiliary", "call-graph-ordering-file",
            "chroot", "compress-debug-sections", "compress-sections",
            "default-script", "defsym", "depaudit", "dependency-file",
            "dynamic-linker", "dynamic-list", "entry",
            "error-handling-script", "error-limit", "exclude-libs",
            "export-dynamic-symbol", "export-dynamic-symbol-list", "filter",
            "fini", "format", "gpsize", "hash-style",
            "ignore-unresolved-symbol", "image-base", "in-implib", "init",
            "irpgo-profile", "just-symbols", "keep-unique", "library",
            "load-pass-plugin", "lto-known-safe-vtables", "Map",
            "mips-got-size", "mllvm", "mri-script", "oformat",
            "opt-remarks-filename", "opt-remarks-format",
            "opt-remarks-hotness-threshold", "opt-remarks-passes",
            "orphan-handling", "out-implib", "output", "pack-dyn-relocs",
            "plugin", "plugin-opt", "print-symbol-order", "remap-inputs",
            "remap-inputs-file", "reproduce", "require-defined",
            "retain-symbols-file", "rpath", "rpath-link", "rsp-quoting",
            "script", "section-ordering-file", "section-start",
            "shuffle-sections", "soname", "sort-section",
            "spare-dynamic-tags", "split-stack-adjust-size",
            "symbol-ordering-file", "target2", "task-link", "Tbss", "Tdata",
            "thinlto-cache-policy", "thinlto-distributor-arg",
            "thinlto-remote-compiler-arg", "threads",
            "time-trace-granularity", "Tldata-segment", "trace-symbol",
            "Trodata-segment", "Ttext", "Ttext-segment", "undefined",
            "undefined-glob", "unresolved-symbols",
            "version-exports-section", "version-script",
            "warn-backrefs-exclude", "why-live", "wrap"}) {
        if (name == option) return true;
    }
    return false;
}

// Whether the linker argument `arg` is a library or sysroot path option that
// takes the next linker argument as its operand
inline bool linker_path_option_takes_operand(const std::string &arg) {
    return arg == "-L" || arg == "--library-path" || arg == "-library-path"
        || arg == "--sysroot" || arg == "-sysroot";
}

// Whether the linker argument `next` after `-G` is its size. GNU ld takes
// the next argument as the size only if it begins with a digit; otherwise
// `-G` alone links a shared object. LLD always takes the next argument.
inline bool is_gpsize_operand(const std::string &next) {
    return !next.empty() && next[0] >= '0' && next[0] <= '9';
}

// A path as one argument of a command run by system(), which may contain
// spaces or other characters of the shell: a temporary file is in TMPDIR,
// e.g. C:\Users\First Last\...\Temp
inline std::string quote_path(const std::string &path)
{
#ifdef _WIN32
    // cmd.exe; a Windows path cannot contain '"'
    return "\"" + path + "\"";
#else
    // sh expands '$' and '`' inside double quotes, but nothing inside single
    // quotes; a single quote becomes '\''
    std::string quoted = "'";
    for (char c : path) {
        if (c == '\'') {
            quoted += "'\\''";
        } else {
            quoted += c;
        }
    }
    return quoted + "'";
#endif
}

// The link inputs as arguments of a compiler driver run by system(), in
// command line order, or only the files if `files_only`. A linker argument
// with a comma cannot follow -Wl, which splits at commas.
inline std::string driver_link_args(const std::vector<LinkInput> &inputs,
    bool files_only=false)
{
    std::string cmd;
    for (const LinkInput &input : inputs) {
        switch (input.kind) {
            case LinkInput::Kind::File:
                cmd += " " + quote_path(input.value);
                break;
            case LinkInput::Kind::LibraryDir:
                if (!files_only) cmd += " " + quote_path("-L" + input.value);
                break;
            case LinkInput::Kind::Library:
                if (!files_only) cmd += " " + quote_path("-l" + input.value);
                break;
            case LinkInput::Kind::LinkerArg:
                if (files_only) {
                    break;
                }
                if (input.value.find(',') == std::string::npos) {
                    cmd += " " + quote_path("-Wl," + input.value);
                } else {
                    cmd += " -Xlinker " + quote_path(input.value);
                }
                break;
        }
    }
    return cmd;
}

// The inputs of a WebAssembly link by clang or emcc in command line order,
// then the runtime object `runtime`
inline std::string wasm_link_args(const std::vector<LinkInput> &inputs,
    const std::string &runtime)
{
    return driver_link_args(inputs) + " " + runtime;
}

// The inputs of an MSVC link in command line order: `-L` becomes
// `/LIBPATH:`, `-lname` becomes `name.lib`, and the linker arguments are
// passed as they are
inline std::string msvc_link_args(const std::vector<LinkInput> &inputs)
{
    std::string cmd;
    for (const LinkInput &input : inputs) {
        switch (input.kind) {
            case LinkInput::Kind::File:
            case LinkInput::Kind::LinkerArg:
                cmd += quote_path(input.value) + " ";
                break;
            case LinkInput::Kind::LibraryDir:
                cmd += "/LIBPATH:" + quote_path(input.value) + " ";
                break;
            case LinkInput::Kind::Library: {
                const std::string suffix = ".lib";
                bool has_suffix = input.value.size() >= suffix.size()
                    && input.value.compare(input.value.size() - suffix.size(),
                        suffix.size(), suffix) == 0;
                cmd += quote_path(has_suffix ? input.value
                    : input.value + suffix) + " ";
                break;
            }
        }
    }
    return cmd;
}

} // namespace LCompilers

#endif
