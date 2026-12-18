#ifndef LFORTRAN_LINK_INPUT_H
#define LFORTRAN_LINK_INPUT_H

#include <algorithm>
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

// The options of GNU ld that take an operand and that the linker argument
// `arg` may abbreviate, as `--name`: GNU ld 2.46.1 takes a unique prefix of
// a long name after one dash or two (`getopt_long_only`), and a prefix of
// the names that need two dashes only after two dashes and if no other long
// name has this prefix (ld/lexsup.c, ld/emultempl/elf.em). LLD does not take
// abbreviations.
inline std::vector<std::string> linker_option_abbreviations(
        const std::string &arg) {
    std::vector<std::string> abbreviated;
    if (arg.size() < 2 || arg[0] != '-' || arg == "--"
            || arg.find('=') != std::string::npos) {
        return abbreviated;
    }
    bool two_dashes = arg[1] == '-';
    std::string name = arg.substr(two_dashes ? 2 : 1);
    // The options that need two dashes: after one dash, `-o` takes the rest
    // of `-output`
    const std::initializer_list<const char *> two_dash_options = {
        "architecture", "export-dynamic-symbol", "export-dynamic-symbol-list",
        "format", "mri-script", "oformat", "output"};
    const std::initializer_list<const char *> options = {"assert", "audit",
        "auxiliary", "compress-debug-sections", "ctf-share-types",
        "default-script", "defsym", "depaudit", "dependency-file", "dT",
        "dynamic-linker", "dynamic-list", "entry", "error-handling-script",
        "exclude-libs", "filter", "fini", "flto-partition", "fuse-ld",
        "gpsize", "hash-size", "hash-style", "ignore-unresolved-symbol",
        "image-base", "init", "just-symbols", "library", "library-path",
        "Map", "max-cache-size", "orphan-handling", "out-implib", "plugin",
        "plugin-opt", "remap-inputs", "remap-inputs-file", "require-defined",
        "retain-symbols-file", "rpath", "rpath-link", "script",
        "section-ordering-file", "section-start", "soname", "sort-section",
        "spare-dynamic-tags", "sysroot", "task-link", "Tbss", "Tdata",
        "Tldata-segment", "trace-symbol", "Trodata-segment", "Ttext",
        "Ttext-segment", "undefined", "unresolved-symbols",
        "version-exports-section", "version-script", "wrap"};
    // The options without an operand whose names are a prefix of one above
    const std::initializer_list<const char *> exact_options = {"dy",
        "export-dynamic", "flto", "trace", "version"};
    // GNU ld rewrites `-l<name>` to `--library=<name>`
    if (name.empty() || (!two_dashes && name[0] == 'l')) return abbreviated;
    // The options with a one letter name
    const std::string letters = "AEFGILMNOPRSTVXYabcdefghilmnoqrstuvwxyz";
    if (!two_dashes && name.size() == 1
            && letters.find(name[0]) != std::string::npos) {
        return abbreviated;
    }
    auto is_prefix = [&](const char *option) {
        std::string full = option;
        return full.size() > name.size()
            && full.compare(0, name.size(), name) == 0;
    };
    for (auto list : {options, two_dash_options, exact_options}) {
        for (const char *option : list) {
            if (name == option) return abbreviated;
        }
    }
    bool one_dash_prefix = false;
    for (auto list : {options, exact_options}) {
        for (const char *option : list) {
            if (is_prefix(option)) one_dash_prefix = true;
        }
    }
    for (const char *option : options) {
        if (is_prefix(option)) {
            abbreviated.push_back(std::string("--") + option);
        }
    }
    if (two_dashes && !one_dash_prefix) {
        for (const char *option : two_dash_options) {
            if (is_prefix(option)) {
                abbreviated.push_back(std::string("--") + option);
            }
        }
    }
    std::sort(abbreviated.begin(), abbreviated.end());
    return abbreviated;
}

// Whether a linker option takes the next linker argument as its operand
enum class LinkerOperand {
    // In no linker
    None,
    // In every linker, or the link fails
    Next,
    // In some linkers, while others silently take the next argument for an
    // option or a file
    Possible,
};

// Whether the linker argument `arg` is an option that takes the next linker
// argument as its operand in GNU ld 2.46.1 or LLD 11 to 21, other than the
// library and sysroot paths (see `linker_path_option_takes_operand`) and `-G`
// (see `is_gpsize_operand`)
inline LinkerOperand linker_option_operand(const std::string &arg) {
    // The options with a one letter name, and `-dT`
    for (const char *option : {"-a", "-A", "-b", "-c", "-dT", "-e", "-f",
            "-F", "-h", "-I", "-l", "-m", "-o", "-O", "-P", "-R", "-T",
            "-u", "-y", "-Y", "-z"}) {
        if (arg == option) return LinkerOperand::Next;
    }
    bool two_dashes = arg.size() > 1 && arg[0] == '-' && arg[1] == '-';
    std::string name = arg.size() < 3 || arg[0] != '-' ? ""
        : arg.substr(two_dashes ? 2 : 1);
    bool listed = false;
    for (const char *option : {"android-memtag-mode", "architecture",
            "assert", "audit", "auxiliary", "call-graph-ordering-file",
            "chroot", "compress-debug-sections", "compress-sections",
            "ctf-share-types", "default-script", "defsym", "depaudit",
            "dependency-file", "dynamic-linker", "dynamic-list", "entry",
            "error-handling-script", "error-limit", "exclude-libs",
            "export-dynamic-symbol", "export-dynamic-symbol-list", "filter",
            "fini", "flto-partition", "format", "fuse-ld", "gpsize",
            "hash-size", "hash-style", "ignore-unresolved-symbol",
            "image-base", "in-implib", "init", "irpgo-profile",
            "just-symbols", "keep-unique", "library", "load-pass-plugin",
            "lto-known-safe-vtables", "Map", "max-cache-size",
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
        if (name == option) listed = true;
    }
    if (listed && two_dashes) return LinkerOperand::Next;
    if (listed) {
        // After one dash, these names take the next argument in each linker
        for (const char *option : {"auxiliary", "compress-debug-sections",
                "defsym", "dynamic-linker", "dynamic-list", "entry",
                "exclude-libs", "filter", "fini", "hash-style", "init",
                "just-symbols", "library", "Map", "orphan-handling", "plugin",
                "retain-symbols-file", "rpath", "rpath-link", "script",
                "section-start", "soname", "sort-section", "Tbss", "Tdata",
                "trace-symbol", "Ttext", "Ttext-segment", "undefined",
                "unresolved-symbols", "version-script", "wrap"}) {
            if (name == option) return LinkerOperand::Next;
        }
        // Each linker takes the rest of `-output` for the operand of `-o`
        if (name[0] == 'o' && name != "out-implib") {
            return LinkerOperand::None;
        }
        // A linker takes the others for a one letter option with the rest
        // attached, as GNU ld takes `-format` for `-f ormat`, or needs two
        // dashes, while another takes the next argument
        return LinkerOperand::Possible;
    }
    if (!linker_option_abbreviations(arg).empty()) {
        return LinkerOperand::Possible;
    }
    return LinkerOperand::None;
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
