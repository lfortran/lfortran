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

// Whether the linker argument `arg` is a common GNU ld or LLD option that
// takes the next linker argument as its operand, other than the library and
// sysroot paths (see `linker_path_option_takes_operand`)
inline bool linker_option_takes_operand(const std::string &arg) {
    for (const char *option : {"-rpath", "--rpath", "-rpath-link",
            "--rpath-link", "-R", "-T", "--script", "-l", "--library", "-z",
            "-u", "--undefined", "-soname", "--soname", "-h", "-m", "-e",
            "--entry", "-o", "--output", "--dynamic-linker",
            "-dynamic-linker", "--version-script", "--defsym", "--wrap"}) {
        if (arg == option) return true;
    }
    return false;
}

// Whether the linker argument `arg` is a library or sysroot path option that
// takes the next linker argument as its operand
inline bool linker_path_option_takes_operand(const std::string &arg) {
    return arg == "-L" || arg == "--library-path" || arg == "-library-path"
        || arg == "--sysroot" || arg == "-sysroot";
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

// The inputs of a WebAssembly link by clang or emcc: the files, then the
// runtime object `runtime`, then the linker arguments, each in command line
// order
inline std::string wasm_link_args(const std::vector<LinkInput> &inputs,
    const std::string &runtime)
{
    std::string cmd = driver_link_args(inputs, true) + " " + runtime;
    for (const LinkInput &input : inputs) {
        if (input.kind == LinkInput::Kind::LinkerArg) {
            cmd += driver_link_args({input});
        }
    }
    return cmd;
}

} // namespace LCompilers

#endif
