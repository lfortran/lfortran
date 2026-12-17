#ifndef LFORTRAN_LINK_INPUT_H
#define LFORTRAN_LINK_INPUT_H

#include <initializer_list>
#include <string>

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

} // namespace LCompilers

#endif
