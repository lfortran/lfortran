#ifndef LFORTRAN_LINK_INPUT_H
#define LFORTRAN_LINK_INPUT_H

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

} // namespace LCompilers

#endif
