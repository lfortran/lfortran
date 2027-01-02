#ifndef LFORTRAN_LLD_LINKER_H
#define LFORTRAN_LLD_LINKER_H

#include <string>
#include <vector>

#include "link_input.h"

#ifdef HAVE_LFORTRAN_LLD

// The built-in linker is LLD, linked into the lfortran binary: its ELF port
// on Linux and its Mach-O port on macOS. `triple` is the code-generation
// target, which must be the host's platform and architecture. An empty
// `requested_linker` selects it; `lld` selects it explicitly; `clang` and
// `gcc` keep the external driver.
bool lld_selected(const std::string &triple, const std::string &host_triple,
        const std::string &requested_linker);

// Link `inputs` into `outfile`, keeping their order. The `File` inputs are
// objects, archives or shared libraries. Returns 0 on success.
int link_with_lld(
        const std::vector<LCompilers::LinkInput> &inputs,
        const std::vector<std::string> &extra_objects,
        const std::string &outfile,
        const std::string &runtime_library_dir,
        const std::string &runtime_lib,
        bool static_executable, bool shared_executable, bool verbose,
        const std::vector<std::string> &extra_libs,
        const std::string &openmp_lib_dir, bool openmp,
        const std::string &triple,
        const std::string &linker_crt = "",
        const std::string &sysroot = "",
        bool lto_o3 = false);

#else

inline bool lld_selected(const std::string &/*triple*/,
        const std::string &/*host_triple*/,
        const std::string &/*requested_linker*/) {
    return false;
}

#endif

#endif
