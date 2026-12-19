#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif // NOMINMAX
#include <windows.h>
#endif

#include <config.h>

#include <algorithm>
#include <iostream>
#include <filesystem>
#include <fstream>
#include <regex>

#include <bin/tpl/whereami/whereami.h>

#include <libasr/exception.h>
#include <lfortran/utils.h>
#include <libasr/string_utils.h>

namespace LCompilers::LFortran {

ExecutionMode execution_mode;
std::string lfortran_exec_path_dir;

void get_executable_path(std::string &executable_path, int &dirname_length)
{
#ifdef HAVE_WHEREAMI
    int length;

    length = wai_getExecutablePath(NULL, 0, &dirname_length);
    if (length > 0) {
        std::string path(length+1, '\0');
        wai_getExecutablePath(&path[0], length, &dirname_length);
        executable_path = path;
        if (executable_path[executable_path.size()-1] == '\0') {
            executable_path = executable_path.substr(0,executable_path.size()-1);
        }
    } else {
        throw LCompilersException("Cannot determine executable path.");
    }
#else
    executable_path = "src/bin/lfortran.js";
    dirname_length = 7;
#endif
}

void set_exec_path_and_mode(std::string &executable_path, int &dirname_length) {
    lfortran_exec_path_dir = executable_path.substr(0, dirname_length);

    if (   endswith(lfortran_exec_path_dir, "src/bin")
        || endswith(lfortran_exec_path_dir, "src\\bin")
        || endswith(lfortran_exec_path_dir, "SRC\\BIN")) {
        // Development version
        execution_mode = ExecutionMode::LFortranDevelopment;
    } else if (endswith(lfortran_exec_path_dir, "src/lfortran/tests") ||
               endswith(to_lower(lfortran_exec_path_dir), "src\\lfortran\\tests")) {
        // CTest Tests
        execution_mode = ExecutionMode::LFortranCtest;
    } else {
        // Installed version
        execution_mode = ExecutionMode::LFortranInstalled;
    }
}

std::string get_installed_prefix()
{
    if (execution_mode != ExecutionMode::LFortranInstalled) {
        return "";
    }
    std::filesystem::path dir(lfortran_exec_path_dir);
    if (!dir.is_absolute() || dir.filename() != "bin"
            || dir.parent_path() == dir.root_path()) {
        return "";
    }
    return dir.parent_path().string();
}

std::string get_runtime_library_dir()
{
#ifdef HAVE_BUILD_TO_WASM
    return "asset_dir";
#endif
#ifdef __EMSCRIPTEN__
    // JupyterLite (xlfortran): empack mounts $PREFIX at / in the VFS,
    // so runtime .mod files installed to $PREFIX/lib end up at /lib.
    return "/lib";
#endif
    char *env_p = std::getenv("LFORTRAN_RUNTIME_LIBRARY_DIR");
    if (env_p) return env_p;

    switch (execution_mode)
    {
        case ExecutionMode::LFortranDevelopment:
            return lfortran_exec_path_dir + "/../runtime";
        case ExecutionMode::LFortranCtest:
            return lfortran_exec_path_dir + "/../../runtime";
        case ExecutionMode::LFortranInstalled:
            return lfortran_exec_path_dir + "/" + CMAKE_INSTALL_LIBDIR_RELATIVE;
        default:
            return "";
    }
}

std::string get_runtime_library_header_dir()
{
    char *env_p = std::getenv("LFORTRAN_RUNTIME_LIBRARY_HEADER_DIR");
    if (env_p) return env_p;

    return lfortran_exec_path_dir + "/" + CMAKE_INSTALL_INCLUDEDIR_RELATIVE + "/lfortran/impure";
}

std::string get_runtime_library_c_header_dir()
{
    char *env_p = std::getenv("LFORTRAN_RUNTIME_LIBRARY_HEADER_DIR");
    if (env_p) return env_p;

    switch (execution_mode)
    {
        case ExecutionMode::LFortranDevelopment:
            return lfortran_exec_path_dir + "/../libasr/runtime";
        case ExecutionMode::LFortranCtest:
            return lfortran_exec_path_dir + "/../../libasr/runtime";
        case ExecutionMode::LFortranInstalled:
            return lfortran_exec_path_dir + "/" + CMAKE_INSTALL_INCLUDEDIR_RELATIVE + "/lfortran/impure";
        default:
            return "";
    }
}

std::string get_c_include_dir()
{
    switch (execution_mode)
    {
        case ExecutionMode::LFortranDevelopment:
            return lfortran_exec_path_dir + "/../libasr/runtime";
        case ExecutionMode::LFortranCtest:
            return lfortran_exec_path_dir + "/../../libasr/runtime";
        case ExecutionMode::LFortranInstalled:
            return lfortran_exec_path_dir + "/" + CMAKE_INSTALL_INCLUDEDIR_RELATIVE + "/lfortran";
        default:
            return "";
    }
}

std::string get_dwarf_scripts_dir()
{
    char *env_p = std::getenv("LFORTRAN_DWARF_SCRIPTS_DIR");
    if (env_p) return std::string(env_p);

    switch (execution_mode)
    {
        case ExecutionMode::LFortranDevelopment: {
            std::string scripts_dir = lfortran_exec_path_dir + "/../libasr";
            if (std::filesystem::exists(scripts_dir + "/dwarf_convert.py")) {
                return scripts_dir;
            }
            scripts_dir = lfortran_exec_path_dir + "/../../../src/libasr";
            if (std::filesystem::exists(scripts_dir + "/dwarf_convert.py")) {
                return scripts_dir;
            }
            return lfortran_exec_path_dir + "/../libasr";
        }
        case ExecutionMode::LFortranCtest: {
            std::string scripts_dir = lfortran_exec_path_dir + "/../../libasr";
            if (std::filesystem::exists(scripts_dir + "/dwarf_convert.py")) {
                return scripts_dir;
            }
            scripts_dir = lfortran_exec_path_dir + "/../../../../src/libasr";
            if (std::filesystem::exists(scripts_dir + "/dwarf_convert.py")) {
                return scripts_dir;
            }
            return lfortran_exec_path_dir + "/../../libasr";
        }
        case ExecutionMode::LFortranInstalled:
            return lfortran_exec_path_dir + "/../share/lfortran";
        default:
            return "";
    }
}

// Decodes the exit status code of the process (in Unix)
// See `WEXITSTATUS` for more information.
// https://stackoverflow.com/a/27117435/15913193
// https://linux.die.net/man/3/system
int32_t get_exit_status(int32_t err) {
    return (((err) >> 8) & 0x000000ff);
}

std::string get_kokkos_includedir()
{
    std::string include("/include");
    char *env_p = std::getenv("LFORTRAN_KOKKOS_DIR");
    if (env_p) return env_p + include;
#ifdef KOKKOS_INCLUDEDIR
    return KOKKOS_INCLUDEDIR;
#else
    std::cerr << "The code C++ generated by the C++ LFortran backend uses the Kokkos library" << std::endl;
    std::cerr << "(https://github.com/kokkos/kokkos). Please define the LFORTRAN_KOKKOS_DIR" << std::endl;
    std::cerr << "environment variable to point to the Kokkos installation." << std::endl;
    throw LCompilersException("LFORTRAN_KOKKOS_DIR is not defined");
#endif
}

std::string get_kokkos_libdir()
{
    std::string lib("/lib");
    char *env_p = std::getenv("LFORTRAN_KOKKOS_DIR");
    if (env_p) return env_p + lib;
#ifdef KOKKOS_LIBDIR
    return KOKKOS_LIBDIR;
#else
    throw LCompilersException("LFORTRAN_KOKKOS_DIR is not defined");
#endif
}

std::string get_kokkos_cxx_std(const std::string &kokkos_includedir)
{
    // KokkosCore_config.h defines KOKKOS_ENABLE_CXX<NN> for the C++ standard
    // Kokkos was built with, e.g. `#define KOKKOS_ENABLE_CXX20`.
    int cxx_std = 17;
    std::ifstream config(kokkos_includedir + "/KokkosCore_config.h");
    const std::regex enable_cxx(
        R"(^\s*#\s*define\s+KOKKOS_ENABLE_CXX([0-9]{2})\b)");
    std::string line;
    std::smatch match;
    while (std::getline(config, line)) {
        if (std::regex_search(line, match, enable_cxx)) {
            cxx_std = std::max(cxx_std, std::stoi(match[1].str()));
        }
    }
    return "c++" + std::to_string(cxx_std);
}

} // namespace LCompilers::LFortran
