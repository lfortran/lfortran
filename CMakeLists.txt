cmake_minimum_required(VERSION 3.10 FATAL_ERROR)

set(CMAKE_USER_MAKE_RULES_OVERRIDE ${CMAKE_SOURCE_DIR}/cmake/UserOverride.cmake)

# We don't execute this if we have a tarball
if (LFORTRAN_BUILD_ALL)
    find_program(RE2C re2c REQUIRED)
    find_program(BISON bison REQUIRED)
    # NAMES_PER_DIR: the first PATH entry with either name wins, so an active
    # environment's `python` is preferred over a system `python3`.
    find_program(LFORTRAN_PYTHON NAMES python3 python NAMES_PER_DIR REQUIRED
        DOC "Python 3 interpreter that runs the code generators in build0.sh")
    message(STATUS "Running build0.sh generators with ${LFORTRAN_PYTHON}")
    # build0.sh runs with the cross-platform Prefix `shell`
    # (https://github.com/prefix-dev/shell), which Pixi and CI install on
    # every platform, or with Bash when `shell` is not installed, so builds
    # without Pixi need only Bash. Override with -DLFORTRAN_SHELL=/path/to/bash.
    find_program(LFORTRAN_SHELL NAMES shell bash REQUIRED
        DOC "Bash-compatible shell (Prefix shell or bash) that runs build0.sh")
    message(STATUS "Running build0.sh with ${LFORTRAN_SHELL}")
    # Both shells accept --norc; Bash only reads rc files interactively anyway.
    execute_process(COMMAND "${CMAKE_COMMAND}" -E env "RE2C=${RE2C}" "BISON=${BISON}" "PYTHON=${LFORTRAN_PYTHON}" "${LFORTRAN_SHELL}" "--norc" "build0.sh" WORKING_DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR} RESULT_VARIABLE _BUILD0_EXIT)
    if (NOT _BUILD0_EXIT EQUAL 0)
        message(FATAL_ERROR "Running build0.sh failed (see error above)")
    endif ()
endif()

file(STRINGS "${CMAKE_CURRENT_SOURCE_DIR}/version" LFORTRAN_VERSION)
string(REGEX MATCH "^[^-]*" LFORTRAN_NO_TAG_VERSION ${LFORTRAN_VERSION})

project(lfortran
        VERSION ${LFORTRAN_NO_TAG_VERSION}
        DESCRIPTION "A modern open-source interactive Fortran compiler"
        HOMEPAGE_URL "https://lfortran.org/"
        LANGUAGES C CXX)

set(CMAKE_MODULE_PATH ${PROJECT_SOURCE_DIR}/cmake)

if (NOT CMAKE_BUILD_TYPE)
    set(CMAKE_BUILD_TYPE Release
        CACHE STRING "Build type (Debug, Release)" FORCE)
endif ()

# xeus does use `dynamic_cast` and thus needs rtti (otherwise it segfaults)
if (NOT WITH_XEUS AND NOT XEUS_LFORTRAN_WASM_BUILD)
    if (CMAKE_CXX_COMPILER_ID STREQUAL "GNU")
        set(LFORTRAN_CXX_NO_RTTI_FLAG "-fno-rtti")
    elseif (CMAKE_CXX_COMPILER_ID MATCHES Clang)
        set(LFORTRAN_CXX_NO_RTTI_FLAG "-fno-rtti")
    elseif (CMAKE_CXX_COMPILER_ID STREQUAL "MSVC")
        set(LFORTRAN_CXX_NO_RTTI_FLAG "/GR-")
        # CMake's MSVC default flags contain /GR, which /GR- would override
        # with warning D9025. RTTI is the MSVC default anyway, so dropping /GR
        # keeps it enabled for targets that do not use the no-RTTI flag.
        string(REGEX REPLACE "(^| )[/-]GR( |$)" " " CMAKE_CXX_FLAGS
            "${CMAKE_CXX_FLAGS}")
    endif ()
endif()

if (CMAKE_CXX_COMPILER_ID STREQUAL "MSVC")
    set(CMAKE_CXX_FLAGS_DEBUG "${CMAKE_CXX_FLAGS_DEBUG} /bigobj")
    set(CMAKE_CXX_FLAGS_RELEASE "${CMAKE_CXX_FLAGS_RELEASE} /bigobj")
endif ()

if (MSVC)
    # The MSVC CRT deprecates portable standard C functions such as getenv
    # and strcpy (C4996) in favor of non-portable *_s variants. Keep using the
    # standard functions, as LLVM does. POSIX-name deprecations
    # (_CRT_NONSTDC_NO_WARNINGS) remain enabled.
    add_compile_definitions(_CRT_SECURE_NO_WARNINGS)
endif ()

# For CMAKE_INSTALL_BINDIR:
include(GNUInstallDirs)

# create CMAKE_INSTALL_LIBDIR_RELATIVE, LIBDIR relative to BINDIR
file(RELATIVE_PATH CMAKE_INSTALL_LIBDIR_RELATIVE ${CMAKE_INSTALL_FULL_BINDIR} ${CMAKE_INSTALL_FULL_LIBDIR})
# create CMAKE_INSTALL_INCLUDEDIR_RELATIVE, INCLUDEDIR relative to BINDIR
file(RELATIVE_PATH CMAKE_INSTALL_INCLUDEDIR_RELATIVE ${CMAKE_INSTALL_FULL_BINDIR} ${CMAKE_INSTALL_FULL_INCLUDEDIR})

# Build a CPack driven installer package
#
# To build a binary package:
#
# cpack
#
if(NOT WIN32)
    include(InstallRequiredSystemLibraries)
endif()
set(CPACK_GENERATOR "TBZ2")
set(CPACK_STRIP_FILES YES)
set(CPACK_PACKAGE_FILE_NAME lfortran-${LFORTRAN_VERSION}-${CMAKE_SYSTEM_NAME})
include(CPack)
# So that CPACK_PACKAGE_FILE_NAME prints the correct value below
set(CPACK_PACKAGE_FILE_NAME lfortran-${LFORTRAN_VERSION}-${CMAKE_SYSTEM_NAME})


if (NOT CMAKE_CXX_STANDARD)
    set(CMAKE_CXX_STANDARD 17
        CACHE STRING "C++ standard" FORCE)
endif ()

set(CMAKE_POSITION_INDEPENDENT_CODE ON)

if (CMAKE_BUILD_TYPE STREQUAL "Debug")
    # In Debug mode we enable assertions
    set(WITH_LFORTRAN_ASSERT_DEFAULT yes)
else()
    set(WITH_LFORTRAN_ASSERT_DEFAULT no)
endif()


# LFORTRAN_ASSERT
set(WITH_LFORTRAN_ASSERT ${WITH_LFORTRAN_ASSERT_DEFAULT}
    CACHE BOOL "Enable LFORTRAN_ASSERT macro")

# LFORTRAN_STATIC_BIN
set(LFORTRAN_STATIC_BIN no CACHE BOOL "Build LFortran as a static binary")
set(LFORTRAN_STATIC_LIBSTDCXX no CACHE BOOL "Link libstdc++ and libgcc statically on Linux")

# LFORTRAN_THIN_ARCHIVES
# A thin archive lists its object files instead of copying them. Only C++
# static libraries use it: they stay in the build tree, while the installed
# runtime archives are C.
set(LFORTRAN_THIN_ARCHIVES_DEFAULT no)
if (NOT MSVC AND NOT APPLE AND NOT EMSCRIPTEN AND CMAKE_AR)
    execute_process(COMMAND ${CMAKE_AR} --version
        OUTPUT_VARIABLE _LFORTRAN_AR_VERSION ERROR_QUIET
        RESULT_VARIABLE _LFORTRAN_AR_RESULT)
    if (_LFORTRAN_AR_RESULT EQUAL 0 AND _LFORTRAN_AR_VERSION MATCHES "GNU ar|LLVM")
        set(LFORTRAN_THIN_ARCHIVES_DEFAULT yes)
    endif()
endif()
set(LFORTRAN_THIN_ARCHIVES ${LFORTRAN_THIN_ARCHIVES_DEFAULT}
    CACHE BOOL "Build the C++ static libraries as thin archives")
if (LFORTRAN_THIN_ARCHIVES)
    set(CMAKE_CXX_ARCHIVE_CREATE "<CMAKE_AR> qcT <TARGET> <LINK_FLAGS> <OBJECTS>")
    set(CMAKE_CXX_ARCHIVE_APPEND "<CMAKE_AR> qT <TARGET> <LINK_FLAGS> <OBJECTS>")
endif()

# WITH_LFORTRAN_BINARY_MODFILES
set(WITH_LFORTRAN_BINARY_MODFILES YES
    CACHE BOOL "Use binary modfiles")

set(WITH_RUNTIME_LIBRARY YES
    CACHE BOOL "Compile and install the runtime library")

set(WITH_WHEREAMI yes
    CACHE BOOL "Include whereami.cpp")

set(WITH_ZLIB yes
    CACHE BOOL "Compile with ZLIB Library")

set(WITH_LCOMPILERS_FAST_ALLOC yes
    CACHE BOOL "Compile with fast allocator")

set(WITH_CCACHE no CACHE BOOL "Build with ccache support")

# Build to wasm
set(LFORTRAN_BUILD_TO_WASM no
    CACHE BOOL "Compile LFortran To WASM")

if (LFORTRAN_BUILD_TO_WASM)
    set(HAVE_BUILD_TO_WASM yes)
    SET(WITH_WHEREAMI no)
    SET(WITH_ZLIB no)
    SET(WITH_RUNTIME_LIBRARY no)
    SET(WITH_LCOMPILERS_FAST_ALLOC no)
    add_definitions("-DHAVE_BUILD_TO_WASM=1")
endif()

if (WITH_WHEREAMI)
    add_definitions("-DHAVE_WHEREAMI=1")
endif()

if (WITH_ZLIB)
    add_definitions("-DHAVE_ZLIB=1")

    # Find ZLIB with our custom finder before including LLVM since the finder for LLVM
    # might search for ZLIB again and find the shared libraries instead of the static ones
    set(USE_DYNAMIC_ZLIB no CACHE BOOL "Use dynamic ZLIB library (default: static)")
    find_package(LFortranZLIB REQUIRED)
endif()

if (WITH_LCOMPILERS_FAST_ALLOC)
    add_definitions("-DLCOMPILERS_FAST_ALLOC=1")
endif()


if (WITH_CCACHE)
    find_program(CCACHE_PROGRAM ccache REQUIRED)
    set(CMAKE_C_COMPILER_LAUNCHER ccache)
    set(CMAKE_CXX_COMPILER_LAUNCHER ccache)
endif()

# LLVM
set(WITH_LLVM no CACHE BOOL "Build with LLVM support")
set(WITH_LLD yes CACHE BOOL "Build with built-in LLD linker support")
set(WITH_TARGET_AARCH64 no CACHE BOOL "Enable target AARCH64")
set(WITH_TARGET_X86 no CACHE BOOL "Enable target X86")
set(WITH_TARGET_WASM no CACHE BOOL "Enable target WebAssembly")
set(WITH_MLIR no CACHE BOOL "Build with MLIR support")

# Stacktrace
set(WITH_UNWIND no
    CACHE BOOL "Build with unwind support")
set(WITH_BFD no
    CACHE BOOL "Build with BFD support")
set(WITH_DWARFDUMP no
    CACHE BOOL "Build with dwarfdump support")
set(WITH_LINKH no
    CACHE BOOL "Build with link.h support")
set(WITH_MACHO no
    CACHE BOOL "Build with mach-o support")
set(WITH_INTERNAL_ALLOC_CHECK no
    CACHE BOOL "Enable internal allocation leak detector")
if (WITH_INTERNAL_ALLOC_CHECK)
    set(HAVE_INTERNAL_ALLOC_CHECK yes)
endif()

set(WITH_STACKTRACE no
    CACHE BOOL "Build with stacktrace support (requires binutils-dev)")
set(WITH_LLVM_STACKTRACE no
    CACHE BOOL "Build with LLVM stacktrace support")
if (WITH_STACKTRACE)
    set(WITH_UNWIND yes)
    if (APPLE)
        set(WITH_MACHO yes)
        if (NOT WITH_BFD)
            set(WITH_DWARFDUMP yes)
        endif()
    else()
        set(WITH_LINKH yes)
        if (NOT WITH_BFD)
            set(WITH_LLVM_STACKTRACE yes)
        endif()
    endif()
    set(HAVE_LFORTRAN_STACKTRACE yes)
endif()
if (WITH_RUNTIME_STACKTRACE)
    set(WITH_UNWIND yes)
    if (APPLE)
        set(WITH_MACHO yes)
    else()
        set(WITH_LINKH yes)
    endif()
    set(HAVE_RUNTIME_STACKTRACE yes)
endif()
if (WITH_BFD)
    find_package(BFD REQUIRED)
    set(HAVE_LFORTRAN_BFD yes)
endif()
if (WITH_LLVM_STACKTRACE)
    set(HAVE_LFORTRAN_LLVM_STACKTRACE yes)
endif()
if (WITH_DWARFDUMP)
    set(HAVE_LFORTRAN_DWARFDUMP yes)
endif()
if (WITH_LINKH)
    find_package(LINKH REQUIRED)
    set(HAVE_LFORTRAN_LINK yes)
endif()
if (WITH_MACHO)
    find_package(MACHO REQUIRED)
    set(HAVE_LFORTRAN_MACHO yes)
endif()
if (WITH_UNWIND)
    set(HAVE_LFORTRAN_UNWIND yes)
endif()

if (WITH_LLVM)
    set(WITH_ZSTD yes CACHE BOOL "Detect (and require) libzstd for LLVM")
    set(USE_DYNAMIC_ZSTD no CACHE BOOL "Use dynamic ZSTD library (default: static)")
    if(WITH_ZSTD)
        find_package(LFortranZSTD REQUIRED)
    endif()

    set(LFORTRAN_LLVM_COMPONENTS core support mcjit orcjit native asmparser asmprinter object bitwriter analysis)
    if (WITH_LLVM_STACKTRACE)
        list(APPEND LFORTRAN_LLVM_COMPONENTS symbolize)
    endif()
    find_package(LLVM REQUIRED)
    message(STATUS "Found LLVM ${LLVM_PACKAGE_VERSION}")
    message(STATUS "Using LLVMConfig.cmake in: ${LLVM_DIR}")
    if (LLVM_VERSION_MAJOR GREATER_EQUAL 16)
        list(APPEND LFORTRAN_LLVM_COMPONENTS targetparser)
    endif()

    # LLVM 8 needs the ipo library for PassManagerBuilder
    if (LLVM_VERSION_MAJOR LESS 9)
        list(APPEND LFORTRAN_LLVM_COMPONENTS ipo)
    endif()

    # Always enable the native target
    if ("${LLVM_NATIVE_ARCH}" STREQUAL "AArch64")
        set(WITH_TARGET_AARCH64 yes)
    endif()

    if ("${LLVM_NATIVE_ARCH}" STREQUAL "X86")
        set(WITH_TARGET_X86 yes)
    endif()

    if (WITH_TARGET_AARCH64)
        if (NOT ("${LLVM_TARGETS_TO_BUILD}" MATCHES "AArch64"))
            message(FATAL_ERROR "The selected LLVM library doesn't have support for AArch64 targets")
        endif()

        list(APPEND LFORTRAN_LLVM_COMPONENTS aarch64info aarch64utils aarch64desc aarch64asmparser aarch64codegen aarch64disassembler)
        add_definitions("-DHAVE_TARGET_AARCH64=1")
    endif()

    if (WITH_TARGET_X86)
        if (NOT ("${LLVM_TARGETS_TO_BUILD}" MATCHES "X86"))
            message(FATAL_ERROR "The selected LLVM library doesn't have support for X86 targets")
        endif()

        list(APPEND LFORTRAN_LLVM_COMPONENTS x86info x86desc x86codegen x86asmparser x86disassembler)
        add_definitions("-DHAVE_TARGET_X86=1")
    endif()

    if (WITH_TARGET_WASM)
        if (NOT ("${LLVM_TARGETS_TO_BUILD}" MATCHES "WebAssembly"))
            message(FATAL_ERROR "The selected LLVM library doesn't have support for WebAssembly targets")
        endif()

        list(APPEND LFORTRAN_LLVM_COMPONENTS webassemblyasmparser webassemblycodegen webassemblydesc webassemblydisassembler webassemblyinfo)
        add_definitions("-DHAVE_TARGET_WASM=1")
    endif()

    if (TARGET LLVMCore)
        # If `LLVMCore` target is present, then LLVM is distributed as separate
        # libraries and llvm_map_components_to_libnames() should work:
        llvm_map_components_to_libnames(llvm_libs ${LFORTRAN_LLVM_COMPONENTS})
    else()
        # Workaround for https://github.com/llvm/llvm-project/issues/34593
        # If LLVM is distributed as a single library (the LLVMCore target is
        # missing), we set `llvm_libs` to "LLVM" which links against the single
        # `libLLVM.so` shared library.
        set(llvm_libs "LLVM")
    endif()
    unset(LFORTRAN_LLVM_COMPONENTS)

    if (WITH_MLIR)
        add_library(p::mlir INTERFACE IMPORTED)
        find_package(MLIR REQUIRED CONFIG)
        set(mlir_libs
                MLIRIR
                MLIRLLVMToLLVMIRTranslation
                MLIRBuiltinToLLVMIRTranslation
                MLIRLLVMDialect
                MLIROpenMPToLLVMIRTranslation
                MLIROpenMPDialect
            )
        set_property(TARGET p::mlir PROPERTY INTERFACE_LINK_LIBRARIES ${mlir_libs})
        set(HAVE_LFORTRAN_MLIR yes)
    endif()

    add_library(p::llvm INTERFACE IMPORTED)
    set_property(TARGET p::llvm PROPERTY INTERFACE_INCLUDE_DIRECTORIES
        ${LLVM_INCLUDE_DIRS})
    #set_property(TARGET p::llvm PROPERTY INTERFACE_COMPILE_DEFINITIONS
    #    ${LLVM_DEFINITIONS})
    #set_property(TARGET p::llvm PROPERTY INTERFACE_COMPILE_OPTIONS
    #    ${LLVM_DEFINITIONS})
    set_property(TARGET p::llvm PROPERTY INTERFACE_COMPILE_OPTIONS
        $<$<COMPILE_LANGUAGE:CXX>:${LFORTRAN_CXX_NO_RTTI_FLAG}>)
    set_property(TARGET p::llvm PROPERTY INTERFACE_LINK_LIBRARIES
        ${llvm_libs})
    if (MSVC)
        # LLVM 11 headers derive iterators from std::iterator, which the MSVC
        # STL deprecates in C++17 (STL4015). The warning is reported inside the
        # STL headers, so marking LLVM's include directory as external does
        # not suppress it.
        set_property(TARGET p::llvm PROPERTY INTERFACE_COMPILE_DEFINITIONS
            _SILENCE_CXX17_ITERATOR_BASE_CLASS_DEPRECATION_WARNING)

        # LLVM on Windows appends zlib shared library and we must provide
        # a path to find it:
        get_filename_component(mypath ${ZLIB_LIBRARY} DIRECTORY)
        target_link_directories(p::llvm BEFORE INTERFACE ${mypath})
        message(STATUS "ZLIB LIBRARY PATH: ${mypath}")
    endif()
    set(HAVE_LFORTRAN_LLVM yes)
    if(CMAKE_SYSTEM_NAME MATCHES "Linux" AND LLVM_VERSION_MAJOR GREATER_EQUAL 12)
        set(WITH_LIBUNWIND_FORCE yes)
    endif()

    # The driver links ELF executables itself with LLD. Windows keeps its
    # platform linker. macOS is handled below.
    # LLD 7–9 cannot read the SHT_GROUP sections in the current C runtime,
    # so those builds keep the external compiler driver.
    # MLIR's imported targets link the shared libLLVM.so. Statically linking
    # LLD pulls a second copy of LLVM into the same process and corrupts the
    # heap, so an MLIR build keeps the external compiler driver.
    # Shared LLD libraries (Fedora, Arch) load the shared libLLVM next to
    # the static one in the same way, so those builds keep it too.
    # Pass -DWITH_LLD=no to build without LLD on any platform.
    if (WITH_LLD AND NOT EMSCRIPTEN AND CMAKE_SYSTEM_NAME STREQUAL "Linux"
            AND LLVM_VERSION_MAJOR GREATER_EQUAL 10
            AND NOT WITH_MLIR)
        # LLVM 10 and newer export an LLD CMake package. An older package
        # layout ships the same static libraries and headers without it.
        find_package(LLD CONFIG
            HINTS
                "$ENV{CONDA_PREFIX}/lib/cmake/lld"
                "${CMAKE_PREFIX_PATH}/lib/cmake/lld"
        )
        if (TARGET lldELF)
            get_target_property(_lld_elf_type lldELF TYPE)
            get_target_property(_lld_common_type lldCommon TYPE)
            if (_lld_elf_type STREQUAL "STATIC_LIBRARY"
                    AND _lld_common_type STREQUAL "STATIC_LIBRARY")
                set(HAVE_LFORTRAN_LLD yes)
                message(STATUS "Linking the LFortran driver with LLD ${LLVM_PACKAGE_VERSION}")
            else()
                get_target_property(_lld_elf_location lldELF LOCATION)
                message(STATUS "LLD libraries are shared (${_lld_elf_location}); "
                    "the LFortran driver links with the external compiler driver")
            endif()
        else()
            find_library(LFORTRAN_LLD_ELF NAMES liblldELF.a
                HINTS "${LLVM_LIBRARY_DIR}" "$ENV{CONDA_PREFIX}/lib"
                NO_DEFAULT_PATH)
            find_path(LFORTRAN_LLD_INCLUDE_DIR lld/Common/Driver.h
                HINTS ${LLVM_INCLUDE_DIRS} "$ENV{CONDA_PREFIX}/include"
                NO_DEFAULT_PATH)
            if (LFORTRAN_LLD_ELF AND LFORTRAN_LLD_INCLUDE_DIR)
                set(HAVE_LFORTRAN_LLD yes)
                set(LLD_INCLUDE_DIRS "${LFORTRAN_LLD_INCLUDE_DIR}")
                message(STATUS
                    "Linking the LFortran driver with LLD ${LLVM_PACKAGE_VERSION} from ${LFORTRAN_LLD_ELF}")
            else()
                message(FATAL_ERROR
                    "LLD ${LLVM_PACKAGE_VERSION} was not found. Install the "
                    "lld package that matches this LLVM, or configure with "
                    "-DWITH_LLD=no to use an external linker.")
            endif()
        endif()
        # Keep LLVM static. The imported lldELF target also names the shared
        # libLLVM, and the two copies register the same cl::opt options.
        # src/bin links the static LLD archives against the component archives
        # instead of that interface.
        set(LFORTRAN_LLD_TARGET lldELF)
    endif()

    # The driver links Mach-O executables itself with LLD's Mach-O port.
    # LLD 13 is the first to link arm64, but LLD 13 and 14 cannot read the
    # export trie (LC_DYLD_EXPORTS_TRIE) in dylibs that Apple's current linker
    # writes, such as the LFortran runtime. Older LLVM keeps Apple's clang
    # and linker.
    if (WITH_LLD AND NOT EMSCRIPTEN AND APPLE
            AND LLVM_VERSION_MAJOR GREATER_EQUAL 15
            AND NOT WITH_MLIR)
        find_package(LLD CONFIG
            HINTS
                "$ENV{CONDA_PREFIX}/lib/cmake/lld"
                "${CMAKE_PREFIX_PATH}/lib/cmake/lld"
        )
        set(LFORTRAN_LLD_TARGET lldMachO)
        if (TARGET ${LFORTRAN_LLD_TARGET})
            set(HAVE_LFORTRAN_LLD yes)
            message(STATUS "Linking the LFortran driver with LLD ${LLVM_PACKAGE_VERSION}")
        else()
            message(FATAL_ERROR
                "LLD ${LLVM_PACKAGE_VERSION} was not found. Install the "
                "lld package that matches this LLVM, or configure with "
                "-DWITH_LLD=no to use an external linker.")
        endif()
    endif()

    if (NOT WITH_LLD AND NOT EMSCRIPTEN AND NOT WIN32)
        message(STATUS "Built-in LLD disabled (WITH_LLD=no); "
            "the LFortran driver links with the external compiler driver")
    endif()
endif()

function(configure_lfortran_kernel)
    if(EMSCRIPTEN)
        set(prefix "wasm_")
    else()
        set(prefix "")
    endif()
    configure_file(
        "${CMAKE_CURRENT_SOURCE_DIR}/share/jupyter/kernels/fortran/${prefix}kernel.json.in"
        "${CMAKE_CURRENT_BINARY_DIR}/share/jupyter/kernels/fortran/kernel.json"
    )
    configure_file(
        "${CMAKE_CURRENT_SOURCE_DIR}/share/jupyter/kernels/fortran/lfortran-logo.svg"
        "${CMAKE_CURRENT_BINARY_DIR}/share/jupyter/kernels/fortran/logo-svg.svg"
        COPYONLY
    )
endfunction()

# XEUS (Fortran kernel)
set(WITH_XEUS no CACHE BOOL "Build with XEUS support")
set(USE_DYNAMIC_XEUS yes CACHE BOOL "Use dynamic XEUS/ZMQ libraries (default: dynamic)")
if (WITH_XEUS)
    find_package(xeus 5.0.0 REQUIRED)
    find_package(xeus-zmq 3.0.0 REQUIRED)
    if (NOT USE_DYNAMIC_XEUS)
        if (NOT TARGET xeus-static OR NOT TARGET xeus-zmq-static)
            message(FATAL_ERROR
                "USE_DYNAMIC_XEUS=OFF requires static xeus-static and xeus-zmq-static targets")
        endif()
        if (NOT TARGET libzmq-static)
            find_package(ZeroMQ QUIET)
        endif()
        if (NOT TARGET libzmq-static)
            message(FATAL_ERROR
                "USE_DYNAMIC_XEUS=OFF requires static libzmq (install zeromq-static)")
        endif()
        get_target_property(_lfortran_zmq_static_lib libzmq-static IMPORTED_LOCATION)
        if (NOT _lfortran_zmq_static_lib OR NOT EXISTS "${_lfortran_zmq_static_lib}")
            message(FATAL_ERROR
                "USE_DYNAMIC_XEUS=OFF requires static libzmq archive (install zeromq-static); "
                "not found at '${_lfortran_zmq_static_lib}'")
        endif()
        get_target_property(_xeus_zmq_inc xeus-zmq-static INTERFACE_INCLUDE_DIRECTORIES)
        set(_lfortran_xeus_static_incs ${_xeus_zmq_inc})
        if (TARGET cppzmq)
            get_target_property(_cppzmq_inc cppzmq INTERFACE_INCLUDE_DIRECTORIES)
            if (_cppzmq_inc)
                list(APPEND _lfortran_xeus_static_incs ${_cppzmq_inc})
            endif()
        endif()
        set(_lfortran_zmq_private_libs "")
        set(_saved_suffixes ${CMAKE_FIND_LIBRARY_SUFFIXES})
        set(CMAKE_FIND_LIBRARY_SUFFIXES .a .so)
        find_library(_LFORTRAN_CRYPTO_LIB crypto)
        find_library(_LFORTRAN_UUID_LIB uuid)
        find_library(_LFORTRAN_SODIUM_LIB sodium)
        find_library(_LFORTRAN_GSSAPI_KRB5_LIB gssapi_krb5)
        find_library(_LFORTRAN_KRB5_LIB krb5)
        find_library(_LFORTRAN_K5CRYPTO_LIB k5crypto)
        find_library(_LFORTRAN_COM_ERR_LIB com_err)
        find_library(_LFORTRAN_KRB5SUPPORT_LIB krb5support)
        find_library(_LFORTRAN_KEYUTILS_LIB keyutils)
        set(CMAKE_FIND_LIBRARY_SUFFIXES ${_saved_suffixes})
        unset(_saved_suffixes)

        if (_LFORTRAN_GSSAPI_KRB5_LIB)
            list(APPEND _lfortran_zmq_private_libs "${_LFORTRAN_GSSAPI_KRB5_LIB}")
            foreach(_krb_dep _LFORTRAN_KRB5_LIB _LFORTRAN_K5CRYPTO_LIB
                    _LFORTRAN_COM_ERR_LIB _LFORTRAN_KRB5SUPPORT_LIB
                    _LFORTRAN_KEYUTILS_LIB)
                if (${_krb_dep})
                    list(APPEND _lfortran_zmq_private_libs "${${_krb_dep}}")
                endif()
            endforeach()
            if (CMAKE_SYSTEM_NAME STREQUAL "Linux")
                list(APPEND _lfortran_zmq_private_libs resolv)
            endif()
        endif()
        if (_LFORTRAN_SODIUM_LIB)
            list(APPEND _lfortran_zmq_private_libs "${_LFORTRAN_SODIUM_LIB}")
        endif()

        if (_LFORTRAN_CRYPTO_LIB)
            set(_lfortran_crypto_link "${_LFORTRAN_CRYPTO_LIB}")
        else()
            set(_lfortran_crypto_link OpenSSL::Crypto)
        endif()

        # Override LibUUID::LibUUID only if a static libuuid.a was found.
        if (_LFORTRAN_UUID_LIB AND _LFORTRAN_UUID_LIB MATCHES "\\.a$")
            set(_lfortran_xeus_link "$<TARGET_FILE:xeus-static>;nlohmann_json::nlohmann_json;${_LFORTRAN_UUID_LIB}")
        else()
            set(_lfortran_xeus_link xeus-static)
        endif()

        add_library(lfortran::xeus_static INTERFACE IMPORTED)
        set_target_properties(lfortran::xeus_static PROPERTIES
            INTERFACE_COMPILE_DEFINITIONS "XEUS_STATIC_LIB;XEUS_ZMQ_STATIC_LIB;GUID_LIBUUID"
            INTERFACE_INCLUDE_DIRECTORIES "${_lfortran_xeus_static_incs}"
            INTERFACE_LINK_LIBRARIES
                "$<TARGET_FILE:xeus-zmq-static>;${_lfortran_xeus_link};libzmq-static;${_lfortran_zmq_private_libs};${_lfortran_crypto_link};${CMAKE_DL_LIBS}"
        )
    endif()
    set(HAVE_LFORTRAN_XEUS yes)
endif()
# The Xeus kernel, or else the built-in one, which needs only LLVM
if (WITH_XEUS OR (WITH_LLVM AND NOT EMSCRIPTEN))
    configure_lfortran_kernel()

    # Configuration and data directories for Jupyter and LFortran
    set(XJUPYTER_DATA_DIR "share/jupyter" CACHE STRING "Jupyter data directory")

    # Install Jupyter kernelspecs
    set(XEUS_CALCSPEC_DIR ${CMAKE_CURRENT_BINARY_DIR}/share/jupyter/kernels)
    install(DIRECTORY ${XEUS_CALCSPEC_DIR}
            DESTINATION ${XJUPYTER_DATA_DIR}
            PATTERN "*.in" EXCLUDE)
endif()

# XEUS_LFORTRAN_WASM_BUILD — build xlfortran.js/wasm JupyterLite kernel
set(XEUS_LFORTRAN_WASM_BUILD no CACHE BOOL "Build xlfortran JupyterLite WASM kernel")
if (XEUS_LFORTRAN_WASM_BUILD)
    if (NOT EMSCRIPTEN)
        message(FATAL_ERROR "XEUS_LFORTRAN_WASM_BUILD requires Emscripten (run via emcmake)")
    endif()

    find_package(xeus 6.0.0 REQUIRED)
    find_package(xeus-lite REQUIRED)
    find_package(LLD REQUIRED CONFIG
        HINTS "${CMAKE_PREFIX_PATH}/lib/cmake/lld"
    )

    # WasmBuildOptions.cmake lives alongside xeusConfig.cmake;
    # xeus_DIR is set by find_package(xeus) above.
    find_file(WASM_BUILD_OPTIONS_CMAKE WasmBuildOptions.cmake
        HINTS "${xeus_DIR}"
    )
    if (NOT WASM_BUILD_OPTIONS_CMAKE)
        message(FATAL_ERROR "Could not find WasmBuildOptions.cmake (part of xeus)")
    endif()
    include(${WASM_BUILD_OPTIONS_CMAKE})

    set(HAVE_LFORTRAN_XEUS yes)

    configure_lfortran_kernel()

    set(XJUPYTER_DATA_DIR "share/jupyter" CACHE STRING "Jupyter data directory")
    set(XEUS_CALCSPEC_DIR ${CMAKE_CURRENT_BINARY_DIR}/share/jupyter/kernels)
    install(DIRECTORY ${XEUS_CALCSPEC_DIR}
            DESTINATION ${XJUPYTER_DATA_DIR}
            PATTERN "*.in" EXCLUDE)

    add_executable(xlfortran
        ${CMAKE_CURRENT_SOURCE_DIR}/src/lfortran/fortran_kernel.cpp
    )
    target_include_directories(xlfortran PRIVATE
        ${CMAKE_CURRENT_SOURCE_DIR}/src
        ${CMAKE_CURRENT_BINARY_DIR}/src
        ${CMAKE_CURRENT_SOURCE_DIR}/src/lfortran
        ${CMAKE_CURRENT_BINARY_DIR}/src/lfortran
    )
    target_link_libraries(xlfortran PRIVATE
        lfortran_lib
        xeus-lite
    )
    xeus_wasm_compile_options(xlfortran)
    xeus_wasm_link_options(xlfortran "web,worker")

    # Preload runtime .mod files into the WASM VFS at /lib/
    file(GLOB LFORTRAN_MOD_FILES CONFIGURE_DEPENDS "${CMAKE_INSTALL_PREFIX}/lib/*.mod")
    if(NOT LFORTRAN_MOD_FILES)
        message(FATAL_ERROR
            "XEUS_LFORTRAN_WASM_BUILD: no runtime .mod files found in "
            "${CMAKE_INSTALL_PREFIX}/lib. Run wasm-build0.sh first."
        )
    endif()
    foreach(MOD_FILE ${LFORTRAN_MOD_FILES})
        get_filename_component(MOD_NAME ${MOD_FILE} NAME)
        target_link_options(xlfortran PRIVATE
            "SHELL:--preload-file \"${MOD_FILE}@/lib/${MOD_NAME}\""
        )
    endforeach()
    # Track .mod file contents as link dependencies so relinking is
    # triggered when any preloaded module changes.
    set_property(TARGET xlfortran APPEND PROPERTY LINK_DEPENDS ${LFORTRAN_MOD_FILES})

    install(FILES
        "$<TARGET_FILE_DIR:xlfortran>/xlfortran.js"
        "$<TARGET_FILE_DIR:xlfortran>/xlfortran.wasm"
        "$<TARGET_FILE_DIR:xlfortran>/xlfortran.data"
        DESTINATION ${CMAKE_INSTALL_BINDIR}
    )
endif()

# JSON OR LSP (`conda install rapidjson`)
set(WITH_JSON no CACHE BOOL "Build with JSON support")
set(WITH_LSP no CACHE BOOL "Build with LSP support")
if (WITH_JSON)
    find_package(RapidJSON REQUIRED)
    set(HAVE_LFORTRAN_RAPIDJSON yes)
endif()

set(HAVE_LFORTRAN_DEMANGLE yes
    CACHE BOOL "Build with C++ name demangling support (cxxabi.h)")

if (MSVC)
    # MSVC doesn't have cxxabi.h
    set(HAVE_LFORTRAN_DEMANGLE no)
endif()

# fmt (`conda install fmt`)
set(WITH_FMT no CACHE BOOL "Build with `fmt` support")
if (WITH_FMT)
    find_package(fmt)
endif()

set(WITH_BENCHMARKS no
    CACHE BOOL "Build benchmarks")

set(_default_libunwind no)
if (WITH_LIBUNWIND_FORCE)
    set(_default_libunwind yes)
endif()
set(WITH_LIBUNWIND ${_default_libunwind}
    CACHE BOOL "Build with libunwind (required libunwind-dev)")
unset(_default_libunwind)
if (WITH_LIBUNWIND)
    find_package(LIBUNWIND REQUIRED)
endif()

set(WITH_KOKKOS no CACHE BOOL "Detect Kokkos location for cpp backend")
if (WITH_KOKKOS)
   find_package(Kokkos)
   if(TARGET Kokkos::kokkoscore)
     get_target_property(KOKKOS_INCLUDEDIR Kokkos::kokkoscore INTERFACE_INCLUDE_DIRECTORIES)
     get_target_property(KOKKOS_LIBRARY Kokkos::kokkoscore LOCATION)
     get_filename_component(KOKKOS_LIBDIR "${KOKKOS_LIBRARY}" DIRECTORY)
   endif()
endif()

enable_testing()

message("\n")
message("Configuration results")
message("---------------------")
message("LFORTRAN_VERSION: ${LFORTRAN_VERSION}")
message("CPACK_PACKAGE_FILE_NAME: ${CPACK_PACKAGE_FILE_NAME}")
message("C compiler      : ${CMAKE_C_COMPILER}")
message("C++ compiler    : ${CMAKE_CXX_COMPILER}")
message("Build type: ${CMAKE_BUILD_TYPE}")
string(TOUPPER "${CMAKE_BUILD_TYPE}" BTYPE)
message("C compiler flags      : ${CMAKE_C_FLAGS_${BTYPE}}")
message("C++ compiler flags    : ${CMAKE_CXX_FLAGS_${BTYPE}}")
message("Installation prefix: ${CMAKE_INSTALL_PREFIX}")
message("WITH_LFORTRAN_ASSERT: ${WITH_LFORTRAN_ASSERT}")
message("LFORTRAN_STATIC_BIN: ${LFORTRAN_STATIC_BIN}")
message("LFORTRAN_STATIC_LIBSTDCXX: ${LFORTRAN_STATIC_LIBSTDCXX}")
message("LFORTRAN_THIN_ARCHIVES: ${LFORTRAN_THIN_ARCHIVES}")
message("LFORTRAN_BUILD_TO_WASM: ${LFORTRAN_BUILD_TO_WASM}")
message("WITH_STACKTRACE: ${WITH_STACKTRACE}")
message("WITH_RUNTIME_STACKTRACE: ${WITH_RUNTIME_STACKTRACE}")
message("WITH_INTERNAL_ALLOC_CHECK: ${WITH_INTERNAL_ALLOC_CHECK}")
message("WITH_UNWIND: ${WITH_UNWIND}")
message("WITH_LIBUNWIND: ${WITH_LIBUNWIND}")
message("WITH_BFD: ${WITH_BFD}")
message("WITH_LLVM_STACKTRACE: ${WITH_LLVM_STACKTRACE}")
message("WITH_DWARFDUMP: ${WITH_DWARFDUMP}")
message("WITH_LINKH: ${WITH_LINKH}")
message("WITH_MACHO: ${WITH_MACHO}")
message("HAVE_LFORTRAN_DEMANGLE: ${HAVE_LFORTRAN_DEMANGLE}")
message("WITH_LLVM: ${WITH_LLVM}")
message("WITH_LLD: ${WITH_LLD}")
message("WITH_ZSTD: ${WITH_ZSTD}")
message("USE_DYNAMIC_ZSTD: ${USE_DYNAMIC_ZSTD}")
message("WITH_MLIR: ${WITH_MLIR}")
message("WITH_XEUS: ${WITH_XEUS}")
message("USE_DYNAMIC_XEUS: ${USE_DYNAMIC_XEUS}")
message("WITH_JSON: ${WITH_JSON}")
message("WITH_LSP: ${WITH_LSP}")
message("WITH_FMT: ${WITH_FMT}")
message("WITH_BENCHMARKS: ${WITH_BENCHMARKS}")
message("WITH_LFORTRAN_BINARY_MODFILES: ${WITH_LFORTRAN_BINARY_MODFILES}")
message("WITH_RUNTIME_LIBRARY: ${WITH_RUNTIME_LIBRARY}")
message("WITH_WHEREAMI: ${WITH_WHEREAMI}")
message("WITH_ZLIB: ${WITH_ZLIB}")
message("USE_DYNAMIC_ZLIB: ${USE_DYNAMIC_ZLIB}")
message("WITH_TARGET_AARCH64: ${WITH_TARGET_AARCH64}")
message("WITH_TARGET_X86: ${WITH_TARGET_X86}")
message("WITH_TARGET_WASM: ${WITH_TARGET_WASM}")
message("WITH_KOKKOS: ${WITH_KOKKOS}")
message("WITH_CCACHE: ${WITH_CCACHE}")
message("CXXFLAGS: ${CMAKE_CXX_FLAGS}")
message("CFLAGS: ${CMAKE_C_FLAGS}")

add_subdirectory(src)
add_subdirectory(doc/man)

if(LFORTRAN_BUILD_TO_WASM)
  set(WITH_RUNTIME_LIBRARY No)
endif()

if (WITH_RUNTIME_LIBRARY)
  if(WIN32)
    set(LFORTRAN_PATH "${CMAKE_BINARY_DIR}/src/bin/lfortran.exe")
  else()
    set(LFORTRAN_PATH "${CMAKE_BINARY_DIR}/src/bin/lfortran")
  endif()


  add_custom_target(configure_runtime
    ALL
    COMMAND "${CMAKE_COMMAND}"
    "-G" "${CMAKE_GENERATOR}"
    "-DCMAKE_TOOLCHAIN_FILE=${CMAKE_TOOLCHAIN_FILE}"
    "-DCMAKE_INSTALL_PREFIX=${CMAKE_INSTALL_PREFIX}"
    "-DCMAKE_BUILD_TYPE=${CMAKE_BUILD_TYPE}"
    "-DCMAKE_PREFIX_PATH=\"${CMAKE_PREFIX_PATH}\""
    "-DCMAKE_INSTALL_LIBDIR=${CMAKE_INSTALL_LIBDIR}"
    "-DCMAKE_VERBOSE_MAKEFILE:BOOL=${CMAKE_VERBOSE_MAKEFILE}"
    "-DCMAKE_Fortran_COMPILER=${LFORTRAN_PATH}"
    "-DLFORTRAN_NESTED_BUILD=yes"
    # Do not reuse a runtime cache from an existing in-source build.
    "-S" "${CMAKE_SOURCE_DIR}/src/runtime"
    "-B" "${CMAKE_BINARY_DIR}/src/runtime"
    WORKING_DIRECTORY "${CMAKE_BINARY_DIR}/src/runtime")

  add_dependencies(configure_runtime lfortran)

  add_custom_target(build_runtime
    ALL
    COMMAND "${CMAKE_COMMAND}" --build  "${CMAKE_BINARY_DIR}/src/runtime" -j1
    WORKING_DIRECTORY "${CMAKE_BINARY_DIR}/src/runtime")

  add_dependencies(build_runtime configure_runtime)

  # This is called after lfortran has been installed
  # For more info https://stackoverflow.com/a/29979349/16568788
  add_subdirectory(cmake/postinstall)

  install(CODE "set(CMAKE_COMMAND \"${CMAKE_COMMAND}\")")
  install(CODE "set(CMAKE_SOURCE_DIR \"${CMAKE_SOURCE_DIR}\")")
  install(CODE "set(CMAKE_BINARY_DIR \"${CMAKE_BINARY_DIR}\")")
endif()
