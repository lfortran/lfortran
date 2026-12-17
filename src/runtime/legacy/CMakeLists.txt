set(SRC
    ${CMAKE_CURRENT_SOURCE_DIR}/../../../src/libasr/runtime/lfortran_intrinsics.c
)

if(WIN32)
  set(MATH_LIBRARIES "" CACHE STRING "math library")
else()
  set(MATH_LIBRARIES "m" CACHE STRING "math library")
endif()
mark_as_advanced( MATH_LIBRARIES )

# Not every C library has all C99 long double complex functions: FreeBSD's
# libm, for example, lacks ccosl, csinl and ctanl. The complex(10) routines of
# the runtime call each one that exists (LFORTRAN_HAVE_<FUNCTION>) and compute
# the others themselves. Configure with -DLFORTRAN_HAVE_<FUNCTION>=OFF to test
# that path. MSVC has no complex(10).
set(COMPLEX_LONG_DOUBLE_DEFINITIONS "")
if (NOT MSVC)
    include(CheckSymbolExists)
    set(_saved_required_libraries "${CMAKE_REQUIRED_LIBRARIES}")
    set(_saved_required_quiet "${CMAKE_REQUIRED_QUIET}")
    set(CMAKE_REQUIRED_LIBRARIES ${MATH_LIBRARIES})
    set(CMAKE_REQUIRED_QUIET ON)
    set(_missing "")
    foreach(_function csqrtl cexpl clogl cpowl csinl ccosl ctanl csinhl ccoshl
            ctanhl casinl cacosl catanl casinhl cacoshl catanhl)
        string(TOUPPER ${_function} _have)
        set(_have LFORTRAN_HAVE_${_have})
        check_symbol_exists(${_function} "complex.h" ${_have})
        if (${_have})
            list(APPEND COMPLEX_LONG_DOUBLE_DEFINITIONS ${_have})
        else()
            list(APPEND _missing ${_function})
        endif()
    endforeach()
    set(CMAKE_REQUIRED_LIBRARIES "${_saved_required_libraries}")
    set(CMAKE_REQUIRED_QUIET "${_saved_required_quiet}")
    if (_missing)
        string(REPLACE ";" " " _missing "${_missing}")
        message(STATUS "Runtime computes long double complex functions "
            "missing from the C library: ${_missing}")
    endif()
endif()

add_library(lfortran_runtime SHARED ${SRC})
target_include_directories(lfortran_runtime BEFORE PUBLIC ${libasr_SOURCE_DIR}/..)
target_include_directories(lfortran_runtime BEFORE PUBLIC ${libasr_BINARY_DIR}/..)
target_link_libraries(lfortran_runtime PRIVATE ${MATH_LIBRARIES})
target_compile_definitions(lfortran_runtime PRIVATE
    ${COMPLEX_LONG_DOUBLE_DEFINITIONS})
if (CMAKE_SYSTEM_NAME STREQUAL "Linux")
    # Stream files read by the shared runtime are read ahead by helper threads.
    find_package(Threads)
    if (Threads_FOUND)
        target_link_libraries(lfortran_runtime PRIVATE Threads::Threads)
        target_compile_definitions(lfortran_runtime PRIVATE
            LFORTRAN_READAHEAD_THREADS)
    endif()
    if (LFORTRAN_STATIC_LIBSTDCXX)
        if (CMAKE_C_COMPILER_ID STREQUAL "GNU" OR
                CMAKE_C_COMPILER_ID MATCHES Clang)
            target_link_options(lfortran_runtime PRIVATE -static-libgcc)
        endif()
    endif()
endif()
if (HAVE_INTERNAL_ALLOC_CHECK)
    target_compile_definitions(lfortran_runtime PRIVATE LFORTRAN_INTERNAL_ALLOC_CHECK)
endif()
set_target_properties(lfortran_runtime PROPERTIES
  VERSION ${PROJECT_VERSION}
  SOVERSION ${PROJECT_VERSION_MAJOR})
set_target_properties(lfortran_runtime PROPERTIES
  LIBRARY_OUTPUT_DIRECTORY ..)

add_library(lfortran_runtime_static STATIC ${SRC})
target_include_directories(lfortran_runtime_static BEFORE PUBLIC ${libasr_SOURCE_DIR}/..)
target_include_directories(lfortran_runtime_static BEFORE PUBLIC ${libasr_BINARY_DIR}/..)
target_link_libraries(lfortran_runtime_static PRIVATE ${MATH_LIBRARIES})
target_compile_definitions(lfortran_runtime_static PRIVATE
    ${COMPLEX_LONG_DOUBLE_DEFINITIONS})
if (HAVE_INTERNAL_ALLOC_CHECK)
    target_compile_definitions(lfortran_runtime_static PRIVATE LFORTRAN_INTERNAL_ALLOC_CHECK)
endif()
set_target_properties(lfortran_runtime_static PROPERTIES
    LIBRARY_OUTPUT_DIRECTORY ..
    # The driver looks for liblfortran_runtime_static.a next to the shared
    # runtime. LIBRARY_OUTPUT_DIRECTORY does not move a static archive.
    ARCHIVE_OUTPUT_DIRECTORY ..)
if (WIN32)
    # Static and import libraries (ARCHIVE) and DLLs (RUNTIME) go next to the
    # runtime modules too, where the driver looks for them.
    set_target_properties(lfortran_runtime lfortran_runtime_static PROPERTIES
        ARCHIVE_OUTPUT_DIRECTORY ..
        RUNTIME_OUTPUT_DIRECTORY ..)
endif()

if(WITH_TARGET_WASM)

    if ((NOT (DEFINED ENV{EMSDK_PATH})) AND (NOT (DEFINED ENV{WASI_SDK_PATH})))
        message(FATAL_ERROR "Atleast one of `EMSDK_PATH` or `WASI_SDK_PATH` must be available to target `WASM`")
    endif()

    # Next to the native runtime libraries, where the driver looks for them.
    set(WASM_RUNTIME_DIR ${CMAKE_CURRENT_BINARY_DIR}/..)

    if (DEFINED ENV{EMSDK_PATH})
        set(WASM_EMCC_OBJ ${WASM_RUNTIME_DIR}/lfortran_runtime_wasm_emcc.o)
        add_custom_command(OUTPUT ${WASM_EMCC_OBJ}
            COMMAND $ENV{EMSDK_PATH}/upstream/emscripten/emcc -I${libasr_SOURCE_DIR}/.. -I${libasr_BINARY_DIR}/.. -DCOMPILE_TO_WASM
                -c --target=wasm32-unknown-emscripten ${SRC} -o ${WASM_EMCC_OBJ}
            COMMENT "Cross compiling the runtime to ${WASM_EMCC_OBJ}"
            DEPENDS ${SRC})
        add_custom_target(lfortran_runtime_wasm_emcc ALL DEPENDS ${WASM_EMCC_OBJ})
        install(FILES ${WASM_EMCC_OBJ}
            DESTINATION ${CMAKE_INSTALL_LIBDIR})
    endif()

    if (DEFINED ENV{WASI_SDK_PATH})
        set(WASM_WASI_OBJ ${WASM_RUNTIME_DIR}/lfortran_runtime_wasm_wasi.o)
        add_custom_command(OUTPUT ${WASM_WASI_OBJ}
            COMMAND $ENV{WASI_SDK_PATH}/bin/clang -I${libasr_SOURCE_DIR}/.. -I${libasr_BINARY_DIR}/.. -DCOMPILE_TO_WASM
                -D_WASI_EMULATED_PROCESS_CLOCKS -c --target=wasm32-wasip1 ${SRC} -o ${WASM_WASI_OBJ}
            COMMENT "Cross compiling the runtime to ${WASM_WASI_OBJ}"
            DEPENDS ${SRC})
        add_custom_target(lfortran_runtime_wasm_wasi ALL DEPENDS ${WASM_WASI_OBJ})
        install(FILES ${WASM_WASI_OBJ}
            DESTINATION ${CMAKE_INSTALL_LIBDIR})
    endif()
endif()

install(TARGETS lfortran_runtime_static
    RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
    ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
    LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
)

install(TARGETS lfortran_runtime
  RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
  ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
  LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
)

if (HAVE_LFORTRAN_LLD AND CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT EMSCRIPTEN
        AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64|aarch64|arm64|riscv64|ppc64le|powerpc64le)$")
    set(LFORTRAN_CRT_DIR "${CMAKE_CURRENT_BINARY_DIR}/..")
    function(add_lfortran_crt_object name)
        add_library(${name}_obj OBJECT ../crt/${name}.c)
        set_target_properties(${name}_obj PROPERTIES INTERPROCEDURAL_OPTIMIZATION OFF)
        target_compile_options(${name}_obj PRIVATE
            -fPIC -g0 -fno-lto -fno-stack-protector
            -fno-asynchronous-unwind-tables -fno-unwind-tables)
        set(output "${LFORTRAN_CRT_DIR}/${name}.o")
        add_custom_command(
            OUTPUT "${output}"
            COMMAND ${CMAKE_COMMAND} -E copy $<TARGET_OBJECTS:${name}_obj> "${output}"
            DEPENDS ${name}_obj $<TARGET_OBJECTS:${name}_obj>
            VERBATIM
        )
        add_custom_target(${name} ALL DEPENDS "${output}")
        install(FILES "${output}" DESTINATION "${CMAKE_INSTALL_LIBDIR}")
    endfunction()
    add_lfortran_crt_object(lfortran_crt1)
    add_lfortran_crt_object(lfortran_crti)
    add_lfortran_crt_object(lfortran_crtn)
    if (LLVM_VERSION_MAJOR LESS 16)
        add_lfortran_crt_object(lfortran_crtbegin)
    endif()

    # Fallback wrappers for direct libc.so.6 links on runtime-only hosts.
    # Keep each hidden symbol in a separate archive member so extracting one
    # wrapper cannot change the visibility of a symbol from a user object.
    add_library(lfortran_nonshared STATIC ../crt/atexit.c ../crt/at_quick_exit.c
        ../crt/pthread_atfork.c ../crt/stat.c ../crt/fstat.c ../crt/lstat.c
        ../crt/fstatat.c ../crt/stat64.c ../crt/fstat64.c ../crt/lstat64.c
        ../crt/fstatat64.c ../crt/mknod.c ../crt/mknodat.c)
    set_target_properties(lfortran_nonshared PROPERTIES
        POSITION_INDEPENDENT_CODE ON ARCHIVE_OUTPUT_DIRECTORY ..
        UNITY_BUILD OFF INTERPROCEDURAL_OPTIMIZATION OFF)
    target_compile_options(lfortran_nonshared PRIVATE -fno-lto)
    install(TARGETS lfortran_nonshared ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}")

    # Keep each division helper independently extractable so a user object
    # can supply one without having to supply all of them.
    add_library(lfortran_runtime_div STATIC ../crt/divsc3.c ../crt/divdc3.c
        ../crt/divxc3.c ../crt/divtc3.c)
    set_target_properties(lfortran_runtime_div PROPERTIES
        POSITION_INDEPENDENT_CODE ON ARCHIVE_OUTPUT_DIRECTORY ..
        UNITY_BUILD OFF INTERPROCEDURAL_OPTIMIZATION OFF C_VISIBILITY_PRESET hidden)
    target_compile_options(lfortran_runtime_div PRIVATE -fno-lto -fno-fast-math -ffp-contract=off)
    install(TARGETS lfortran_runtime_div ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}")

    # On runtime-only hosts, provide -l names even when a development package
    # is absent. The scripts resolve the host sonames at link time.
    function(add_lfortran_host_library_alias name soname)
        set(output "${LFORTRAN_CRT_DIR}/crt/host-libs/lib${name}.so")
        file(GENERATE OUTPUT "${output}" CONTENT "INPUT(-l:${soname})\n")
        install(FILES "${output}" DESTINATION "${CMAKE_INSTALL_LIBDIR}/crt/host-libs")
    endfunction()
    add_lfortran_host_library_alias(c libc.so.6)
    add_lfortran_host_library_alias(m libm.so.6)
    add_lfortran_host_library_alias(mvec libmvec.so.1)
    add_lfortran_host_library_alias(pthread libpthread.so.0)
    add_lfortran_host_library_alias(dl libdl.so.2)
    add_lfortran_host_library_alias(rt librt.so.1)
    add_lfortran_host_library_alias(util libutil.so.1)
    add_lfortran_host_library_alias(resolv libresolv.so.2)
    add_lfortran_host_library_alias(anl libanl.so.1)
    add_lfortran_host_library_alias(gcc_s libgcc_s.so.1)
    add_lfortran_host_library_alias(stdc++ libstdc++.so.6)

    # Pixi and packagers can supply a target resource directory. Stage only
    # the three link inputs, never the sanitizers or a build-prefix path.
    set(LFORTRAN_COMPILER_RT_DIR "$ENV{LFORTRAN_COMPILER_RT_DIR}" CACHE PATH
        "Directory containing the target compiler-rt files to bundle")
    if (LFORTRAN_COMPILER_RT_DIR)
        string(TOLOWER "${CMAKE_SYSTEM_PROCESSOR}" rt_arch)
        if (rt_arch STREQUAL "amd64")
            set(rt_arch x86_64)
        elseif (rt_arch STREQUAL "arm64")
            set(rt_arch aarch64)
        endif()
        set(rt_suffix "")
        if (EXISTS "${LFORTRAN_COMPILER_RT_DIR}/clang_rt.crtbegin-${rt_arch}.o")
            set(rt_suffix "-${rt_arch}")
        elseif (rt_arch STREQUAL "ppc64le" AND
                EXISTS "${LFORTRAN_COMPILER_RT_DIR}/clang_rt.crtbegin-powerpc64le.o")
            set(rt_suffix "-powerpc64le")
        endif()

        function(stage_compiler_rt stem ext)
            set(input "${LFORTRAN_COMPILER_RT_DIR}/${stem}${rt_suffix}.${ext}")
            set(output "${LFORTRAN_CRT_DIR}/crt/${stem}.${ext}")
            configure_file("${input}" "${output}" COPYONLY)
            install(FILES "${output}" DESTINATION "${CMAKE_INSTALL_LIBDIR}/crt")
        endfunction()
        stage_compiler_rt(clang_rt.crtbegin o)
        stage_compiler_rt(clang_rt.crtend o)
        stage_compiler_rt(libclang_rt.builtins a)
        # From llvm-project/compiler-rt/LICENSE.TXT (llvmorg-22.1.8).
        install(FILES ../crt/compiler-rt-LICENSE.TXT DESTINATION "${CMAKE_INSTALL_LIBDIR}/crt")
    endif()
endif()

# Install the header
install(
    FILES ../../../src/libasr/runtime/lfortran_intrinsics.h
        ../../../src/libasr/runtime/lfortran_stdin.h
        ../../../src/libasr/runtime/lfortran_interrupt.h
    DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/lfortran/impure
)

install(
    FILES ../../../src/libasr/runtime/ISO_Fortran_binding.h
    DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/lfortran
)
