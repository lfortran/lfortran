set(SRC
    ${CMAKE_CURRENT_SOURCE_DIR}/../../../src/libasr/runtime/lfortran_intrinsics.c
)

if(WIN32)
  set(MATH_LIBRARIES "" CACHE STRING "math library")
else()
  set(MATH_LIBRARIES "m" CACHE STRING "math library")
endif()
mark_as_advanced( MATH_LIBRARIES )

if (LFORTRAN_COARRAY_FORTRAN_OBJS)
    set_source_files_properties(${LFORTRAN_COARRAY_FORTRAN_OBJS} PROPERTIES
        EXTERNAL_OBJECT TRUE
        GENERATED TRUE
    )
endif()

if(NOT WITH_COARRAY OR LFORTRAN_RUNTIME_FINAL_BUILD)
add_library(lfortran_runtime SHARED ${SRC} ${LFORTRAN_COARRAY_OBJECTS})
target_include_directories(lfortran_runtime BEFORE PUBLIC ${libasr_SOURCE_DIR}/..)
target_include_directories(lfortran_runtime BEFORE PUBLIC ${libasr_BINARY_DIR}/..)
target_link_libraries(lfortran_runtime PRIVATE ${MATH_LIBRARIES} ${LFORTRAN_COARRAY_LIBS})
if (LFORTRAN_COARRAY_DEPS)
    add_dependencies(lfortran_runtime ${LFORTRAN_COARRAY_DEPS})
endif()
if (CMAKE_SYSTEM_NAME STREQUAL "Linux")
    # Stream files read by the shared runtime are read ahead by helper threads.
    find_package(Threads)
    if (Threads_FOUND)
        target_link_libraries(lfortran_runtime PRIVATE Threads::Threads)
        target_compile_definitions(lfortran_runtime PRIVATE
            LFORTRAN_READAHEAD_THREADS)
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
endif()

add_library(lfortran_runtime_static STATIC ${SRC} ${LFORTRAN_COARRAY_OBJECTS})
target_include_directories(lfortran_runtime_static BEFORE PUBLIC ${libasr_SOURCE_DIR}/..)
target_include_directories(lfortran_runtime_static BEFORE PUBLIC ${libasr_BINARY_DIR}/..)
target_link_libraries(lfortran_runtime_static PRIVATE ${MATH_LIBRARIES})
if (LFORTRAN_COARRAY_DEPS)
    add_dependencies(lfortran_runtime_static ${LFORTRAN_COARRAY_DEPS})
endif()
if (HAVE_INTERNAL_ALLOC_CHECK)
    target_compile_definitions(lfortran_runtime_static PRIVATE LFORTRAN_INTERNAL_ALLOC_CHECK)
endif()
if(NOT WITH_COARRAY OR LFORTRAN_RUNTIME_FINAL_BUILD)
set_target_properties(lfortran_runtime_static PROPERTIES
    LIBRARY_OUTPUT_DIRECTORY ..
    # The driver looks for liblfortran_runtime_static.a next to the shared
    # runtime. LIBRARY_OUTPUT_DIRECTORY does not move a static archive.
    ARCHIVE_OUTPUT_DIRECTORY ..)
endif()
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

if(NOT WITH_COARRAY OR LFORTRAN_RUNTIME_FINAL_BUILD)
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
endif()
