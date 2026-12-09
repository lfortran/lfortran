cmake_minimum_required(VERSION 3.10 FATAL_ERROR)

set(CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake")

set(LFORTRAN_PROJECT_VERSION "0.0.0"
    CACHE STRING "LFortran project version passed from top-level CMake")

project(lfortran_unif_runtime VERSION ${LFORTRAN_PROJECT_VERSION} LANGUAGES C Fortran)
include(GNUInstallDirs)

set(LFORTRAN_NESTED_BUILD no
    CACHE BOOL "Whether we are being called from the LFortran build system")
set(WITH_COARRAY no
    CACHE BOOL "Build Caffeine/GASNet-EX into the LFortran runtime library")
set(CAFFEINE_SOURCE_DIR ""
    CACHE PATH "Path to Caffeine source directory")
set(ASSERT_SOURCE_DIR ""
    CACHE PATH "Path to Assert source directory (defaults to CAFFEINE_SOURCE_DIR/build/dependencies/assert)")
set(GASNET_PREFIX ""
    CACHE PATH "Path to GASNet-EX installation prefix")

if(NOT LFORTRAN_NESTED_BUILD AND NOT WITH_COARRAY)
    set(LFORTRAN_RUNTIME_FINAL_BUILD yes)
  add_subdirectory(legacy)
endif()

# See the TODO in the installation step below
set(CMAKE_Fortran_MODULE_DIRECTORY ${CMAKE_BINARY_DIR})
include_directories(${CMAKE_Fortran_MODULE_DIRECTORY})

set(LFORTRAN_COMPILER_STAMP "${CMAKE_BINARY_DIR}/lfortran_compiler.stamp")
add_custom_command(
  OUTPUT "${LFORTRAN_COMPILER_STAMP}"
  COMMAND "${CMAKE_COMMAND}" -E touch "${LFORTRAN_COMPILER_STAMP}"
  DEPENDS "${CMAKE_Fortran_COMPILER}"
  VERBATIM
  )

macro(lfortran_compile_runtime name dir)
  set_source_files_properties(
    ${dir}/${name}.f90
    PROPERTIES
    OBJECT_DEPENDS "${LFORTRAN_COMPILER_STAMP}"
    )
  add_library(${name} OBJECT ${dir}/${name}.f90)
  target_compile_options(${name} PUBLIC "--backend=cpp")
  set_target_properties(${name} PROPERTIES
    POSITION_INDEPENDENT_CODE False
    Fortran_PREPROCESS False)

  if(ARGN)
    add_dependencies(${name} ${ARGN})
  endif()
endmacro(lfortran_compile_runtime)

lfortran_compile_runtime(lfortran_intrinsic_iso_fortran_env pure)

lfortran_compile_runtime(lfortran_intrinsic_ieee_arithmetic pure)
add_dependencies(lfortran_intrinsic_ieee_arithmetic lfortran_intrinsic_iso_fortran_env)

lfortran_compile_runtime(lfortran_intrinsic_ieee_exceptions pure)

lfortran_compile_runtime(lfortran_intrinsic_iso_c_binding pure)

lfortran_compile_runtime(lfortran_intrinsic_custom custom)
add_dependencies(lfortran_intrinsic_custom lfortran_intrinsic_iso_c_binding)

lfortran_compile_runtime(omp_lib openmp)
add_dependencies(omp_lib lfortran_intrinsic_iso_c_binding)

lfortran_compile_runtime(lfortran_display impure)
add_dependencies(lfortran_display lfortran_intrinsic_iso_c_binding)

# Ideally this should be a target based install, not file based:
# install(DIRECTORY ${CMAKE_Fortran_MODULE_DIRECTORY}/ DESTINATION ${CMAKE_INSTALL_LIBDIR})
# but for historical reasons get_runtime_library_dir() looks under "/../../runtime"
# during tests.
# TODO: Change get_runtime_library_dir() to "/../../modfiles" for tests
set(LFORTRAN_RUNTIME_MOD_FILES
  ${CMAKE_Fortran_MODULE_DIRECTORY}/lfortran_intrinsic_custom.mod
  ${CMAKE_Fortran_MODULE_DIRECTORY}/lfortran_intrinsic_iso_fortran_env.mod
  ${CMAKE_Fortran_MODULE_DIRECTORY}/lfortran_intrinsic_ieee_arithmetic.mod
  ${CMAKE_Fortran_MODULE_DIRECTORY}/lfortran_intrinsic_ieee_exceptions.mod
  ${CMAKE_Fortran_MODULE_DIRECTORY}/lfortran_intrinsic_iso_c_binding.mod
  ${CMAKE_Fortran_MODULE_DIRECTORY}/omp_lib.mod
  ${CMAKE_Fortran_MODULE_DIRECTORY}/lfortran_display.mod
  )

install(
  FILES ${LFORTRAN_RUNTIME_MOD_FILES}
  DESTINATION ${CMAKE_INSTALL_LIBDIR}
  )

if(WITH_COARRAY)
  if(NOT CAFFEINE_SOURCE_DIR OR NOT EXISTS "${CAFFEINE_SOURCE_DIR}/src/prif.F90")
    message(FATAL_ERROR
      "WITH_COARRAY=yes requires CAFFEINE_SOURCE_DIR pointing to a Caffeine source tree (missing src/prif.F90)")
  endif()

  if(NOT ASSERT_SOURCE_DIR)
    set(ASSERT_SOURCE_DIR "${CAFFEINE_SOURCE_DIR}/build/dependencies/assert")
  endif()
  if(NOT EXISTS "${ASSERT_SOURCE_DIR}/src/assert_m.F90")
    message(FATAL_ERROR
      "WITH_COARRAY=yes requires ASSERT_SOURCE_DIR containing src/assert_m.F90 (checked ${ASSERT_SOURCE_DIR})")
  endif()

  if(GASNET_PREFIX)
    if(DEFINED ENV{PKG_CONFIG_PATH} AND NOT "$ENV{PKG_CONFIG_PATH}" STREQUAL "")
      set(ENV{PKG_CONFIG_PATH} "${GASNET_PREFIX}/lib/pkgconfig:$ENV{PKG_CONFIG_PATH}")
    else()
      set(ENV{PKG_CONFIG_PATH} "${GASNET_PREFIX}/lib/pkgconfig")
    endif()
  endif()

  find_package(PkgConfig REQUIRED)
  pkg_check_modules(GASNET REQUIRED gasnet-smp-seq)

  find_library(GASNET_SMP_SEQ_LIB
    NAMES gasnet-smp-seq
    PATHS ${GASNET_LIBRARY_DIRS} "${GASNET_PREFIX}/lib"
    NO_DEFAULT_PATH
    REQUIRED)

  set(CAFFEINE_MOD_DIR "${CMAKE_BINARY_DIR}/caffeine_mods")
  file(MAKE_DIRECTORY "${CAFFEINE_MOD_DIR}")

  if(NOT libasr_SOURCE_DIR)
    set(libasr_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../libasr")
  endif()
  if(NOT libasr_BINARY_DIR)
    set(libasr_BINARY_DIR "${libasr_SOURCE_DIR}")
  endif()

  # 1. Caffeine C runtime (caffeine.c + dlmalloc)
  add_library(lfortran_caffeine_c OBJECT
    "${CAFFEINE_SOURCE_DIR}/src/caffeine/caffeine.c"
    "${CAFFEINE_SOURCE_DIR}/src/dlmalloc/dl_malloc.c"
  )
  set_target_properties(lfortran_caffeine_c PROPERTIES POSITION_INDEPENDENT_CODE ON)
  target_include_directories(lfortran_caffeine_c PRIVATE
    ${GASNET_INCLUDE_DIRS}
    "${libasr_SOURCE_DIR}/runtime"
    "${CAFFEINE_SOURCE_DIR}/include"
    "${CAFFEINE_SOURCE_DIR}/src/caffeine"
    "${CAFFEINE_SOURCE_DIR}/src/dlmalloc"
  )
  target_compile_options(lfortran_caffeine_c PRIVATE
    ${GASNET_CFLAGS_OTHER}
    -Wno-error
    -Wno-unused
    -Wno-unused-parameter
    -Wno-address
  )

  # 2. Preprocess assert_m.F90 so the renamed module matches the filename
  set(CAFFEINE_ASSERT_SRC "${CMAKE_BINARY_DIR}/caffeine_mods/caf_caffiene_assert_m.F90")
  add_custom_command(
    OUTPUT "${CAFFEINE_ASSERT_SRC}"
    COMMAND "${CMAKE_Fortran_COMPILER}"
      --cpp -Dassert_m=caf_caffiene_assert_m
      "-I${ASSERT_SOURCE_DIR}/include"
      -E "${ASSERT_SOURCE_DIR}/src/assert_m.F90"
      -o "${CAFFEINE_ASSERT_SRC}"
    DEPENDS "${ASSERT_SOURCE_DIR}/src/assert_m.F90" "${LFORTRAN_COMPILER_STAMP}"
    COMMENT "Preprocessing Caffeine assert_m.F90"
    VERBATIM
  )

  set(CAFFEINE_FFLAGS
    -fPIC
    -O3
    --cpp
    --realloc-lhs-arrays
    --no-style-suggestions
    --implicit-argument-casting
    --separate-compilation
    -Dassert_m=caf_caffiene_assert_m
    -DCAF_NETWORK_SMP
    "-I${CMAKE_Fortran_MODULE_DIRECTORY}"
    "-I${CAFFEINE_MOD_DIR}"
    "-I${CAFFEINE_SOURCE_DIR}/include"
    "-I${ASSERT_SOURCE_DIR}/include"
  )

  set(CAFFEINE_OBJ_DIR "${CMAKE_BINARY_DIR}/caffeine_objs")
  file(MAKE_DIRECTORY "${CAFFEINE_OBJ_DIR}")

  function(lfortran_compile_caffeine_f90 out_var dep_list)
    set(objs "")
    foreach(src ${ARGN})
      get_filename_component(base "${src}" NAME_WE)
      set(obj "${CAFFEINE_OBJ_DIR}/${base}.o")
      add_custom_command(
        OUTPUT "${obj}"
        COMMAND "${CMAKE_Fortran_COMPILER}"
          ${CAFFEINE_FFLAGS}
          -J "${CAFFEINE_MOD_DIR}"
          -c "${src}" -o "${obj}"
        DEPENDS "${src}" "${LFORTRAN_COMPILER_STAMP}" ${dep_list}
        COMMENT "Building Caffeine Fortran object ${base}.o"
        VERBATIM
      )
      list(APPEND objs "${obj}")
    endforeach()
    set(${out_var} "${objs}" PARENT_SCOPE)
  endfunction()

  lfortran_compile_caffeine_f90(CAFFEINE_ASSERT_OBJ
    "lfortran_intrinsic_iso_c_binding;lfortran_intrinsic_iso_fortran_env"
    "${CAFFEINE_ASSERT_SRC}"
  )
  lfortran_compile_caffeine_f90(CAFFEINE_PRIF_OBJ
    "${CAFFEINE_ASSERT_OBJ}"
    "${CAFFEINE_SOURCE_DIR}/src/prif.F90"
  )
  lfortran_compile_caffeine_f90(CAFFEINE_PRIF_PRIVATE_OBJ
    "${CAFFEINE_PRIF_OBJ}"
    "${CAFFEINE_SOURCE_DIR}/src/caffeine/prif_private_s.F90"
  )

  file(GLOB CAFFEINE_SUBMODULE_SRCS "${CAFFEINE_SOURCE_DIR}/src/caffeine/*_s.F90")
  list(REMOVE_ITEM CAFFEINE_SUBMODULE_SRCS
    "${CAFFEINE_SOURCE_DIR}/src/caffeine/prif_private_s.F90"
  )
  list(SORT CAFFEINE_SUBMODULE_SRCS)

  lfortran_compile_caffeine_f90(CAFFEINE_SUBMODULE_OBJS
    "${CAFFEINE_PRIF_PRIVATE_OBJ}"
    ${CAFFEINE_SUBMODULE_SRCS}
  )

  set(CAFFEINE_FORTRAN_OBJS
    ${CAFFEINE_ASSERT_OBJ}
    ${CAFFEINE_PRIF_OBJ}
    ${CAFFEINE_PRIF_PRIVATE_OBJ}
    ${CAFFEINE_SUBMODULE_OBJS}
  )
  add_custom_target(lfortran_caffeine_fortran DEPENDS ${CAFFEINE_FORTRAN_OBJS})

  set(LFORTRAN_COARRAY_OBJECTS
    $<TARGET_OBJECTS:lfortran_caffeine_c>
    ${CAFFEINE_FORTRAN_OBJS}
  )
  set(LFORTRAN_COARRAY_FORTRAN_OBJS ${CAFFEINE_FORTRAN_OBJS})
  set(LFORTRAN_COARRAY_DEPS lfortran_caffeine_fortran)
  set(LFORTRAN_COARRAY_LIBS "${GASNET_SMP_SEQ_LIB}")
  if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    list(APPEND LFORTRAN_COARRAY_LIBS rt)
  endif()

  set(LFORTRAN_RUNTIME_FINAL_BUILD yes)
  add_subdirectory(legacy)
endif()
