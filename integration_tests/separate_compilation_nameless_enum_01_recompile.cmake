# Recompiling a module defining nameless bind(c) enums under
# --separate-compilation must not invalidate downstream .mod files (#18727).
if (NOT DEFINED COMPILER OR NOT DEFINED SRCDIR OR NOT DEFINED WORKDIR)
    message(FATAL_ERROR "COMPILER, SRCDIR and WORKDIR are required")
endif()
if (NOT DEFINED OBJ_EXT OR OBJ_EXT STREQUAL "")
    set(OBJ_EXT ".o")
endif()
if (NOT DEFINED EXE_SUFFIX)
    set(EXE_SUFFIX "")
endif()

function(run_step desc)
    execute_process(
        COMMAND ${ARGN}
        WORKING_DIRECTORY "${WORKDIR}"
        RESULT_VARIABLE rc
        OUTPUT_VARIABLE out
        ERROR_VARIABLE err)
    if (NOT rc EQUAL 0)
        message(FATAL_ERROR "${desc} failed (${rc}):\n${out}${err}")
    endif()
endfunction()

file(REMOVE_RECURSE "${WORKDIR}")
file(MAKE_DIRECTORY "${WORKDIR}")

set(obj_a "${WORKDIR}/separate_compilation_nameless_enum_01a${OBJ_EXT}")
set(obj_b "${WORKDIR}/separate_compilation_nameless_enum_01b${OBJ_EXT}")
set(obj_c "${WORKDIR}/separate_compilation_nameless_enum_01c${OBJ_EXT}")
set(obj_p "${WORKDIR}/separate_compilation_nameless_enum_01${OBJ_EXT}")
set(exe "${WORKDIR}/separate_compilation_nameless_enum_01_exe${EXE_SUFFIX}")

run_step("compile 01a" "${COMPILER}" --separate-compilation -c "${SRCDIR}/separate_compilation_nameless_enum_01a.f90" -o "${obj_a}")
run_step("compile 01b" "${COMPILER}" --separate-compilation -c "${SRCDIR}/separate_compilation_nameless_enum_01b.f90" -o "${obj_b}")
run_step("compile 01c" "${COMPILER}" --separate-compilation -c "${SRCDIR}/separate_compilation_nameless_enum_01c.f90" -o "${obj_c}")
# Recompile the enum-defining modules without recompiling 01c:
run_step("recompile 01a" "${COMPILER}" --separate-compilation -c "${SRCDIR}/separate_compilation_nameless_enum_01a.f90" -o "${obj_a}")
run_step("recompile 01b" "${COMPILER}" --separate-compilation -c "${SRCDIR}/separate_compilation_nameless_enum_01b.f90" -o "${obj_b}")
run_step("compile 01" "${COMPILER}" --separate-compilation -c "${SRCDIR}/separate_compilation_nameless_enum_01.f90" -o "${obj_p}")
run_step("link" "${COMPILER}" --separate-compilation "${obj_a}" "${obj_b}" "${obj_c}" "${obj_p}" -o "${exe}")
run_step("run" "${exe}")
