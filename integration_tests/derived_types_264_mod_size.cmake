# Compile one Fortran file with lfortran -c and require every .mod under LIMIT.
if (NOT DEFINED COMPILER OR NOT DEFINED SOURCE OR NOT DEFINED WORKDIR)
    message(FATAL_ERROR "COMPILER, SOURCE and WORKDIR are required")
endif()
if (NOT DEFINED LIMIT)
    set(LIMIT 65536)
endif()

file(REMOVE_RECURSE "${WORKDIR}")
file(MAKE_DIRECTORY "${WORKDIR}")
execute_process(
    COMMAND ${COMPILER} -c ${SOURCE} -J ${WORKDIR}
    WORKING_DIRECTORY ${WORKDIR}
    RESULT_VARIABLE compile_rc
    OUTPUT_VARIABLE compile_out
    ERROR_VARIABLE compile_err)
if (NOT compile_rc EQUAL 0)
    message(FATAL_ERROR
        "compilation failed (${compile_rc}): ${compile_out}${compile_err}")
endif()

file(GLOB mods "${WORKDIR}/*.mod")
list(LENGTH mods nmods)
if (nmods LESS 1)
    message(FATAL_ERROR "no .mod files produced in ${WORKDIR}")
endif()
foreach(mod ${mods})
    file(SIZE "${mod}" nbytes)
    message(STATUS "${mod}: ${nbytes} bytes")
    if (nbytes GREATER_EQUAL ${LIMIT})
        message(FATAL_ERROR "${mod} is ${nbytes} bytes; limit is ${LIMIT}")
    endif()
endforeach()
