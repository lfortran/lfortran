# Compile the sources of separate_compilation_91 twice with
# --separate-compilation, into the directories 1 and 2. Every modfile and
# object file must be the same both times (#17332). Then recompile the first
# two modules in 1, as an incremental build does after they are touched: the
# program, which loads the modfile of separate_compilation_91_c from before,
# must still compile, link and run.
if (NOT DEFINED COMPILER OR NOT DEFINED SOURCE_DIR OR NOT DEFINED WORKDIR)
    message(FATAL_ERROR "COMPILER, SOURCE_DIR and WORKDIR are required")
endif()

set(units separate_compilation_91a separate_compilation_91b
    separate_compilation_91c separate_compilation_91)

function(run_command)
    execute_process(
        COMMAND ${ARGN}
        WORKING_DIRECTORY ${WORKDIR}
        RESULT_VARIABLE rc
        OUTPUT_VARIABLE out
        ERROR_VARIABLE err)
    if (NOT rc EQUAL 0)
        message(FATAL_ERROR "'${ARGN}' failed (${rc}): ${out}${err}")
    endif()
endfunction()

function(compile dir unit)
    run_command(${COMPILER} --separate-compilation -c
        ${SOURCE_DIR}/${unit}.f90 -o ${WORKDIR}/${dir}/${unit}.o
        -J ${WORKDIR}/${dir} -I ${WORKDIR}/${dir})
endfunction()

file(REMOVE_RECURSE "${WORKDIR}")
foreach(dir 1 2)
    file(MAKE_DIRECTORY "${WORKDIR}/${dir}")
    foreach(unit ${units})
        compile(${dir} ${unit})
    endforeach()
endforeach()

file(GLOB files RELATIVE "${WORKDIR}/1" "${WORKDIR}/1/*.mod" "${WORKDIR}/1/*.o")
list(LENGTH files nfiles)
# 3 modfiles and 4 object files
if (NOT nfiles EQUAL 7)
    message(FATAL_ERROR "expected 7 modfiles and object files, got: ${files}")
endif()
foreach(file ${files})
    execute_process(
        COMMAND ${CMAKE_COMMAND} -E compare_files
            ${WORKDIR}/1/${file} ${WORKDIR}/2/${file}
        RESULT_VARIABLE rc)
    if (NOT rc EQUAL 0)
        message(FATAL_ERROR "${file} differs between two compilations")
    endif()
endforeach()

compile(1 separate_compilation_91a)
compile(1 separate_compilation_91b)
compile(1 separate_compilation_91)
set(objects "")
foreach(unit ${units})
    list(APPEND objects ${WORKDIR}/1/${unit}.o)
endforeach()
run_command(${COMPILER} ${objects} -o ${WORKDIR}/separate_compilation_91)
run_command(${WORKDIR}/separate_compilation_91)

# --dump-all-passes under --separate-compilation must also run with the
# deterministic unit ID so unique_symbols mangles per-unit helpers.
file(MAKE_DIRECTORY "${WORKDIR}/dump")
execute_process(
    COMMAND "${COMPILER}" --dump-all-passes --separate-compilation -c
        "${SOURCE_DIR}/separate_compilation_91b.f90"
        -o "${WORKDIR}/dump/separate_compilation_91b.o"
        -I "${WORKDIR}/1" -J "${WORKDIR}/dump"
    WORKING_DIRECTORY "${WORKDIR}/dump"
    RESULT_VARIABLE rc
    OUTPUT_VARIABLE out
    ERROR_VARIABLE err)
if (NOT rc EQUAL 0)
    message(FATAL_ERROR "--dump-all-passes failed (${rc}): ${out}${err}")
endif()
file(GLOB unique_dump "${WORKDIR}/dump/pass_*_unique_symbols.clj")
list(LENGTH unique_dump ndumps)
if (NOT ndumps EQUAL 1)
    message(FATAL_ERROR "expected 1 unique_symbols dump, got: ${unique_dump}")
endif()
file(READ "${unique_dump}" dump_content)
if (NOT dump_content MATCHES "_lcompilers_optimization_modulo_i32_[0-9]+_[A-Za-z0-9]+")
    message(FATAL_ERROR "unique_symbols dump did not mangle modulo helper with unit ID")
endif()
