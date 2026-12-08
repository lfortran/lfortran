# Compile the sources of separate_compilation_85 twice with
# --separate-compilation, into the directories 1 and 2. Every modfile and
# object file must be the same both times (#17332). Then recompile the first
# two modules in 1, as an incremental build does after they are touched: the
# program, which loads the modfile of separate_compilation_85_c from before,
# must still compile, link and run.
if (NOT DEFINED COMPILER OR NOT DEFINED SOURCE_DIR OR NOT DEFINED WORKDIR)
    message(FATAL_ERROR "COMPILER, SOURCE_DIR and WORKDIR are required")
endif()

set(units separate_compilation_85a separate_compilation_85b
    separate_compilation_85c separate_compilation_85)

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

compile(1 separate_compilation_85a)
compile(1 separate_compilation_85b)
compile(1 separate_compilation_85)
set(objects "")
foreach(unit ${units})
    list(APPEND objects ${WORKDIR}/1/${unit}.o)
endforeach()
run_command(${COMPILER} ${objects} -o ${WORKDIR}/separate_compilation_85)
run_command(${WORKDIR}/separate_compilation_85)
