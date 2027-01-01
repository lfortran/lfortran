# Require the LLVM IR of one Fortran file to be under LIMIT characters.
if (NOT DEFINED COMPILER OR NOT DEFINED SOURCE OR NOT DEFINED LIMIT)
    message(FATAL_ERROR "COMPILER, SOURCE and LIMIT are required")
endif()

execute_process(
    COMMAND ${COMPILER} --show-llvm ${SOURCE}
    RESULT_VARIABLE compile_rc
    OUTPUT_VARIABLE llvm_ir
    ERROR_VARIABLE compile_err)
if (NOT compile_rc EQUAL 0)
    message(FATAL_ERROR "compilation failed (${compile_rc}): ${compile_err}")
endif()
string(LENGTH "${llvm_ir}" nbytes)
message(STATUS "LLVM IR of ${SOURCE}: ${nbytes} characters")
if (nbytes LESS 1000 OR nbytes GREATER_EQUAL ${LIMIT})
    message(FATAL_ERROR "the LLVM IR has ${nbytes} characters; limit is ${LIMIT}")
endif()
