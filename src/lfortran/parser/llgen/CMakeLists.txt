# The parser generator, a C program that build0.sh builds and runs on the
# host before the rest of LFortran is configured, so it is a project of its
# own. The target `generate` builds it and generates the parser from the
# grammar.
cmake_minimum_required(VERSION 3.10 FATAL_ERROR)

project(llgen LANGUAGES C)

if (NOT CMAKE_BUILD_TYPE)
    set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
endif ()

add_executable(llgen check.c gen.c grammar.c llgen.c regex.c util.c)
set_target_properties(llgen PROPERTIES C_STANDARD 11 C_STANDARD_REQUIRED ON)
if (MSVC)
    target_compile_definitions(llgen PRIVATE _CRT_SECURE_NO_WARNINGS)
endif ()

set(PARSER_DIR ${CMAKE_CURRENT_SOURCE_DIR}/..)
add_custom_target(generate
    COMMAND llgen ${PARSER_DIR}/ll_parser.ll ${PARSER_DIR}/ll_parser_rules.h
        ${PARSER_DIR}/tokens.h
    WORKING_DIRECTORY ${PARSER_DIR}
    VERBATIM)
