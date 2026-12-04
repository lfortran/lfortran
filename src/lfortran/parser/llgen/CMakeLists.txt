# The parser generator, a C program that build0.sh builds and runs on the
# host before the rest of LFortran is configured, so it is a project of its
# own. The target `generate` builds it and generates the parser from the
# grammar.
cmake_minimum_required(VERSION 3.10 FATAL_ERROR)

project(llgen LANGUAGES C)

if (NOT CMAKE_BUILD_TYPE)
    set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
endif ()

# corec (https://github.com/certik/corec), vendored in corec/: memory,
# containers, strings, I/O and the platform layer
set(COREC_SOURCES
    corec/base/arena.c corec/base/assert.c corec/base/buddy.c
    corec/base/exit.c corec/base/format.c corec/base/io.c corec/base/mem.c
    corec/base/numconv.c corec/base/regex.c corec/base/scratch.c
    corec/base/sort.c corec/base/strbuf.c corec/base/string.c)
if (WIN32)
    list(APPEND COREC_SOURCES corec/platform/platform_windows.c)
elseif (APPLE)
    list(APPEND COREC_SOURCES corec/platform/platform_macos.c)
else ()
    list(APPEND COREC_SOURCES corec/platform/platform_linux.c)
endif ()

add_executable(llgen check.c gen.c grammar.c llgen.c util.c ${COREC_SOURCES})
set_target_properties(llgen PROPERTIES C_STANDARD 11 C_STANDARD_REQUIRED ON)
target_include_directories(llgen PRIVATE corec)
# The C runtime provides the entry point (main calls platform_init) and
# memcpy/memset
target_compile_definitions(llgen PRIVATE PLATFORM_SKIP_ENTRY
    COREC_STDLIB_PROVIDES_MEM)
if (MSVC)
    target_compile_options(llgen PRIVATE /Zc:preprocessor)
endif ()

set(PARSER_DIR ${CMAKE_CURRENT_SOURCE_DIR}/..)
add_custom_target(generate
    COMMAND llgen ${PARSER_DIR}/ll_parser.ll ${PARSER_DIR}/ll_parser_rules.h
        ${PARSER_DIR}/tokens.h
    WORKING_DIRECTORY ${PARSER_DIR}
    VERBATIM)
