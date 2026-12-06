#!/usr/bin/env bash

# `pixi run build-release [cmake_args...]` runs this with the Prefix `shell` as
# `build_release.sh <build_dir> [cmake_args...]`. Builds without Pixi run it
# with Bash. Keep to syntax that both support.

set -e
set -x

build_dir="${1:-.}"
if [ "$#" -gt 0 ]; then
    shift
fi
# Build another source tree, such as an unpacked source tarball.
source_dir="${LFORTRAN_SOURCE_DIR:-.}"

cmake \
    -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_CXX_FLAGS_RELEASE="-Wall -Wextra -O3 -funroll-loops -DNDEBUG" \
    -DWITH_LLVM=yes \
    -DWITH_LSP=yes \
    -DLFORTRAN_BUILD_ALL=yes \
    -DWITH_STACKTRACE=no \
    -DWITH_RUNTIME_STACKTRACE=yes \
    -DUSE_DYNAMIC_ZSTD=no \
    -DCMAKE_PREFIX_PATH="$CMAKE_PREFIX_PATH_LFORTRAN;$CONDA_PREFIX" \
    -DCMAKE_INSTALL_PREFIX="$(pwd)/inst" \
    -DCMAKE_INSTALL_LIBDIR=share/lfortran/lib \
    -DCMAKE_EXPORT_COMPILE_COMMANDS=yes \
    -DCMAKE_COLOR_DIAGNOSTICS=ON \
    -G Ninja \
    -S "$source_dir" -B "$build_dir" \
    "$@"
cmake --build "$build_dir" --target install
