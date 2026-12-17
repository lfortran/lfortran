#!/usr/bin/env shell
# This is a cross-platform `shell` script.

# `ci/stage_build.sh <build_dir>`: copy the compiler and runtime built in
# <build_dir> into src/, for the test scripts that run the in-tree compiler.
# Pass the build directory relative to the project root: forward slashes keep
# the globs below working on Windows.

set -ex

build_dir="$1"

if [[ $WIN == "1" ]]; then # Windows
    cp "$build_dir/src/bin/lfortran.exe" src/bin
    cp "$build_dir"/src/runtime/lfortran_runtime* src/runtime/
else # Linux or macOS
    cp "$build_dir/src/bin/lfortran" src/bin
    cp "$build_dir"/src/runtime/liblfortran_runtime* src/runtime/
    for f in lfortran_crt1.o lfortran_crti.o lfortran_crtn.o lfortran_crtbegin.o liblfortran_nonshared.a; do
        if [ -f "$build_dir/src/runtime/$f" ]; then
            cp "$build_dir/src/runtime/$f" src/runtime/
        fi
    done
    if [ -f "$build_dir/src/runtime/crt/libclang_rt.builtins.a" ]; then
        mkdir -p src/runtime/crt
        cp "$build_dir"/src/runtime/crt/clang_rt.crt*.o "$build_dir"/src/runtime/crt/libclang_rt.builtins.a src/runtime/crt/
    fi
    if [ -d "$build_dir/src/runtime/crt/host-libs" ]; then
        mkdir -p src/runtime/crt/host-libs
        cp "$build_dir"/src/runtime/crt/host-libs/lib*.so src/runtime/crt/host-libs/
    fi
fi
cp "$build_dir"/src/runtime/*.mod src/runtime/
