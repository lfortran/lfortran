#/usr/bin/env bash

complete \
    -W "-h --help --help=warnings -S -c -o -v -E -I -L -l -J -g -D -U -O0 -O1 -O2 -O3 -Os -Ofast --fast --fast-safe --no-fast-math --array-bounds-checking --no-array-bounds-checking --version --cpp --fixed-form --fixed-line-length= --show-prescan --show-tokens --show-ast --show-asr --clojure --with-intrinsic-mods --show-ast-f90 --color --no-color --pass --show-llvm --show-cpp --show-stacktrace --time-report --static --backend --openmp --warnings --warnings= --no-warnings --no-warnings= --warnings-as-errors --warnings-as-errors= --no-warnings-as-errors --no-warnings-as-errors= --style-suggestions --no-style-suggestions --implicit-typing --no-implicit-typing --implicit-argument-casting --no-implicit-argument-casting --realloc-lhs-arrays --no-realloc-lhs-arrays --default-integer-kind= --default-real-kind= --separate-compilation --pic --pie --linker-arg= --target --arch --cpu --tune --code-model fmt kernel mod pywrap" \
    -df \
    lfortran
