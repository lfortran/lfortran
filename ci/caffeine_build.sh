#!/usr/bin/env bash
# Build Caffeine, the PRIF runtime that `--coarray=true` programs link with,
# using this Pixi environment's LFortran. Installs into
# $LFORTRAN_BUILD_DIR/caffeine/inst and skips the build when it is already
# installed. Pass --force to rebuild, e.g. after changes to the coarray pass.
#
# Usage: pixi run -e llvm11 caffeine [--force]
set -euo pipefail

# Release 0.8.4, the commit ci/test_caffeine.sh tests.
commit=0f9ca691cbe6782838266a9bb5005ae187f253a2

force=false
case "${1:-}" in
  "") ;;
  --force) force=true ;;
  *) echo "usage: $0 [--force]" >&2; exit 2 ;;
esac

root="${LFORTRAN_BUILD_DIR:?run this script through a Pixi task}/caffeine"
src="$root/src"
prefix="$root/inst"

if [[ "$force" == false && -f "$prefix/lib/libcaffeine.a" ]]; then
  echo "Caffeine is already installed in $prefix (pass --force to rebuild)"
  exit 0
fi

rm -rf "$root"
git clone https://github.com/BerkeleyLab/caffeine.git "$src"
git -C "$src" checkout "$commit"

# Pixi puts $LFORTRAN_BUILD_DIR/src/bin first on PATH.
export FC=lfortran
if [[ $(uname -s) == Darwin ]] ; then
  # The macOS environments select Xcode's Clang (pixi.toml), which LFortran
  # also links with.
  export CC="${CC:-clang}"
  export CXX="${CXX:-clang++}"
else
  export CC=clang
  export CXX=clang++
fi
if [[ "${LFORTRAN_LINKER:-}" == gcc ]] ; then
  # The LLVM 7 and 8 environments: see ci/test_caffeine.sh.
  toolchain="--target=x86_64-conda-linux-gnu --gcc-toolchain=$CONDA_PREFIX"
  toolchain+=" --sysroot=$CONDA_PREFIX/x86_64-conda-linux-gnu/sysroot -fPIC "
  export CFLAGS="${CFLAGS:-} $toolchain"
  export CXXFLAGS="${CXXFLAGS:-} $toolchain"
fi

command -v "$FC"
"$FC" --version

cd "$src"
./install.sh --yes --prefix="$prefix" --verbose --enable-rpath --enable-debug

echo "Caffeine installed in $prefix"
