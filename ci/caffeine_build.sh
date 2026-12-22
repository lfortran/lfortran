#!/usr/bin/env bash
# Build Caffeine, the PRIF runtime that `--coarray=true` programs link with,
# using this Pixi environment's LFortran. Installs into
# $LFORTRAN_BUILD_DIR/caffeine/inst and skips the build when it is already
# installed. Pass --force to rebuild, e.g. after changes to the compiler that
# might impact the Fortran code in Caffeine. Other arguments are passed to
# Caffeine's install.sh (e.g. --disable-fpm, --disable-debug or --verbose).
#
# Usage: pixi run -e llvm11 caffeine [--force] [install.sh args...]
set -euo pipefail

# Use the same commit ci/test_caffeine.sh tests.
eval $(grep caffeine_commit= $(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/test_caffeine.sh)
test -n "$caffeine_commit"

force=false
install_args=()
for arg in "$@"; do
  case "$arg" in
    --force) force=true ;;
    *) install_args+=("$arg") ;;
  esac
done

root="${LFORTRAN_BUILD_DIR:?run this script through a Pixi task}/caffeine"
src="$root/src"
prefix="$root/inst"

if [[ "$force" == false && -f "$prefix/lib/libcaffeine.a" ]]; then
  echo "Caffeine is already installed in $prefix (pass --force to rebuild)"
  exit 0
fi

# Caffeine's install.sh needs these. Pixi's build and test features provide
# fpm, CMake, make and pkg-config; git and curl come from the system.
missing=()
for tool in git curl pkg-config make; do
  command -v "$tool" > /dev/null || missing+=("$tool")
done
command -v fpm > /dev/null || command -v cmake > /dev/null || missing+=("fpm or cmake")
if [[ ${#missing[@]} -gt 0 ]]; then
  echo "Caffeine's install.sh needs: ${missing[*]}" >&2
  exit 1
fi

# Don't delete $prefix, allowing Caffeine to re-use the GASNet install.
rm -rf "$src"
git clone https://github.com/BerkeleyLab/caffeine.git "$src"
git -C "$src" checkout "$caffeine_commit"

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
  toolchain+=" --sysroot=$CONDA_PREFIX/x86_64-conda-linux-gnu/sysroot -fPIC"
  export CFLAGS="${CFLAGS:-} $toolchain"
  export CXXFLAGS="${CXXFLAGS:-} $toolchain"
fi
if [[ $(uname -s) == Linux ]] ; then
  # GASNet calls shm_open, which glibc < 2.34 keeps in librt.
  export LIBS="${LIBS:-} -lrt"
fi

command -v "$FC"
"$FC" --version

cd "$src"
./install.sh --prefix="$prefix" --enable-rpath --enable-debug --without-cxx ${install_args[@]+"${install_args[@]}"}

echo "Caffeine installed in $prefix"
