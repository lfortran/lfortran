#!/usr/bin/env bash
# Compile a coarray program with this Pixi environment's LFortran and run it.
# Arguments after the source file (extra files, flags) go to LFortran.
#
# With --coarray=true, the program is linked with the Caffeine
# built by `pixi run caffeine` and runs on `-n` images (default $CAF_IMAGES,
# or 4, as in ci/test_caffeine.sh). Without it, or with --coarray=false,
# LFortran compiles coarrays for a single image, so the program runs directly
# and `-n` must be 1.
#
# Usage: pixi run -e llvm11 caf_run [-n images] file.f90 [lfortran args...]
set -euo pipefail

usage() {
  echo "usage: $0 [-n images] file.f90 [lfortran args...]" >&2
  exit 2
}

images=""
if [[ "${1:-}" == -n ]]; then
  [[ $# -ge 2 ]] || usage
  images="$2"
  shift 2
fi
[[ $# -ge 1 ]] || usage
file="$1"
shift

# The last --coarray option wins, as in LFortran.
coarray=false
for arg in "$@"; do
  case "$arg" in
    --coarray=true) coarray=true ;;
    --coarray=false) coarray=false ;;
    --coarray*)
      echo "invalid option: $arg" >&2
      echo "allowed parameters: --coarray=true, --coarray=false" >&2
      exit 2 ;;
  esac
done

build="${LFORTRAN_BUILD_DIR:?run this script through a Pixi task}"
outdir="$build/caffeine/run"
mkdir -p "$outdir"
exe="$outdir/$(basename "${file%.*}").out"

if [[ "$coarray" == false ]]; then
  if [[ -n "$images" && "$images" != 1 ]]; then
    echo "-n $images needs --coarray=true; without it the program runs on one image" >&2
    exit 2
  fi
  "$build/src/bin/lfortran" "$file" "$@" -o "$exe"
  "$exe"
  exit
fi

prefix="$build/caffeine/inst"
if [[ ! -f "$prefix/lib/libcaffeine.a" ]]; then
  echo "Caffeine is not installed in $prefix; run: pixi run caffeine" >&2
  exit 1
fi

libs=(-lcaffeine -lgasnet-smp-seq)
if [[ $(uname -s) == Linux ]] ; then
  # GASNet calls shm_open, which glibc < 2.34 keeps in librt.
  libs+=(-lrt)
fi

"$build/src/bin/lfortran" "$file" "$@" -o "$exe" -L"$prefix/lib" "${libs[@]}"
"$prefix/bin/gasnetrun_smp" -n "${images:-${CAF_IMAGES:-4}}" "$exe"
