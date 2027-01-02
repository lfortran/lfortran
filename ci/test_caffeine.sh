#!/usr/bin/env bash
echo "##[group] Setup"
set -ex -o pipefail

echo "CONDA_PREFIX=$CONDA_PREFIX"
reference=false
if [[ $(uname -s) == Linux ]] ; then
  case "${LFORTRAN_CI_SCOPE:-exhaustive}" in
    quick)
      reference=$(python3 ci/coarray_tests.py reference \
        --base "${LFORTRAN_COARRAY_BASE:-}" --head "${LFORTRAN_COARRAY_HEAD:-}")
      ;;
    exhaustive)
      reference=true
      ;;
    *)
      echo "ERROR: unknown LFORTRAN_CI_SCOPE: $LFORTRAN_CI_SCOPE" >&2
      exit 2
      ;;
  esac
fi
case "$reference" in
  true|false) echo "Run GFortran/OpenCoarrays reference validation: $reference" ;;
  *) echo "ERROR: invalid coarray reference selection: $reference" >&2; exit 2 ;;
esac

# Fail before dependency setup if registrations cannot be understood.
tests=$(python3 ci/coarray_tests.py list)

# Use freshly built LFortran

export PATH="$PWD/src/bin:$PATH"

which lfortran
lfortran --version

# The Pixi environment provides fpm (pixi.toml); a missing fpm fails here.
fpm --version

if [[ "$reference" == true ]] ; then

(set +x
 echo "##[endgroup]"
 echo "##[group] Install OpenMPI"
)

# Keep the reference compiler/MPI pair separate from LFortran's toolchain.
# Missing or broken Pixi dependencies must fail, never use runner compilers.
pixi run -e coarray-reference mpifort --showme:version
export PRTE_MCA_rmaps_default_mapping_policy=:oversubscribe
export OMPI_MCA_rmaps_base_oversubscribe=1

(set +x 
 echo "##[endgroup]"
 echo "##[group] Install OpenCoarrays"
)

git clone https://github.com/sourceryinstitute/OpenCoarrays.git
pixi run -e coarray-reference opencoarrays-configure
pixi run -e coarray-reference opencoarrays-build
pixi run -e coarray-reference opencoarrays-install

pixi run -e coarray-reference caf --version

pixi run -e coarray-reference cafrun --version

fi # reference

(set +x 
 echo "##[endgroup]"
 echo "##[group] Install Caffeine"
)

# Clone caffeine

git clone -b main https://github.com/BerkeleyLab/caffeine.git
cd caffeine

# Release 0.9.0
# Note that ci/caffeine_build.sh and ci/test_third_party_codes.sh
# also rely on pattern-matching the following line:
caffeine_commit=086ac1815f02396329bdaa22c538351f8a11a263
git checkout $caffeine_commit

# Toolchain setup

export FC=lfortran
if [[ $(uname -s) == Darwin ]] ; then
  # The macOS environments select Xcode's Clang (pixi.toml), which LFortran
  # also links with; the environment's own clang may be older than the SDK.
  export CC="${CC:-clang}"
else
  export CC=clang
fi
if [[ "${LFORTRAN_LINKER:-}" == gcc ]] ; then
  # LFortran links with Pixi's GCC (the LLVM 7 and 8 environments), against
  # the conda sysroot and with default PIE links. Clang 7 and 8 find neither
  # that GCC nor its sysroot, so they would compile against the system's
  # newer glibc headers (__isoc23_strtol) and without -fPIC.
  toolchain="--target=x86_64-conda-linux-gnu --gcc-toolchain=$CONDA_PREFIX"
  toolchain+=" --sysroot=$CONDA_PREFIX/x86_64-conda-linux-gnu/sysroot -fPIC"
  export CFLAGS="${CFLAGS:-} $toolchain"
fi

echo "FC=${FC}"
echo "CC=${CC}"
command -v "$CC"
"$CC" --version

if [[ $(uname -s) == Linux ]] ; then
  # GASNet calls shm_open, which glibc < 2.34 (such as the conda sysroot) keeps in librt.
  export LIBS="-lrt"
fi

# Build caffeine

./install.sh --yes --prefix=$PWD/inst --verbose --enable-rpath --enable-debug --without-cxx

# Output Caffeine configuration information

./run-fpm.sh info

(set +x
 echo "##[endgroup]"
 echo "##[group] Caffeine unit tests"
)

# Failures here can indicate regressions compiling Caffeine's ordinary Fortran,
# independently of LFortran's coarray lowering.
# The generated wrapper selects LFortran and GASNet; keep its four-image
# unit-test setting local so integration tests retain their own image counts.
CAF_IMAGES=4 ./run-fpm.sh test --verbose

cd ..

# Make caffeine launcher available

export PATH="$PWD/caffeine/inst/bin:$PATH"

(set +x 
 echo "##[endgroup]"
 echo "##[group] Caffeine smoke test"

)

# Ensure Caffeine we just built can pass its own end-to-end smoke test
# Note this activates LFortran's coarray pass, so failures here can indicate an LFortran regression

make -C caffeine/app prif


(set +x 
 echo "##[endgroup]"
 echo "##[group] Test setup"
)

# Number of coarray images for tests that do not register NUM_IMAGES.
# Collectives and teams show more behavior on more than two images.

CAF_IMAGES=${CAF_IMAGES:-4}

echo "Using CAF_IMAGES=$CAF_IMAGES"

# Cap Caffeine's per-image shared heap so leak-detection tests (coarrays_70,
# coarrays_102) reliably exhaust the heap on a leak without allocating GiBs of
# memory in OpenCoarrays/MPI_Win_allocate (coarrays_99 needs ~15 MiB).
export CAF_HEAP_SIZE="${CAF_HEAP_SIZE:-32M}"

# OpenCoarrays (caf/cafrun) does not support character arguments to co_max/co_min,
# so the gfortran cross-check is skipped for those tests. LFortran + Caffeine still
# runs them, so LFortran's own behaviour stays verified.
opencoarrays_unsupported=""
opencoarrays_unsupported+=" coarrays_06"  # gfortran 15.3 + OpenCoarrays 2.10.2 fails to link __caf_get_from_remote (coindexed get)
opencoarrays_unsupported+=" coarrays_11"
opencoarrays_unsupported+=" coarrays_13"
opencoarrays_unsupported+=" coarrays_21"  # intermittent failures on OpenCoarrays
opencoarrays_unsupported+=" coarrays_27"  # intermittent UCX/IB failures with OpenCoarrays + OpenMPI (4 images) - gfortran only, LFortran+Caffeine passes
opencoarrays_unsupported+=" coarrays_31"  # gfortran rejects allocate(arr_coarray[*], SOURCE/MOLD=...) for array coarrays
opencoarrays_unsupported+=" coarrays_32"  # gfortran rejects allocate(arr_coarray[*], SOURCE/MOLD=...) for array coarrays
opencoarrays_unsupported+=" coarrays_34"  # gfortran added change team support in 16.1, but CI tests with version 13.3, so skip for now
opencoarrays_unsupported+=" coarrays_39"  # gfortran doesn't support coshape intrinsic with version 13.3.
opencoarrays_unsupported+=" coarrays_45"  # gfortran-13/OpenCoarrays lacks support for co_broadcast of PDT/extended/allocatable derived-type arrays (strided section)
opencoarrays_unsupported+=" coarrays_46"  # gfortran-13/OpenCoarrays lacks support for co_broadcast of PDT/extended/allocatable derived-type arrays (strided section)
opencoarrays_unsupported+=" coarrays_47"  # gfortran-13/OpenCoarrays lacks support for co_broadcast of PDT/extended/allocatable derived-type arrays (strided section)
opencoarrays_unsupported+=" coarrays_49"  # gfortran ICEs on the `ptr => co_var` declaration initializer (internal compiler error in record_reference, cgraphbuild.cc:65, with 13.3); per @bonachea 16.2 still does not run this correctly
opencoarrays_unsupported+=" coarrays_54"  # gfortran rejects the TEAM and TEAM_NUMBER arguments of NUM_IMAGES and the TEAM argument of THIS_IMAGE (13.3 and 16.2: gcc issue 126781, expected to be fixed in 17.x)
opencoarrays_unsupported+=" coarrays_55"  # gfortran 13.3 rejects it (CURRENT_TEAM missing from ISO_FORTRAN_ENV, GET_TEAM() mis-typed: gcc PR 97210)
opencoarrays_unsupported+=" coarrays_56"  # same reason as coarrays_55 (GET_TEAM)
opencoarrays_unsupported+=" coarrays_57"  # same reason as coarrays_55 (GET_TEAM)
opencoarrays_unsupported+=" coarrays_58"  # same reason as coarrays_54 (THIS_IMAGE(TEAM))
opencoarrays_unsupported+=" coarrays_59"  # gfortran 13.3 rejects it (GET_TEAM() mis-typed: gcc PR 97210)
opencoarrays_unsupported+=" coarrays_61"  # same reason as coarrays_55 (INITIAL_TEAM and TEAM_NUMBER(GET_TEAM()), gcc PR 97210)
opencoarrays_unsupported+=" coarrays_62"  # like coarrays_34, needs CHANGE TEAM support (gfortran 16.1); gfortran 13.4 compiles FORM TEAM, CHANGE TEAM and END TEAM with -fcoarray=single to exit(0), so the program stops with status 0 before any check runs
opencoarrays_unsupported+=" coarrays_64"  # like coarrays_34, needs CHANGE TEAM support (gfortran 16.1), here with a coarray association list
opencoarrays_unsupported+=" coarrays_65" # Invalid implementation of FORM TEAM(NEW_INDEX=)
opencoarrays_unsupported+=" coarrays_93"  # gfortran 13.4 ICEs (segfault in gimplify_arg) on a coindexed allocatable coarray component of a CLASS dummy, this%count[nb] = ...; gfortran 16.2 compiles it
opencoarrays_unsupported+=" coarrays_97"  # gfortran 13.4 rejects a coindexed scalar in the result shape of a module function ("Function '_F.caf_get' at (1) must be PURE"); gfortran 16.2 compiles it
opencoarrays_unsupported+=" coarrays_98"  # gfortran 13.4 rejects a coindexed actual argument of an INTENT(OUT) dummy ("Non-variable expression in variable definition context"); gfortran 16.2 compiles it
opencoarrays_unsupported+=" coarrays_99"  # gfortran 13.4 + OpenCoarrays put garbage into a character(len=*) coarray dummy section, d(1:2)[n] = ["p", "q"] (error stop 3)
opencoarrays_unsupported+=" coarrays_100"  # gfortran 13.4 rejects a coindexed actual argument of an INTENT(INOUT) dummy ("Non-variable expression in variable definition context"); gfortran 16.2 compiles it
opencoarrays_unsupported+=" coarrays_103"  # OpenCoarrays deadlocks on all-to-one event post, with increasing frequency at higher image counts (also with gfortran 16.2)
opencoarrays_unsupported+=" coarrays_106"  # gfortran does not support event components ("the event component of derived type at (1) is not yet supported") and ICEs in conv_intrinsic_event_query on a coindexed COUNT (15.3)
opencoarrays_unsupported+=" coarrays_116"  # gfortran 13.4 fails to link this with OpenCoarrays (undefined caf_token)
opencoarrays_unsupported+=" coarrays_117"  # OpenCoarrays re-initializes a main-program coarray after other images have already put to it
opencoarrays_unsupported+=" coarrays_122"  # gfortran 13.4 rejects a coindexed associate name ("is not a coarray")
opencoarrays_unsupported+=" coarrays_126"  # gfortran 13.4 rejects a coindexed associate name ("is not a coarray")
opencoarrays_unsupported+=" coarrays_130"  # gfortran 13.4 rejects a coindexed associate name ("is not a coarray")
opencoarrays_unsupported+=" coarrays_140"  # bounds that do not fit in 4 bytes
opencoarrays_unsupported+=" coarrays_146"  # same reason as coarrays_49 (gfortran 13.4 and 16.2 ICE on a pointer initialized with a coarray)
opencoarrays_unsupported+=" coarrays_150"  # gfortran does not support NOTIFY= in an image selector
opencoarrays_unsupported+=" coarrays_151"  # gfortran with -fcoarray=lib rejects an event component ("the event component of derived type at (1) is not yet supported")
opencoarrays_unsupported+=" coarrays_170"  # fails with gfortran and OpenCoarrays (ERROR STOP)
opencoarrays_unsupported+=" coarrays_171"  # gfortran 13.4 does not accept `get_team()` without an argument
opencoarrays_unsupported+=" coarrays_176"  # same reason as coarrays_98
opencoarrays_unsupported+=" coarrays_177"  # same reason as coarrays_98

# loop over $tests
test_i=0
while IFS=';' read -r -u 3 testfile num_images extra_args extrafiles || [[ -n "$testfile" ]]; do

if [ -z "$num_images" ]; then
    num_images=$CAF_IMAGES
fi

(set +x
 echo "##[endgroup]"
 echo "##[group] testing: $testfile ($num_images images)"
 echo "========================================="
 echo "Running coarray test: $testfile (images: $num_images)"
 echo "========================================="
)

base=$(basename "$testfile" .f90)

# ----------------------------------------
# Compile with LFortran + caffeine
# ----------------------------------------
compile_args=("$@" $extrafiles $testfile $extra_args -o "${base}_lf.out")

# Exercise four different equivalent ways to specify the Caffeine location:
((test_i += 1))
case $((test_i % 4)) in

  0) ## Fully manual libraries (not recommended)
     caffeine_libs=(-lcaffeine-smp-seq -lgasnet-smp-seq)
     if [[ $(uname -s) == Linux ]] ; then
        # GASNet calls shm_open, which glibc < 2.34 keeps in librt.
        caffeine_libs+=(-lrt)
     fi
     lfortran "${compile_args[@]}" -L$PWD/caffeine/inst/lib "${caffeine_libs[@]}"
     ;; 

  1) ## --coarray-lib-dir option
     lfortran --coarray-lib-dir=$PWD/caffeine/inst/lib  "${compile_args[@]}"
     ;;

  2) ## LFORTRAN_COARRAY_LIB_DIR envvar
     env LFORTRAN_COARRAY_LIB_DIR=$PWD/caffeine/inst/lib lfortran "${compile_args[@]}"
     ;;

  3) ## Caffeine compiler wrapper caf
     $PWD/caffeine/inst/bin/caf "${compile_args[@]}"
     ;;

esac

# ----------------------------------------
# Run LFortran executable
# ----------------------------------------

gasnetrun_smp -n "$num_images" ./"${base}_lf.out"

# ----------------------------------------
# Cross-check with gfortran/OpenCoarrays, unless OpenCoarrays lacks support
# ----------------------------------------

if [[ "$reference" == true ]] ; then
  if [[ " $opencoarrays_unsupported " =~ " $base " ]] ; then
    skip_opencoarrays=true
  else
    skip_opencoarrays=false
  fi
else
  skip_opencoarrays=true
fi

if [ "$skip_opencoarrays" = true ]; then
    echo "Skipping OpenCoarrays cross-check for $testfile"
else
    pixi run -e coarray-reference caf $extrafiles $testfile -o "${base}_gf.out"
    pixi run -e coarray-reference cafrun -np "$num_images" ./"${base}_gf.out" 2>&1 \
      | sed '/Error: OSC UCX component priority/{N;/\n[[:space:]]*$/d}' # filter persistent non-fatal errors
    test ${PIPESTATUS[0]} = 0
    rm -f "${base}_gf.out"
fi

rm -f "${base}_lf.out"

echo "PASS: $testfile"

done 3<<< "$tests" # end of while loop over tests

(set +x 
 echo "##[endgroup]"
)

echo
echo "All coarray runtime tests passed"

rm -rf caffeine
if [[ "$reference" == true ]]; then
    rm -rf OpenCoarrays
fi
