#!/usr/bin/env python

import argparse
import subprocess as sp
import os
import shlex
from pathlib import Path
import shutil

# Initialization
NO_OF_THREADS = 8 # default no of threads is 8
SUPPORTED_BACKENDS = ['llvm', 'llvm2', 'llvm_rtlib', 'c', 'cpp', 'x86', 'wasm',
                      'gfortran', 'flang', 'llvmImplicit', 'llvmStackArray', 'llvm_integer_8',
                      'llvm_infer', 'fortran', 'c_nopragma', 'llvm_nopragma',
                      'llvm_wasm', 'llvm_wasm_emcc', 'llvm_omp', 'llvm_submodule',
                      'mlir', 'llvm_goc',
                      'llvm_single_invocation', 'metal', 'cuda',
                      'cuda_cpu', 'hip', 'lean']
SUPPORTED_STANDARDS = ['lf', 'f23', 'legacy']
BASE_DIR = os.path.dirname(os.path.realpath(__file__))
LFORTRAN_PATH = f"{BASE_DIR}/../src/bin"
BUILD_DIR = Path(BASE_DIR)

fast_tests = "no"
detect_leaks_tests = "no"
separate_compilation = "no"
use_ninja = False
user_specified_threads = False
verbose = False

def run_cmd(cmd, cwd=None, check=True):
    print(f"+ {cmd}")
    process = sp.run(cmd, shell=True, cwd=cwd)
    if check and process.returncode != 0:
        print("Command failed.")
        exit(1)

def run_test(backend, std, test_pattern=None, smoke=False, exclude=(), select_label=None, keep_going=False):
    cwd = BUILD_DIR / f"test-{backend}"
    cwd.mkdir(parents=True)
    if std == "f23":
        std_string = "-DSTD_F23=yes"
    elif std == "legacy":
        std_string = "-DSTD_LEGACY=yes"
    elif std == "lf":
        std_string = ""
    else:
        raise Exception("Unsupported standard")

    # Skip CMake's Fortran compiler detection for lfortran, since it tries
    # `-c` which requires the LLVM backend (not available for all backends).
    if backend not in ("gfortran", "flang"):
        skip_fc_detection = ("-DCMAKE_Fortran_COMPILER_WORKS=1 "
                             "-DCMAKE_Fortran_COMPILER_FORCED=1")
    else:
        skip_fc_detection = ""

    # Conditionally use Ninja or Make (default)
    if use_ninja:
        # Use Ninja generator for faster builds
        # Set CMAKE_Fortran_PREPROCESS_SOURCE which is required by Ninja but missing for lfortran
        generator_flags = (f"-G Ninja {skip_fc_detection} "
                          "-DCMAKE_Fortran_PREPROCESS_SOURCE=\"<CMAKE_Fortran_COMPILER> <DEFINES> <INCLUDES> <FLAGS> "
                          "-E <SOURCE> -o <PREPROCESSED_SOURCE>\"")
    else:
        # Use default Make generator
        generator_flags = skip_fc_detection

    common = (f" {generator_flags} -DCURRENT_BINARY_DIR={shlex.quote(str(cwd))}"
              f" -S {shlex.quote(BASE_DIR)} -B {shlex.quote(str(cwd))}")
    if smoke:
        common += " -DLFORTRAN_SMOKE=ON"
    if exclude:
        common += " " + shlex.quote("-DLFORTRAN_EXCLUDE_TESTS=" + ";".join(exclude))
    if select_label:
        common += " " + shlex.quote("-DLFORTRAN_SELECT_LABEL=" + select_label)
    if backend == "gfortran":
        fc = shlex.quote(os.environ.get("FC") or "gfortran")
        run_cmd(f"FC={fc} cmake" + common,
                cwd=cwd)
    elif backend == "flang":
        # Resolve flang to find its LLVM install prefix, then use the
        # matching clang as CC so it can find ISO_Fortran_binding.h.
        import shutil, pathlib
        flang_path = pathlib.Path(shutil.which("flang")).resolve()
        flang_prefix = flang_path.parent.parent
        clang_bin = flang_prefix / "bin" / "clang"
        run_cmd(f"FC=flang CC={clang_bin} cmake -DLFORTRAN_BACKEND=flang" + common,
                cwd=cwd)
    elif backend == "cpp":
        run_cmd(f"FC=lfortran FFLAGS=\"--openmp\" cmake -DLFORTRAN_BACKEND={backend} -DFAST={fast_tests} "
                f"-DDETECT_LEAKS={detect_leaks_tests} -DLLVM_GOC={separate_compilation} "
                f"{std_string}" + common,
                cwd=cwd)
    elif backend == "fortran":
        run_cmd(f"FC=lfortran cmake -DLFORTRAN_BACKEND={backend} "
            f"-DFAST={fast_tests} -DDETECT_LEAKS={detect_leaks_tests} "
            f"-DLLVM_GOC={separate_compilation} "
            f"-DCMAKE_Fortran_FLAGS=\"--pic\" {std_string}" + common,
                cwd=cwd)
    else:
        run_cmd(f"FC=lfortran cmake -DLFORTRAN_BACKEND={backend} -DFAST={fast_tests} "
                f"-DDETECT_LEAKS={detect_leaks_tests} -DLLVM_GOC={separate_compilation} "
                f"{std_string} " + common,
                cwd=cwd)

    # With `--keep-going`, the tests that fail to build are expected: the
    # others are built and every test is run.
    keep = ""
    if keep_going:
        keep = " -k 0" if use_ninja else " -k"

    # If a test pattern is provided, find matching tests and build only those
    if test_pattern:
        # Query ctest to find which tests match the pattern
        result = sp.run(["ctest", "-N", "-R", test_pattern], cwd=cwd,
                       stdout=sp.PIPE, stderr=sp.PIPE, text=True)
        if result.returncode != 0:
            print(f"Failed to query tests with ctest:\n{result.stdout}{result.stderr}")
            exit(1)

        # Parse the output to extract test names
        # Output format: "  Test #123: test_name"
        import re
        test_names = []
        for line in result.stdout.split('\n'):
            match = re.match(r'\s+Test\s+#\d+:\s+(\S+)', line)
            if match:
                test_names.append(match.group(1))

        if not test_names:
            print(f"No tests match pattern: {test_pattern}")
            exit(1)

        print(f"Building {len(test_names)} test(s): {', '.join(test_names)}")
        # Build only the matching test targets
        build_cmd = "ninja" if use_ninja else "make"
        # Ninja uses all cores by default, so only specify -j if user provided it
        # Make needs -j specified, so use default or user-provided value
        if use_ninja and not user_specified_threads:
            # User didn't specify -j, let ninja use all cores
            j_flag = ""
        else:
            j_flag = f" -j{NO_OF_THREADS}"
        v_flag = " -v" if verbose and use_ninja else ""
        v_env = "VERBOSE=1 " if verbose and not use_ninja else ""
        for test_name in test_names:
            run_cmd(f"{v_env}{build_cmd}{j_flag}{keep}{v_flag} {test_name}", cwd=cwd,
                    check=not keep_going)
    else:
        # Build all tests
        build_cmd = "ninja" if use_ninja else "make"
        if use_ninja and not user_specified_threads:
            j_flag = ""
        else:
            j_flag = f" -j{NO_OF_THREADS}"
        v_flag = " -v" if verbose and use_ninja else ""
        v_env = "VERBOSE=1 " if verbose and not use_ninja else ""
        run_cmd(f"{v_env}{build_cmd}{j_flag}{keep}{v_flag}", cwd=cwd, check=not keep_going)

    # Build ctest command with optional test pattern filter
    ctest_cmd = f"ctest -j{NO_OF_THREADS} --output-on-failure"
    if smoke:
        ctest_cmd += " --no-tests=error"
    if verbose:
        ctest_cmd += " -V"
    if test_pattern:
        ctest_cmd += f" -R {shlex.quote(test_pattern)}"
    ctest_exclude = os.environ.get("LFORTRAN_CTEST_EXCLUDE", "").strip()
    if ctest_exclude:
        ctest_cmd += f" -E {shlex.quote(ctest_exclude)}"
    run_cmd(ctest_cmd, cwd=cwd)


def test_backend(backend, std, test_pattern=None, smoke=False, exclude=(), select_label=None, keep_going=False):
    if backend not in SUPPORTED_BACKENDS:
        raise Exception(f"Unsupported Backend: {backend}\n")
    if std not in SUPPORTED_STANDARDS:
        raise Exception(f"Unsupported Backend: {std}\n")

    run_test(backend, std, test_pattern, smoke, exclude, select_label, keep_going)

def check_module_names():
    from glob import glob
    import re
    mod = re.compile(
        r'(?im)^\s*(?:module|submodule)\b\s*(?:\(\s*(\w+)[^)]*\))?\s*(?!\bprocedure\b)(\w+)'
    )
    files = glob("*.f90")
    module_names = []
    file_names = []
    for file in files:
        with open(file) as f:
            content = f.read()
        s = mod.search(content)
        if s:
            if s.group(1):
                name = f"{s.group(1).lower()}@{s.group(2).lower()}"
            else:
                name = s.group(2).lower()
            module_names.append(name)
            file_names.append(file)
    for i in range(len(module_names)):
        name = module_names[i]
        if name in module_names[i+1:]:
            print("FAIL: Found a duplicate module name")
            print("Name:", name)
            print("Filename:", file_names[i])
            raise Exception("Duplicate module names")
    print("OK: All module names are unique")

def get_args():
    parser = argparse.ArgumentParser(description="LFortran Integration Test Suite")
    parser.add_argument("-j", "-n", "--no_of_threads", type=int,
                help="Parallel testing on given number of threads")
    parser.add_argument("-b", "--backends", nargs="*", default=["llvm"], type=str,
                help="Test the requested backends (%s)" % \
                        ", ".join(SUPPORTED_BACKENDS))
    parser.add_argument("--std", type=str, default="lf",
                help="Run tests with the requested Fortran standard: ".join(SUPPORTED_STANDARDS))
    parser.add_argument("-f", "--fast", action='store_true',
                help="Run supported tests with --fast")
    parser.add_argument("--detect-leaks", dest="detect_leaks", action='store_true',
                help="Run LFortran tests with --detect-leaks")
    parser.add_argument("-sc", "--separate_compilation", action='store_true',
                help="Run tests with --separate-compilation")
    parser.add_argument("-t", "--test", type=str,
                help="Run specific tests matching pattern (regex)")
    parser.add_argument("--smoke", action="store_true",
                help="Build and run the representative CI subset, including configure-time tests")
    parser.add_argument("--exclude", nargs="+", action="extend", default=[], metavar="NAME",
                help="Do not build or run these registered tests (the NAME of RUN or COMPILE) in any mode")
    parser.add_argument("--ninja", action='store_true',
                help="Use Ninja build system instead of Make (faster builds)")
    parser.add_argument("--select-label", type=str,
                help="Run the tests with this label instead of the backend's own")
    parser.add_argument("--keep-going", action="store_true",
                help="Build the other tests when some fail to build, then run the tests that were built")
    parser.add_argument("-m", action='store_true',
                help="Check that all module names are unique")
    parser.add_argument("-v", "--verbose", action='store_true',
                help="Show compilation commands (verbose build output)")
    parser.add_argument("--build-dir", type=Path, default=Path(BASE_DIR),
                help="Directory for per-backend builds (default: integration_tests)")
    parser.add_argument("--compiler-dir", type=Path,
                help="Use lfortran from this directory instead of ../src/bin")
    return parser.parse_args()

def main():
    args = get_args()

    if args.m:
        check_module_names()
        return

    # Setup
    global NO_OF_THREADS, fast_tests, detect_leaks_tests, std_f23_tests, separate_compilation, use_ninja, user_specified_threads, verbose, BUILD_DIR
    compiler_dir = str(args.compiler_dir.resolve()) if args.compiler_dir else LFORTRAN_PATH
    if args.compiler_dir and shutil.which("lfortran", path=compiler_dir) is None:
        raise SystemExit(f"lfortran not found in {compiler_dir}; build this configuration first")
    if shutil.which("lfortran", path=compiler_dir):
        os.environ["PATH"] = compiler_dir + os.pathsep + os.environ["PATH"]

    # Set environment variable for testing
    os.environ["LFORTRAN_TEST_ENV_VAR"] = "STATUS OK!"
    # delete previously created directories (if any)
    BUILD_DIR = args.build_dir.resolve()
    for backend in args.backends:
        if backend not in SUPPORTED_BACKENDS:
            raise SystemExit(f"Unsupported backend: {backend}")
    for backend in args.backends:
        directory = BUILD_DIR / f"test-{backend}"
        if directory.exists():
            shutil.rmtree(directory)

    if args.no_of_threads:
        NO_OF_THREADS = args.no_of_threads
        user_specified_threads = True
    fast_tests = "yes" if args.fast else "no"
    detect_leaks_tests = "yes" if args.detect_leaks else "no"
    separate_compilation = "yes" if args.separate_compilation else "no"
    use_ninja = args.ninja
    verbose = args.verbose
    test_pattern = args.test
    for backend in args.backends:
        test_backend(backend, args.std, test_pattern, args.smoke, args.exclude,
                     args.select_label, args.keep_going)

if __name__ == "__main__":
    main()
