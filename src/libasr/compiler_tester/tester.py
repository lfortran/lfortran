import argparse
from concurrent.futures import ThreadPoolExecutor
from functools import partial
import hashlib
import itertools
import json
import logging
import os
import re
import pathlib
import pprint
import shutil
import subprocess
import sys
import threading
try:
    import tomllib as tomli
except ModuleNotFoundError:
    import tomli
from typing import Any, Mapping, List, Union

level = logging.DEBUG
log = logging.getLogger(__name__)
handler = logging.StreamHandler(sys.stdout)
handler.setFormatter(logging.Formatter('%(message)s'))
handler.setLevel(level)
log.addHandler(handler)
log.setLevel(level)


TESTER_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__)))
LIBASR_DIR = os.path.dirname(TESTER_DIR)
SRC_DIR = os.path.dirname(LIBASR_DIR)
if "lpython" in SRC_DIR:
    SRC_DIR = os.path.join(os.path.dirname(os.path.dirname(SRC_DIR)), "src")
ROOT_DIR = os.path.dirname(SRC_DIR)
REFERENCE_DIR = os.path.join(ROOT_DIR, "tests", "reference")
# Relative to the working directory, which is the source root by default.
OUTPUT_DIR = os.path.join("tests", "output")

no_color = False
# The reference files written by the current `-u` run
written_references = set()
written_references_lock = threading.Lock()

class RunException(Exception):
    pass


class ExecuteException(Exception):
    pass


class style:
    reset = 0
    bold = 1
    dim = 2
    italic = 3
    underline = 4
    blink = 5
    rblink = 6
    reversed = 7
    conceal = 8
    crossed = 9


class fg:
    black = 30
    red = 31
    green = 32
    yellow = 33
    blue = 34
    magenta = 35
    cyan = 36
    gray = 37
    reset = 39


def color(value):
    return "\033[" + str(int(value)) + "m"


def check():
    return f"{(color(fg.green)+color(style.bold))}✓ {color(fg.reset)+color(style.reset)}"


def bname(base, cmd, filename):
    hstring = cmd
    if filename:
        hstring += filename
    h = hashlib.sha224(hstring.encode()).hexdigest()[:7]
    if filename:
        bname = os.path.basename(filename)
        bname, _ = os.path.splitext(bname)
        return f"{base}-{bname}-{h}"
    else:
        return f"{base}-{h}"


def _compare_eq_dict(
    left: Mapping[Any, Any], right: Mapping[Any, Any], verbose: int = 0
) -> List[str]:
    explanation: List[str] = []
    set_left = set(left)
    set_right = set(right)
    common = set_left.intersection(set_right)
    same = {k: left[k] for k in common if left[k] == right[k]}
    if same and verbose < 2:
        explanation += ["Omitting %s identical items" % len(same)]
    elif same:
        explanation += ["Common items:"]
        explanation += pprint.pformat(same).splitlines()
    diff = {k for k in common if left[k] != right[k]}
    if diff:
        explanation += ["ACTUAL != REFERENCE"]
        explanation += ["Differing items:"]
        for k in diff:
            explanation += [repr({k: left[k]}) + " != " + repr({k: right[k]})]
    extra_left = set_left - set_right
    len_extra_left = len(extra_left)
    if len_extra_left:
        explanation.append(
            "Left contains %d more item%s:"
            % (len_extra_left, "" if len_extra_left == 1 else "s")
        )
        explanation.extend(
            pprint.pformat({k: left[k] for k in extra_left}).splitlines()
        )
    extra_right = set_right - set_left
    len_extra_right = len(extra_right)
    if len_extra_right:
        explanation.append(
            "Right contains %d more item%s:"
            % (len_extra_right, "" if len_extra_right == 1 else "s")
        )
        explanation.extend(
            pprint.pformat({k: right[k] for k in extra_right}).splitlines()
        )
    return explanation

def test_for_duplicates(test_data):
    tests = test_data["test"]
    filenames = [t["filename"] for t in tests]
    if len(set(filenames)) != len(filenames):
        print("There are duplicate test filenames:")
        duplicates = [item for item in set(filenames) if filenames.count(item) > 1]
        print(duplicates)
        sys.exit(1)

def fixdir(s: bytes) -> bytes:
    for local_dir in dict.fromkeys([os.getcwd(), ROOT_DIR]):
        s = s.replace(local_dir.encode(), "$DIR".encode())
    return s


def use_build_dir(build_dir):
    """
    Runs the tests from `build_dir` instead of the source root.

    `build_dir` gets symlinks to the test inputs in the source tree, so the
    compiler sees the same relative paths (and prints the same diagnostics) as
    when run from the source root, while every file the tests write (outputs,
    module files, objects, executables and files written by the programs)
    stays in `build_dir`. Several build directories can run concurrently.

    `build_dir` is emptied first, so that files from an earlier run, such as
    module files from another compiler version, cannot affect this run. To
    never delete anything else, a non-empty `build_dir` must have been created
    by this function, which is recognized by its `tests` link.
    """
    global OUTPUT_DIR
    build_dir = os.path.abspath(build_dir)
    tests_dir = os.path.join(ROOT_DIR, "tests")
    tests_link = os.path.join(build_dir, "tests")
    if os.path.isdir(build_dir) and os.listdir(build_dir):
        if not (os.path.islink(tests_link) and
                os.path.realpath(tests_link) == os.path.realpath(tests_dir)):
            raise SystemExit(f"{build_dir} is not empty and is not a test "
                             "build directory; not deleting it")
        shutil.rmtree(build_dir)
    os.makedirs(build_dir, exist_ok=True)
    for name in ("tests", "integration_tests"):
        target = os.path.join(ROOT_DIR, name)
        if not os.path.isdir(target):
            continue
        link = os.path.join(build_dir, name)
        try:
            os.symlink(target, link, target_is_directory=True)
        except OSError as e:
            raise SystemExit(f"Cannot create the symlink {link}: {e}")
    os.chdir(build_dir)
    # Not `output`: the x86 tests write an executable of that name.
    OUTPUT_DIR = "test_output"


def check_llvm_version(compiler, major):
    """Exits unless `compiler --version` reports LLVM version `major`."""
    exe = shutil.which(compiler)
    if exe is None:
        raise SystemExit(f"{compiler} not found")
    r = subprocess.run([exe, "--version"], stdout=subprocess.PIPE,
                       stderr=subprocess.STDOUT, text=True)
    m = re.search(r"^LLVM:\s*(\S+)", r.stdout, re.MULTILINE)
    version = m.group(1) if m else "unknown"
    if version.split(".")[0] != str(major):
        raise SystemExit(f"{exe} uses LLVM {version}, but these tests "
                         f"require LLVM {major}")

def fix_datalayout(s: bytes) -> bytes:
    return re.sub(
        rb'target datalayout = "[^"]*"',
        b'target datalayout = "..."',
        s
    )

def fix_comdat(s: bytes) -> bytes:
    # Definitions the linker may merge are put into a COMDAT only on targets
    # that support COMDATs (ELF, COFF; not Mach-O), so drop the COMDAT
    # declarations and references to make the LLVM output target-independent
    s = re.sub(rb'^\$[^\s=]+ = comdat \w+\n\n?', b'', s, flags=re.MULTILINE)
    s = re.sub(rb'^(define [^\n]*?) comdat(\(\$[^)\s]*\))?(?= )', rb'\1', s,
        flags=re.MULTILINE)
    s = re.sub(rb'^(@[^\n]*?), comdat(\(\$[^)\s]*\))?', rb'\1', s,
        flags=re.MULTILINE)
    return s


def unl_loop_del(b):
    return b.replace(bytes('\r\n', encoding='utf-8'),
                     bytes('\n', encoding='utf-8'))


def run(basename: str, cmd: Union[pathlib.Path, str],
        out_dir: Union[pathlib.Path, str], infile=None, extra_args=None):
    """
    Runs the `cmd` and collects stdout, stderr, exit code.

    The stdout, stderr and outfile are saved in the `out_dir` directory and
    all metadata is saved in a json file, whose path is returned from the
    function.

    The idea is to use this function to test the compiler by running it with
    an option to save the AST, ASR or LLVM IR or binary, and then ensure that
    the output does not change.

    Arguments:

    basename ... name of the run
    cmd ........ command to run, can use {infile} and {outfile}
    out_dir .... output directory to store output
    infile ..... optional input file. If present, it will check that it exists
                 and hash it.
    extra_args . extra arguments, not part of the hash

    Examples:

    >>> run("cat2", "cat tests/cat.txt > {outfile}", "output", "tests/cat.txt")
    >>> run("ls4", "ls --wrong-option", "output")

    """
    assert basename is not None and basename != ""
    pathlib.Path(out_dir).mkdir(parents=True, exist_ok=True)
    if infile and not os.path.exists(infile):
        raise RunException("The input file %s does not exist" % (infile))
    outfile = os.path.join(out_dir, basename + "." + "out")
    # An outfile left over from an earlier run must not be taken for one this
    # command wrote.
    if os.path.exists(outfile):
        os.remove(outfile)

    infile = infile.replace("\\\\", "\\").replace("\\", "/")

    cmd2 = cmd.format(infile=infile, outfile=outfile)
    if extra_args:
        cmd2 += " " + extra_args
    r = subprocess.run(cmd2, shell=True,
                       stdout=subprocess.PIPE,
                       stderr=subprocess.PIPE)
    if not os.path.exists(outfile):
        outfile = None
    if len(r.stdout):
        if "--show-fortran" in cmd:
            stdout_ext = ".f90"
        else:
            stdout_ext = ".stdout"
        stdout_file = os.path.join(out_dir, basename + stdout_ext)
        open(stdout_file, "wb").write(fix_comdat(fix_datalayout(fixdir(r.stdout))))
    else:
        stdout_file = None
    if len(r.stderr):
        stderr_file = os.path.join(out_dir, basename + "." + "stderr")
        open(stderr_file, "wb").write(fix_comdat(fix_datalayout(fixdir(r.stderr))))
    else:
        stderr_file = None

    if infile:
        temp = unl_loop_del(open(infile, "rb").read())
        infile_hash = hashlib.sha224(temp).hexdigest()
    else:
        infile_hash = None
    if outfile:
        temp = unl_loop_del(open(outfile, "rb").read())
        outfile_hash = hashlib.sha224(temp).hexdigest()
        outfile = os.path.basename(outfile)
    else:
        outfile_hash = None
    if stdout_file:
        temp = unl_loop_del(open(stdout_file, "rb").read())
        stdout_hash = hashlib.sha224(temp).hexdigest()
        stdout_file = os.path.basename(stdout_file)
    else:
        stdout_hash = None
    if stderr_file:
        temp = unl_loop_del(open(stderr_file, "rb").read())
        stderr_hash = hashlib.sha224(temp).hexdigest()
        stderr_file = os.path.basename(stderr_file)
    else:
        stderr_hash = None
    data = {
        "basename": basename,
        "cmd": cmd,
        "infile": infile,
        "infile_hash": infile_hash,
        "outfile": outfile,
        "outfile_hash": outfile_hash,
        "stdout": stdout_file,
        "stdout_hash": stdout_hash,
        "stderr": stderr_file,
        "stderr_hash": stderr_hash,
        "returncode": r.returncode,
    }
    json_file = os.path.join(out_dir, basename + "." + "json")
    json.dump(data, open(json_file, "w"), indent=4)
    return json_file


def get_error_diff(reference_file, output_file, full_err_str, field="") -> str:
    import tempfile

    def diff_files(reference, output):
        try:
            result = subprocess.run(
                ["diff", "--", reference, output],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE, encoding='utf-8')
        except OSError as error:
            return f"(diff failed to execute: {error})\n"
        if result.returncode == 0:
            return "(files are identical)\n"
        if result.returncode == 1:
            return result.stdout
        return (f"(diff failed with exit code {result.returncode})\n"
                f"{result.stdout}{result.stderr}")

    ref_exists = os.path.exists(reference_file)
    out_exists = os.path.exists(output_file)

    # For stderr, always show as diff (even if one file is missing)
    if field == "stderr":
        # Create temp files for missing sides
        temp_ref = None
        temp_out = None
        ref_to_use = reference_file
        out_to_use = output_file

        if not ref_exists:
            temp_ref = tempfile.NamedTemporaryFile(mode='w', delete=False, suffix='.stderr')
            temp_ref.close()
            ref_to_use = temp_ref.name

        if not out_exists:
            temp_out = tempfile.NamedTemporaryFile(mode='w', delete=False, suffix='.stderr')
            temp_out.close()
            out_to_use = temp_out.name

        diff_str = diff_files(ref_to_use, out_to_use)

        full_err_str += f"\n=== STDERR DIFF ===\n"
        if not ref_exists:
            full_err_str += f"Reference: (missing - expected no stderr)\n"
        else:
            full_err_str += f"Reference: {reference_file}\n"
        if not out_exists:
            full_err_str += f"Output:    (missing - no stderr produced)\n"
        else:
            full_err_str += f"Output:    {output_file}\n"
        full_err_str += diff_str

        # Cleanup temp files
        if temp_ref:
            os.unlink(temp_ref.name)
        if temp_out:
            os.unlink(temp_out.name)

        return full_err_str

    # For stdout and outfile, use the original behavior with content preview
    if not ref_exists and not out_exists:
        full_err_str += f"\nNeither reference nor output file exists\n"
        full_err_str += f"Reference: {reference_file}\n"
        full_err_str += f"Output:    {output_file}\n"
        return full_err_str

    if not out_exists:
        full_err_str += f"\n=== OUTPUT FILE MISSING ===\n"
        full_err_str += f"Expected output file: {output_file}\n"
        full_err_str += f"\n=== EXPECTED CONTENT (from reference) ===\n"
        try:
            with open(reference_file, 'r', encoding='utf-8', errors='replace') as f:
                content = f.read()
                full_err_str += content if content else "(empty file)\n"
        except Exception as e:
            full_err_str += f"(could not read reference file: {e})\n"
        return full_err_str

    if not ref_exists:
        full_err_str += f"\n=== REFERENCE FILE MISSING ===\n"
        full_err_str += f"Expected reference file: {reference_file}\n"
        full_err_str += f"\n=== ACTUAL OUTPUT ===\n"
        try:
            with open(output_file, 'r', encoding='utf-8', errors='replace') as f:
                content = f.read()
                full_err_str += content if content else "(empty file)\n"
        except Exception as e:
            full_err_str += f"(could not read output file: {e})\n"
        return full_err_str

    # Both files exist - show diff
    diff_str = diff_files(reference_file, output_file)

    full_err_str += f"\n=== DIFF ===\n"
    full_err_str += f"Reference: {reference_file}\n"
    full_err_str += f"Output:    {output_file}\n"
    full_err_str += diff_str

    return full_err_str


def do_update_reference(jo, jr, do):
    os.makedirs(os.path.dirname(jr), exist_ok=True)
    shutil.copyfile(jo, jr)
    written = [jr]
    for f in ["outfile", "stdout", "stderr"]:
        if do[f]:
            f_o = os.path.join(os.path.dirname(jo), do[f])
            f_r = os.path.join(os.path.dirname(jr), do[f])
            shutil.copyfile(f_o, f_r)
            written.append(f_r)
    with written_references_lock:
        written_references.update(os.path.abspath(f) for f in written)

def remove_unwritten_references():
    for path in pathlib.Path(REFERENCE_DIR).iterdir():
        if os.path.abspath(path) not in written_references:
            log.debug(f"REMOVE: stale reference {path.name}")
            path.unlink()

def do_verify_reference_hash(jr, dr, s):
    for f in ["outfile", "stdout", "stderr"]:
        if dr[f]:
            f_r = os.path.join(os.path.dirname(jr), dr[f])
            temp = unl_loop_del(open(f_r, "rb").read())
            f_r_hash = hashlib.sha224(temp).hexdigest()
            if (f_r_hash != dr[f + "_hash"]):
                # This string builds up the error message.
                # Print test name in red in the beginning.
                # More information is added afterwards.
                full_err_str = f"\n{(color(fg.red)+color(style.bold))}{s}{color(fg.reset)+color(style.reset)}\n"
                full_err_str += "The generated hash for the reference file and its committed hash are different\n"
                full_err_str += "Reference File: " + f_r + "\n"
                full_err_str += "Reference Json File: " + jr + "\n"
                full_err_str += "Reference File Hash Expected: " + f_r_hash + "\n"
                full_err_str += "Reference File Hash Found: " + dr[f + "_hash"] + "\n"
                raise RunException("Verifying reference hash failed." +
                    full_err_str)

def run_test(testname, basename, cmd, infile, update_reference=False,
            verify_hash=False, extra_args=None):
    """
    Runs the test `cmd` and compare against reference results.

    The `cmd` is executed via `run` (passing in `basename` and `infile`) and
    the output is saved in the `output` directory. The generated json file is
    then compared against reference results and if it differs, the
    RunException is thrown.

    Arguments:

    basename ........... name of the run
    cmd ................ command to run, can use {infile} and {outfile}
    infile ............. optional input file. If present, it will check that
                         it exists and hash it.
    update_reference ... if True, it will copy the output into the reference
                         directory as reference results, overwriting old ones
    verify_hash ...... if True, it will check the hash in the committed
                         json file and the hash for the committed references
                         directory as reference results, overwriting old ones
    extra_args ......... Extra arguments to append to the command that are not
                         part of the hash

    Examples:

    >>> run_test("cat12", "cat {infile} > {outfile}", "cat.txt",
    ...     update_reference=True)
    >>> run_test("cat12", "cat {infile} > {outfile}", "cat.txt")
    """
    s = f"{testname} * {basename}"
    basename = bname(basename, cmd, infile)
    infile = os.path.join("tests", infile)
    jo = run(basename, cmd, OUTPUT_DIR, infile=infile,
             extra_args=extra_args)
    jr = os.path.join(REFERENCE_DIR, os.path.basename(jo))
    if not os.path.exists(jo):
        raise FileNotFoundError(
            f"The output json file '{jo}' for {testname} does not exist")

    try:
        do = json.load(open(jo))
    except json.decoder.JSONDecodeError:
        print("JSON failed to be decoded")
        print(f"Filename: {jo}")
        raise
    if update_reference:
        do_update_reference(jo, jr, do)
        return

    if not os.path.exists(jr):
        raise FileNotFoundError(
            f"The reference json file '{jr}' for {testname} does not exist")

    dr = json.load(open(jr))

    if verify_hash:
        do_verify_reference_hash(jr, dr, s)
        return

    if do != dr:
        # This string builds up the error message. Print test name in red in the beginning.
        # More information is added afterwards.
        full_err_str = f"\n{(color(fg.red)+color(style.bold))}{s}{color(fg.reset)+color(style.reset)}\n"
        e = _compare_eq_dict(do, dr)
        full_err_str += "The JSON metadata differs against reference results\n"
        full_err_str += "Reference JSON: " + jr + "\n"
        full_err_str += "Output JSON:    " + jo + "\n"
        full_err_str += "\n".join(e)

        for field in ["outfile", "stdout", "stderr"]:
            hash_field = field + "_hash"
            if not do[hash_field] and dr[hash_field]:
                full_err_str += f"\n=== MISSING OUTPUT {field.upper()} ===\n"
                full_err_str += f"Expected {field} to be generated but it was not.\n"
                reference_file = os.path.join(REFERENCE_DIR, dr[field])
                if os.path.exists(reference_file):
                    if field == "stdout":
                        # For stdout, show only first 10 lines
                        full_err_str += f"\n=== EXPECTED CONTENT (first 10 lines from reference) ===\n"
                        try:
                            with open(reference_file, 'r', encoding='utf-8', errors='replace') as f:
                                lines = f.readlines()
                                preview = ''.join(lines[:10])
                                full_err_str += preview if preview else "(empty file)\n"
                                if len(lines) > 10:
                                    full_err_str += f"\n... ({len(lines) - 10} more lines, see {reference_file})\n"
                        except Exception as e:
                            full_err_str += f"(could not read reference file: {e})\n"
                    else:
                        # For stderr and outfile, use get_error_diff which will handle diff
                        output_file = os.path.join(OUTPUT_DIR, do[field] if do[field] else "missing")
                        full_err_str = get_error_diff(
                            reference_file, output_file, full_err_str, field)
            elif not dr[hash_field] and do[hash_field]:
                full_err_str += f"\n=== UNEXPECTED OUTPUT {field.upper()} ===\n"
                full_err_str += f"Did not expect {field} to be generated but it was.\n"
                output_file = os.path.join(OUTPUT_DIR, do[field])
                if os.path.exists(output_file):
                    if field == "stdout":
                        # For stdout, show only first 10 lines
                        full_err_str += f"\n=== ACTUAL OUTPUT (first 10 lines) ===\n"
                        try:
                            with open(output_file, 'r', encoding='utf-8', errors='replace') as f:
                                lines = f.readlines()
                                preview = ''.join(lines[:10])
                                full_err_str += preview if preview else "(empty file)\n"
                                if len(lines) > 10:
                                    full_err_str += f"\n... ({len(lines) - 10} more lines, see {output_file})\n"
                        except Exception as e:
                            full_err_str += f"(could not read output file: {e})\n"
                    else:
                        # For stderr and outfile, use get_error_diff
                        reference_file = os.path.join(REFERENCE_DIR, dr[field] if dr[field] else "missing")
                        full_err_str = get_error_diff(
                            reference_file, output_file, full_err_str, field)
            elif do[hash_field] != dr[hash_field]:
                output_file = os.path.join(OUTPUT_DIR, do[field])
                reference_file = os.path.join(REFERENCE_DIR, dr[field])
                full_err_str = get_error_diff(
                    reference_file, output_file, full_err_str, field)
        raise RunException(
            "Testing with reference output failed." +
            full_err_str)
    if no_color:
        log.debug(s + " PASS")
    else:
        log.debug(s + " " + check())


def tester_main(compiler, single_test, is_lcompilers_executable_installed=False):
    parser = argparse.ArgumentParser(description=f"{compiler} Test Suite")
    parser.add_argument("-u", "--update", action="store_true",
                        help="update all reference results")
    parser.add_argument("-vh", "--verify-hash", action="store_true",
                        help="Verify all reference hashes")
    parser.add_argument("-l", "--list", action="store_true",
                        help="list all tests")
    parser.add_argument("-t", "--test",
                        action="append", nargs="*",
                        help="Run specific tests")
    parser.add_argument("-b", "--backend",
                        action="append", nargs="*",
                        help="Run specific backends")
    parser.add_argument("-v", "--verbose", action="store_true",
                        help="increase test verbosity")
    parser.add_argument("--exclude-test", metavar="TEST",
                        action="append", nargs="*",
                        help="Exclude specific tests"),
    parser.add_argument("--exclude-backend", metavar="BACKEND",
                        action="append", nargs="*",
                        help="Exclude specific backends, only works when -b is not specified"),
    parser.add_argument("--no-llvm", action="store_true",
                        help="Skip LLVM tests")
    parser.add_argument("--skip-run-with-dbg", action="store_true",
                        help="Skip runtime tests with debugging information enabled")
    parser.add_argument("-s", "--sequential", action="store_true",
                        help="Run all tests sequentially")
    parser.add_argument("-j", "--jobs", type=int,
                        help="Maximum number of parallel test workers")
    parser.add_argument("--no-color", action="store_true",
                    help="Turn off colored tests output")
    parser.add_argument("--continue-on-failure", action="store_true",
                    help="Run every test and report all failures")
    parser.add_argument("--compiler-dir",
                        help="Use the compiler in this directory instead of src/bin")
    parser.add_argument("--require-llvm", type=int, metavar="MAJOR",
                        help="Exit before running or updating any test unless "
                        "the compiler uses this LLVM major version")
    parser.add_argument("--build-dir",
                        help="Run the tests in this directory and write all "
                        "their files there instead of the source tree")
    args = parser.parse_args()
    if args.jobs is not None and args.jobs < 1:
        parser.error("--jobs must be positive")
    update_reference = args.update
    verify_hash = args.verify_hash
    list_tests = args.list
    specific_tests = list(
        itertools.chain.from_iterable(
            args.test)) if args.test else None
    specific_backends = set(
        itertools.chain.from_iterable(
            args.backend)) if args.backend else None
    excluded_tests = list(itertools.chain.from_iterable(
        args.exclude_test)) if args.exclude_test else None
    excluded_backends = set(itertools.chain.from_iterable(
        args.exclude_backend)) if args.exclude_backend and specific_backends is None else None
    verbose = args.verbose
    no_llvm = args.no_llvm
    skip_run_with_dbg = args.skip_run_with_dbg
    global no_color
    no_color = args.no_color
    continue_on_failure = args.continue_on_failure
    failures = []

    def run_one(test, skip_dbg, color_off):
        try:
            single_test(test,
                        update_reference=update_reference,
                        verify_hash=verify_hash,
                        specific_backends=specific_backends,
                        excluded_backends=excluded_backends,
                        verbose=verbose,
                        no_llvm=no_llvm,
                        skip_run_with_dbg=skip_dbg,
                        no_color=color_off)
        except RunException as exc:
            return exc
        return None

    # So that the tests find the `lcompiler` executable
    if args.compiler_dir:
        compiler_dir = os.path.abspath(args.compiler_dir)
        if shutil.which(compiler.lower(), path=compiler_dir) is None:
            parser.error(f"{compiler.lower()} not found in {compiler_dir}")
        os.environ["PATH"] = compiler_dir + os.pathsep + os.environ["PATH"]
    elif not is_lcompilers_executable_installed:
        os.environ["PATH"] = os.path.join(SRC_DIR, "bin") \
            + os.pathsep + os.environ["PATH"]

    if args.require_llvm is not None:
        check_llvm_version(compiler.lower(), args.require_llvm)
    if args.build_dir:
        use_build_dir(args.build_dir)

    # A full update keeps the old references until every test has passed and
    # then removes the ones it did not write, so a failed update deletes
    # nothing. An update narrowed by any option rewrites only the selected
    # references and never removes the others.
    remove_stale_references = update_reference and not (
        specific_tests or specific_backends or excluded_tests
        or excluded_backends or no_llvm or skip_run_with_dbg)
    written_references.clear()
    with open(os.path.join(ROOT_DIR, "tests", "tests.toml"), "rb") as f:
         test_data = tomli.load(f)
    test_for_duplicates(test_data)
    filtered_tests = test_data["test"]
    if specific_tests:
        filtered_tests = [test for test in filtered_tests if any(
            re.search(t, test["filename"]) for t in specific_tests)]
    if excluded_tests:
        filtered_tests = [test for test in filtered_tests if not any(
            re.search(t, test["filename"]) for t in excluded_tests)]
    if specific_backends:
        filtered_tests = [
            test for test in filtered_tests if any(
                b in test for b in specific_backends)]
    if excluded_backends:
        filtered_tests = [test for test in filtered_tests if any(
            b not in excluded_backends and b != "filename" for b in test)]

    for test in filtered_tests:
        if 'extrafiles' in test:
            if continue_on_failure:
                exc = run_one(test, skip_run_with_dbg, True)
                if exc:
                    failures.append(exc)
            else:
                single_test(test,
                    update_reference=update_reference,
                    verify_hash=verify_hash,
                    specific_backends=specific_backends,
                    excluded_backends=excluded_backends,
                    verbose=verbose,
                    no_llvm=no_llvm,
                    skip_run_with_dbg=skip_run_with_dbg,
                    no_color=True)
    filtered_tests = [test for test in filtered_tests if 'extrafiles' not in test]

    if continue_on_failure:
        if args.sequential:
            for test in filtered_tests:
                exc = run_one(test, skip_run_with_dbg, no_color)
                if exc:
                    failures.append(exc)
        else:
            with ThreadPoolExecutor(max_workers=args.jobs) as ex:
                for exc in ex.map(
                        lambda test: run_one(test, skip_run_with_dbg, no_color),
                        filtered_tests):
                    if exc:
                        failures.append(exc)
    elif args.sequential:
        for test in filtered_tests:
            single_test(test,
                        update_reference=update_reference,
                        verify_hash=verify_hash,
                        specific_backends=specific_backends,
                        excluded_backends=excluded_backends,
                        verbose=verbose,
                        no_llvm=no_llvm,
                        skip_run_with_dbg=skip_run_with_dbg,
                        no_color=no_color)
    # run in parallel
    else:
        single_tester_partial_args = partial(
            single_test,
            update_reference=update_reference,
            verify_hash=verify_hash,
            specific_backends=specific_backends,
            excluded_backends=excluded_backends,
            verbose=verbose,
            no_llvm=no_llvm,
            skip_run_with_dbg=skip_run_with_dbg,
            no_color=no_color)
        with ThreadPoolExecutor(max_workers=args.jobs) as ex:
            futures = ex.map(single_tester_partial_args, filtered_tests)
            for f in futures:
                if not f:
                    ex.shutdown(wait=False)
    if failures:
        for exc in failures:
            print(exc, file=sys.stderr)
        print("%d checks failed." % len(failures), file=sys.stderr)
        sys.exit(1)
    if remove_stale_references:
        remove_unwritten_references()
    if list_tests:
        return

    if update_reference:
        log.info("Test references updated.")
    elif verify_hash:
        if no_color:
            log.info("Test references hash verfied.")
        else:
            log.info(
                f"{(color(fg.green) + color(style.bold))}Test references hash verfied."
                f"{color(fg.reset) + color(style.reset)}")
    else:
        if no_color:
            log.info("TESTS PASSED")
        else:
            log.info(
                f"{(color(fg.green) + color(style.bold))}TESTS PASSED"
                f"{color(fg.reset) + color(style.reset)}")
