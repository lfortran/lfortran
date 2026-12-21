#!/usr/bin/env python3
"""Check that a warning promoted to an error fails the command.

A warning that `--warnings-as-errors` promotes is an error of the stage that
reports it: the command must exit with a nonzero status and write no output,
as for any other error of that stage. Without the promotion the same command
must succeed.
"""

import argparse
import json
import os
import subprocess
import sys
import tempfile

# The C preprocessor reports `#warning`
CPP_WARNING = """\
program cpp_warning
implicit none
#define ADD(a, b) a + b
print *, ADD(1, 2)
#warning hello
end program
"""

# Without `--cpp` a directive is ignored with a warning: the prescanner
# reports the one in a continued character literal, the tokenizer the other
DIRECTIVE_IN_LITERAL = """\
program directive_in_literal
implicit none
character(6) :: s
s = 'abc&
#ifdef X
&d&
#endif
&ef'
print *, s
end program
"""

IGNORED_DIRECTIVE = """\
program ignored_directive
implicit none
integer :: x
x = 5
#ifdef X
x = 6
#endif
print *, x
end program
"""

# With `--cpp` the tokenizer reports an unknown directive
UNKNOWN_DIRECTIVE = """\
program unknown_directive
implicit none
integer :: x
x = 5
#iffy
print *, x
end program
"""

failures = []


def run(lfortran, cwd, args):
    cmd = [lfortran, "--no-color"] + args
    p = subprocess.run(cmd, cwd=cwd, stdout=subprocess.PIPE,
                       stderr=subprocess.PIPE, universal_newlines=True)
    return cmd, p


def fail(cmd, p, why):
    failures.append("%s: %s\nstdout:\n%s\nstderr:\n%s" % (
        " ".join(cmd), why, p.stdout, p.stderr))


def check(lfortran, workdir, name, source, args, output=None,
          stdout=None):
    """Runs `args` on `source` with and without `--warnings-as-errors`.

    `output` is a file that the command writes, or `source` itself for an
    in-place rewrite. `stdout` is text that only the output on stdout has.
    """
    for promote in [False, True]:
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            with open(os.path.join(cwd, name), "w") as f:
                f.write(source)
            extra = ["--warnings-as-errors"] if promote else []
            cmd, p = run(lfortran, cwd, extra + args + [name])
            if not promote:
                if p.returncode != 0:
                    fail(cmd, p, "exit status %d" % p.returncode)
                continue
            if p.returncode == 0:
                fail(cmd, p, "exit status 0 for a promoted warning")
            if "[--warnings-as-errors]" not in p.stderr:
                fail(cmd, p, "the promoted warning is not reported")
            if stdout is not None and stdout in p.stdout:
                fail(cmd, p, "the output was written to stdout")
            if output == name:
                with open(os.path.join(cwd, name)) as f:
                    if f.read() != source:
                        fail(cmd, p, "%s was rewritten" % name)
            elif output is not None:
                for written in os.listdir(cwd):
                    if written.startswith(output):
                        fail(cmd, p, "%s was written" % written)


# A style suggestion (`.eq.`) and the implicit-save warning
IMPLICIT_SAVE = """\
subroutine implicit_save()
implicit none
integer :: x = 5
if (x .eq. 1) print *, x
end subroutine
"""

# The LSP severities of the diagnostic levels
ERROR, WARNING, STYLE = 0, 1, 4
SAVE = "Assuming implicit save attribute for variable declaration"
EQ = "Use '==' instead of '.eq.'"


def check_show_errors(lfortran, workdir, args, expected):
    """`--show-errors` reports what the compiler reports, with severities"""
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        name = "implicit_save.f90"
        with open(os.path.join(cwd, name), "w") as f:
            f.write(IMPLICIT_SAVE)
        cmd, p = run(lfortran, cwd, ["--show-errors"] + args + [name])
        try:
            diagnostics = json.loads(p.stdout)["diagnostics"]
        except (ValueError, KeyError) as e:
            fail(cmd, p, "invalid JSON: %s" % e)
            return
        got = sorted((d["severity"], d["message"]) for d in diagnostics)
        if got != sorted(expected):
            fail(cmd, p, "diagnostics %s, expected %s" % (got, expected))


# WebAssembly code generation emits an integer for a pointer, with a warning
POINTER = """\
program pointer
implicit none
integer, pointer :: x
print *, 1
end program
"""


# A program with the implicit-save warning
IMPLICIT_SAVE_PROGRAM = """\
program implicit_save_program
implicit none
print *, 1
contains
subroutine f()
integer :: x = 5
print *, x
end subroutine
end program
"""


def check_failed_pass_dump(lfortran, workdir, dump, action):
    """A failed pass dump fails the command before its other action"""
    for suppress in [False, True]:
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            name = "implicit_save_program.f90"
            with open(os.path.join(cwd, name), "w") as f:
                f.write(IMPLICIT_SAVE_PROGRAM)
            sentinel = "sentinel\n"
            with open(os.path.join(cwd, "out.f90"), "w") as f:
                f.write(sentinel)
            extra = ["--no-warnings=implicit-save"] if suppress else []
            cmd, p = run(lfortran, cwd, [dump] + action + extra
                         + ["--warnings-as-errors=implicit-save", name])
            with open(os.path.join(cwd, "out.f90")) as f:
                written = f.read() != sentinel
            if suppress:
                if p.returncode != 0:
                    fail(cmd, p, "exit status %d" % p.returncode)
                if not written and p.stdout == "":
                    fail(cmd, p, "no output")
                continue
            if p.returncode == 0:
                fail(cmd, p, "exit status 0 for a promoted warning")
            if "[--warnings-as-errors=implicit-save]" not in p.stderr:
                fail(cmd, p, "the promoted warning is not reported")
            if p.stdout != "":
                fail(cmd, p, "output was written to stdout")
            if written:
                fail(cmd, p, "out.f90 was rewritten")


GPU_FALLBACK = "parallel loop runs on the CPU"


def check_show_asr_pass_warning(lfortran, workdir, gpu_source, options,
                                level, action=None):
    """`--show-asr` reports the warnings of the ASR passes it runs, as does
    a pass dump before another `action`"""
    if action is None:
        action = ["--show-asr",
                  "--pass=parallel_canonicalize,parallel_dispatch"]
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        name = "gpu_metal_291.f90"
        with open(os.path.join(cwd, name), "w") as f:
            f.write(gpu_source)
        cmd, p = run(lfortran, cwd, options + ["--gpu=cuda",
            "--gpu-allow-cpu-fallback"] + action + [name])
        count = p.stderr.count(GPU_FALLBACK)
        if level is None:
            if count != 0:
                fail(cmd, p, "the suppressed warning is reported")
        elif count != 1 or "%s: %s" % (level, GPU_FALLBACK) not in p.stderr:
            fail(cmd, p, "expected one %s: %s" % (level, GPU_FALLBACK))
        if (p.returncode == 0) != (level != "error"):
            fail(cmd, p, "exit status %d" % p.returncode)
        if ("TranslationUnit" in p.stdout) != (level != "error"):
            fail(cmd, p, "unexpected output")


EMPTY_PROGRAM = """\
program empty
implicit none
end program
"""


def check_deprecated_generate_object_code(lfortran, workdir):
    """`--generate-object-code` obeys `deprecated-option` warning controls"""
    cases = [
        ([], 0, "warning: '--generate-object-code'",
         "[--warnings=deprecated-option]", True),
        (["--no-warnings=deprecated-option"], 0, None, None, True),
        (["--warnings-as-errors"], 1, "error: '--generate-object-code'",
         "[--warnings-as-errors=deprecated-option]", False),
        (["--warnings-as-errors=deprecated-option"], 1,
         "error: '--generate-object-code'",
         "[--warnings-as-errors=deprecated-option]", False),
    ]
    for extra, expect_rc, expect_msg, expect_suffix, expect_output in cases:
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            name = "empty.f90"
            with open(os.path.join(cwd, name), "w") as f:
                f.write(EMPTY_PROGRAM)
            cmd, p = run(lfortran, cwd, ["--generate-object-code"] + extra
                         + ["-c", name, "-o", "out.o"])
            if (p.returncode == 0) != (expect_rc == 0):
                fail(cmd, p, "exit status %d" % p.returncode)
            if expect_msg is None:
                if "--generate-object-code" in p.stderr:
                    fail(cmd, p, "suppressed deprecation warning was reported")
            else:
                if expect_msg not in p.stderr or expect_suffix not in p.stderr:
                    fail(cmd, p, "missing expected deprecation diagnostic")
            written = os.path.exists(os.path.join(cwd, "out.o"))
            if written != expect_output:
                fail(cmd, p, "out.o exists=%s, expected %s"
                     % (written, expect_output))


def check_help_warnings(lfortran, workdir):
    """`--help=warnings` lists warning controls, names, and groups"""
    cmd, p = run(lfortran, workdir, ["--help=warnings"])
    if p.returncode != 0:
        fail(cmd, p, "exit status %d" % p.returncode)
    for token in ["[=SELECTOR]", "implicit-save", "deprecated-option",
                  "Groups:"]:
        if token not in p.stdout:
            fail(cmd, p, "missing %r in --help=warnings output" % token)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    parser.add_argument("--source-dir", required=True)
    args = parser.parse_args()
    lfortran = os.path.abspath(args.lfortran)
    os.makedirs(args.workdir, exist_ok=True)

    name = "cpp_warning.f90"
    for stage in [["--show-prescan"], ["--show-tokens"], ["--show-ast"],
                  ["--show-ast-f90"], ["--show-asr"], ["-c"]]:
        check(lfortran, args.workdir, name, CPP_WARNING, ["--cpp"] + stage)
    check(lfortran, args.workdir, name, CPP_WARNING,
          ["--cpp", "-E", "-o", "out.f90"], output="out.f90")
    check(lfortran, args.workdir, name, CPP_WARNING,
          ["--cpp", "fmt", "-i"], output=name)
    for name, source, args_ in [
            ("directive_in_literal.f90", DIRECTIVE_IN_LITERAL,
             ["--show-prescan"]),
            ("directive_in_literal.f90", DIRECTIVE_IN_LITERAL,
             ["--show-tokens"]),
            ("ignored_directive.f90", IGNORED_DIRECTIVE, ["--show-tokens"]),
            ("unknown_directive.f90", UNKNOWN_DIRECTIVE,
             ["--cpp", "--show-tokens"])]:
        check(lfortran, args.workdir, name, source, args_, stdout="program")

    # The gpu_offload pass reports a clause that the GPU ignores
    with open(os.path.join(args.source_dir, "integration_tests",
                           "gpu_metal_291.f90")) as f:
        gpu_source = f.read()
    check(lfortran, args.workdir, "gpu_metal_291.f90", gpu_source,
          ["--gpu=cuda", "--show-gpu-kernel-source"])
    for options, level in [
            ([], "warning"),
            (["--warnings=all"], "warning"),
            (["--no-warnings"], None),
            (["--warnings-as-errors"], "error"),
            (["--warnings-as-errors", "--no-warnings-as-errors"], "warning")]:
        check_show_asr_pass_warning(lfortran, args.workdir, gpu_source,
                                    options, level)
        check_show_asr_pass_warning(lfortran, args.workdir, gpu_source,
                                    options, level,
                                    ["--dump-all-passes", "--show-ast"])
    check(lfortran, args.workdir, "pointer.f90", POINTER, ["--show-wat"],
          stdout="(module")
    check(lfortran, args.workdir, "pointer.f90", POINTER,
          ["--backend=wasm", "-o", "out.wasm"], output="out.wasm")

    for dump in ["--dump-all-passes", "--dump-all-passes-fortran"]:
        for action in [["--cpp", "-E", "-o", "out.f90"], ["--show-ast"],
                       ["--show-prescan"], ["--show-tokens"]]:
            check_failed_pass_dump(lfortran, args.workdir, dump, action)

    warning = (WARNING, SAVE + " [--warnings=implicit-save]")
    error = (ERROR, SAVE + " [--warnings-as-errors=implicit-save]")
    style = (STYLE, EQ)
    for options, expected in [
            ([], [style, warning]),
            (["--no-warnings"], [style]),
            (["--no-warnings", "--warnings=implicit-save"], [style, warning]),
            (["--warnings=implicit-save", "--no-warnings"], [style, warning]),
            (["--warnings=all", "--no-warnings"], [style, warning]),
            (["--warnings=implicit-save", "--no-warnings=implicit-save"],
             [style]),
            (["--no-style-suggestions"], [warning]),
            (["--no-warnings", "--no-style-suggestions"], []),
            (["--warnings-as-errors=implicit-save"], [style, error])]:
        check_show_errors(lfortran, args.workdir, options, expected)

    check_deprecated_generate_object_code(lfortran, args.workdir)
    check_help_warnings(lfortran, args.workdir)

    if failures:
        print("\n\n".join(failures))
        print("%d failure(s)" % len(failures))
        return 1
    print("OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
