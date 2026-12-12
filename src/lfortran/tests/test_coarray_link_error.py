#!/usr/bin/env python3
"""Check actionable diagnostics when `--coarray` linking fails (#19355).

When a user links a program with `--coarray` without supplying a PRIF coarray
runtime library (such as Caffeine), the linker fails with undefined references
to `__module_prif_*` symbols. LFortran must emit a clear note on stderr
explaining the PRIF/Caffeine requirement and the single-image alternative,
while leaving compile-only builds, non-coarray link errors, and single-image
builds unaffected.
"""

import argparse
import os
import subprocess
import sys
import tempfile

COARRAY_PROGRAM = """\
program coarray_link_error
    implicit none
    print *, this_image()
end program
"""

UNDEFINED_EXTERNAL_PROGRAM = """\
program undefined_external_symbol
    implicit none
    interface
        subroutine missing_external_sub()
        end subroutine
    end interface
    call missing_external_sub()
end program
"""

REQUIRED_COARRAY_NOTE_FRAGMENTS = [
    "PRIF",
    "Caffeine",
    "https://go.lbl.gov/caffeine",
    "-lcaffeine",
    "single-image",
]


def run_cmd(cmd, cwd):
    return subprocess.run(
        cmd,
        cwd=cwd,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        universal_newlines=True,
        timeout=120,
    )


def format_failure(cmd, message, proc):
    return "%s: %s\nstdout:\n%s\nstderr:\n%s" % (
        " ".join(cmd),
        message,
        proc.stdout,
        proc.stderr,
    )


def check_coarray_link_failure(lfortran, workdir, extra_flags):
    """Linking with `--coarray` and no PRIF runtime prints PRIF/Caffeine note."""
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "coarray_prog.f90")
        out = os.path.join(cwd, "coarray_prog.out")
        with open(src, "w") as f:
            f.write(COARRAY_PROGRAM)
        cmd = [lfortran, "--no-color", "--coarray"] + extra_flags + [
            src, "-o", out,
        ]
        p = run_cmd(cmd, cwd)
        problems = []
        if p.returncode == 0:
            problems.append("exited with status 0")
        for fragment in REQUIRED_COARRAY_NOTE_FRAGMENTS:
            if fragment not in p.stderr:
                problems.append("stderr missing %r" % fragment)
        if problems:
            return [format_failure(cmd, "; ".join(problems), p)]
        return []


def check_coarray_compile_only(lfortran, workdir):
    """`--coarray -c` succeeds and does not print the link note."""
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "coarray_obj.f90")
        obj = os.path.join(cwd, "coarray_obj.o")
        with open(src, "w") as f:
            f.write(COARRAY_PROGRAM)
        cmd = [lfortran, "--no-color", "--coarray", "-c", src, "-o", obj]
        p = run_cmd(cmd, cwd)
        problems = []
        if p.returncode != 0:
            problems.append("exited with status %d" % p.returncode)
        if not os.path.isfile(obj):
            problems.append("did not write object file %s" % obj)
        combined = p.stdout + p.stderr
        for forbidden in ("PRIF", "Caffeine"):
            if forbidden in combined:
                problems.append("unexpectedly printed %r" % forbidden)
        if problems:
            return [format_failure(cmd, "; ".join(problems), p)]
        return []


def check_non_coarray_link_failure(lfortran, workdir):
    """A non-coarray link error must not print the PRIF/Caffeine note."""
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "undef_ext.f90")
        out = os.path.join(cwd, "undef_ext.out")
        with open(src, "w") as f:
            f.write(UNDEFINED_EXTERNAL_PROGRAM)
        cmd = [lfortran, "--no-color", src, "-o", out]
        p = run_cmd(cmd, cwd)
        problems = []
        if p.returncode == 0:
            problems.append("exited with status 0")
        combined = p.stdout + p.stderr
        for forbidden in ("PRIF", "Caffeine"):
            if forbidden in combined:
                problems.append("unexpectedly printed %r" % forbidden)
        if problems:
            return [format_failure(cmd, "; ".join(problems), p)]
        return []


def check_single_image_without_coarray(lfortran, workdir):
    """Compiling and running `this_image()` without `--coarray` prints 1."""
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "single_image.f90")
        out = os.path.join(cwd, "single_image.out")
        with open(src, "w") as f:
            f.write(COARRAY_PROGRAM)
        cmd = [lfortran, "--no-color", src, "-o", out]
        p = run_cmd(cmd, cwd)
        if p.returncode != 0:
            return [format_failure(cmd, "compile/link failed (%d)" % p.returncode, p)]
        run_p = run_cmd([out], cwd)
        if run_p.returncode != 0:
            return [format_failure([out], "run failed (%d)" % run_p.returncode, run_p)]
        if run_p.stdout.strip() != "1":
            return [format_failure(
                [out],
                "expected stdout '1', got %r" % run_p.stdout.strip(),
                run_p,
            )]
        return []


def check_help_mentions_prif_caffeine(lfortran, workdir):
    """`--help` describes `--coarray` as requiring a PRIF runtime such as Caffeine."""
    cmd = [lfortran, "--help"]
    p = run_cmd(cmd, workdir)
    problems = []
    if p.returncode != 0:
        problems.append("exited with status %d" % p.returncode)
    lines = p.stdout.splitlines()
    coarray_block = ""
    for i, line in enumerate(lines):
        if "--coarray" in line:
            coarray_block = "\n".join(lines[i:i + 4])
            break
    if not coarray_block:
        problems.append("could not find --coarray in --help output")
    else:
        for fragment in ("PRIF", "Caffeine"):
            if fragment not in coarray_block:
                problems.append("--coarray help missing %r" % fragment)
    if problems:
        return [format_failure(cmd, "; ".join(problems), p)]
    return []


def check_separate_compilation_link_failure(lfortran, workdir):
    """`-c --coarray` then linking with `--coarray obj.o -o out` prints the note."""
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "sep_coarray.f90")
        obj = os.path.join(cwd, "sep_coarray.o")
        out = os.path.join(cwd, "sep_coarray.out")
        with open(src, "w") as f:
            f.write(COARRAY_PROGRAM)
        compile_cmd = [lfortran, "--no-color", "-c", "--coarray", src, "-o", obj]
        cp = run_cmd(compile_cmd, cwd)
        if cp.returncode != 0 or not os.path.isfile(obj):
            return [format_failure(
                compile_cmd,
                "separate compile failed (%d)" % cp.returncode,
                cp,
            )]
        link_cmd = [lfortran, "--no-color", "--coarray", obj, "-o", out]
        lp = run_cmd(link_cmd, cwd)
        problems = []
        if lp.returncode == 0:
            problems.append("exited with status 0")
        for fragment in REQUIRED_COARRAY_NOTE_FRAGMENTS:
            if fragment not in lp.stderr:
                problems.append("stderr missing %r" % fragment)
        if problems:
            return [format_failure(link_cmd, "; ".join(problems), lp)]
        return []


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()
    lfortran = os.path.abspath(args.lfortran)
    os.makedirs(args.workdir, exist_ok=True)

    failures = []
    for extra_flags in ([], ["--fast"], ["--std=f23"]):
        failures += check_coarray_link_failure(lfortran, args.workdir, extra_flags)
    failures += check_coarray_compile_only(lfortran, args.workdir)
    failures += check_non_coarray_link_failure(lfortran, args.workdir)
    failures += check_single_image_without_coarray(lfortran, args.workdir)
    failures += check_help_mentions_prif_caffeine(lfortran, args.workdir)
    failures += check_separate_compilation_link_failure(lfortran, args.workdir)

    if failures:
        sys.exit("\n\n".join(failures))
    print("ok")


if __name__ == "__main__":
    main()
