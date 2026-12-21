#!/usr/bin/env python3
"""Driver tests for multi-file `-c` compilation and monolithic `.lfortran_asr` objects."""

import argparse
import os
import subprocess
import sys
import tempfile


def run_cmd(cmd, cwd):
    return subprocess.run(
        cmd,
        cwd=cwd,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        universal_newlines=True,
    )


def expect_ok(cmd, cwd, label):
    p = run_cmd(cmd, cwd)
    if p.returncode != 0:
        return [f"{label}: {' '.join(cmd)} exited with {p.returncode}\n{p.stdout}"]
    return []


def test_multi_file_c_compiles_all_inputs(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "mod_a.f90"), "w") as f:
            f.write(
                "module mod_a\n"
                "    integer, parameter :: a_val = 10\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "mod_b.f90"), "w") as f:
            f.write(
                "module mod_b\n"
                "    use mod_a, only: a_val\n"
                "    integer, parameter :: b_val = a_val + 5\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "legacy_c.f"), "w") as f:
            f.write(
                "C     Fixed-form comment\n"
                "      SUBROUTINE LEGACY_C(X)\n"
                "      INTEGER X\n"
                "      X = X + 1\n"
                "      END\n"
            )

        failures += expect_ok(
            [
                lfortran,
                "--no-color",
                "--fixed-form-infer",
                "-c",
                "mod_a.f90",
                "mod_b.f90",
                "legacy_c.f",
            ],
            cwd,
            "multi-file -c with mixed free/fixed form",
        )
        for expected in ("mod_a.mod", "mod_b.mod", "mod_a.o", "mod_b.o", "legacy_c.o"):
            if not os.path.isfile(os.path.join(cwd, expected)):
                failures.append(f"multi-file -c did not create {expected}")
    return failures


def test_multi_file_c_rejects_output_flag(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write("module a_mod\nend module\n")
        with open(os.path.join(cwd, "b.f90"), "w") as f:
            f.write("module b_mod\nend module\n")

        p = run_cmd(
            [lfortran, "--no-color", "-c", "a.f90", "b.f90", "-o", "out.o"],
            cwd,
        )
        if p.returncode == 0:
            failures.append("expected -c with multiple files and -o to fail")
        elif "cannot specify -o with -c, -S or -E with multiple files" not in p.stdout:
            failures.append(
                "unexpected diagnostic for -c with multiple files and -o:\n"
                + p.stdout
            )
    return failures


def test_missing_second_file_reports_error(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write("module a_mod\nend module\n")

        p = run_cmd(
            [lfortran, "--no-color", "-c", "a.f90", "does_not_exist.f90"],
            cwd,
        )
        if p.returncode == 0:
            failures.append("expected missing second input file to fail")
        elif "does_not_exist.f90" not in p.stdout:
            failures.append(
                "expected missing filename in error output:\n" + p.stdout
            )
    return failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()

    os.makedirs(args.workdir, exist_ok=True)
    failures = []
    failures += test_multi_file_c_compiles_all_inputs(args.lfortran, args.workdir)
    failures += test_multi_file_c_rejects_output_flag(args.lfortran, args.workdir)
    failures += test_missing_second_file_reports_error(args.lfortran, args.workdir)

    if failures:
        for failure in failures:
            print("FAIL:", failure, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
