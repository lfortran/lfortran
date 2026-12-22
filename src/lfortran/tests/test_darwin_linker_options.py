#!/usr/bin/env python3
"""End-to-end macOS tests for Darwin shared-library linker flags (-install_name,
-compatibility_version, -current_version) forwarded through the lfortran driver."""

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
        text=True,
    )


def test_shared_library_darwin_flags(lfortran, workdir):
    failures = []
    lib_src = (
        "module darwin_lib_mod\n"
        "    implicit none\n"
        "contains\n"
        "    integer function add_one(x)\n"
        "        integer, intent(in) :: x\n"
        "        add_one = x + 1\n"
        "    end function\n"
        "end module\n"
    )
    main_src = (
        "program darwin_main\n"
        "    use darwin_lib_mod, only: add_one\n"
        "    implicit none\n"
        "    integer :: r\n"
        "    r = add_one(41)\n"
        "    if (r /= 42) error stop 1\n"
        "    print *, r\n"
        "end program\n"
    )

    for label, compile_flags in [
        ("monolithic", []),
        ("separate", ["--separate-compilation"]),
    ]:
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            with open(os.path.join(cwd, "mylib.f90"), "w") as f:
                f.write(lib_src)
            with open(os.path.join(cwd, "main.f90"), "w") as f:
                f.write(main_src)

            p = run_cmd(
                [lfortran, "--no-color", "-c"] + compile_flags
                + ["mylib.f90", "-o", "mylib.o"],
                cwd,
            )
            if p.returncode != 0:
                failures.append(f"[{label}] compile mylib.f90 failed:\n{p.stdout}")
                continue

            install_name = "@rpath/libmylib.dylib"
            dylib = os.path.join(cwd, "libmylib.dylib")
            p = run_cmd(
                [
                    lfortran, "--no-color", "--warnings-as-errors",
                    "--shared", "-o", dylib,
                    "-install_name", install_name,
                    "-compatibility_version", "1.0",
                    "-current_version", "1.2.3",
                    "mylib.o",
                ],
                cwd,
            )
            if p.returncode != 0:
                failures.append(f"[{label}] link libmylib.dylib failed:\n{p.stdout}")
                continue

            p_id = run_cmd(["otool", "-D", dylib], cwd)
            if p_id.returncode != 0 or install_name not in p_id.stdout.splitlines():
                failures.append(
                    f"[{label}] otool -D did not report {install_name!r}:\n{p_id.stdout}"
                )

            p_ver = run_cmd(["otool", "-L", dylib], cwd)
            if (
                p_ver.returncode != 0
                or "compatibility version 1.0.0, current version 1.2.3" not in p_ver.stdout
            ):
                failures.append(
                    f"[{label}] otool -L did not report expected versions:\n{p_ver.stdout}"
                )

            exe = os.path.join(cwd, "darwin_main")
            p = run_cmd(
                [
                    lfortran, "--no-color"] + compile_flags + [
                    "main.f90",
                    "-L", cwd, "-lmylib",
                    "--linker-arg=-rpath", "--linker-arg=" + cwd,
                    "-o", exe,
                ],
                cwd,
            )
            if p.returncode != 0:
                failures.append(f"[{label}] link darwin_main failed:\n{p.stdout}")
                continue

            p_run = run_cmd([exe], cwd)
            if p_run.returncode != 0 or p_run.stdout.strip() != "42":
                failures.append(
                    f"[{label}] darwin_main run failed (rc={p_run.returncode}):\n{p_run.stdout}"
                )

    return failures


def test_missing_and_empty_argument_errors(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        for flag in ("-install_name", "-compatibility_version", "-current_version"):
            p = run_cmd([lfortran, "--no-color", "--shared", flag], cwd)
            expected = f"error: missing argument for '{flag}'"
            if p.returncode == 0 or expected not in p.stdout:
                failures.append(
                    f"expected {expected!r} for trailing {flag}, got rc={p.returncode}:\n{p.stdout}"
                )

            p = run_cmd([lfortran, "--no-color", "--shared", flag, "", "dummy.o"], cwd)
            expected = f"error: empty argument for '{flag}'"
            if p.returncode == 0 or expected not in p.stdout:
                failures.append(
                    f"expected {expected!r} for empty {flag}, got rc={p.returncode}:\n{p.stdout}"
                )
    return failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()

    lfortran = os.path.abspath(args.lfortran)
    workdir = os.path.abspath(args.workdir)
    os.makedirs(workdir, exist_ok=True)
    failures = []
    failures += test_shared_library_darwin_flags(lfortran, workdir)
    failures += test_missing_and_empty_argument_errors(lfortran, workdir)
    if failures:
        for failure in failures:
            print("FAIL:", failure, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
