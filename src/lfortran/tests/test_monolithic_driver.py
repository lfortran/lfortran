#!/usr/bin/env python3
"""Driver tests for multi-file `-c` compilation and monolithic `.lfortran_asr` objects."""

import argparse
import os
import shutil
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


def test_monolithic_c_and_link_end_to_end(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "m.f90"), "w") as f:
            f.write(
                "module m_e2e\n"
                "    implicit none\n"
                "    integer :: v = 40\n"
                "contains\n"
                "    subroutine inc()\n"
                "        v = v + 2\n"
                "    end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "s.f90"), "w") as f:
            f.write(
                "subroutine run_e2e(out)\n"
                "    use m_e2e, only: v, inc\n"
                "    implicit none\n"
                "    integer, intent(out) :: out\n"
                "    call inc()\n"
                "    out = v\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "empty.f90"), "w") as f:
            f.write("! empty file\n")
        with open(os.path.join(cwd, "p.f90"), "w") as f:
            f.write(
                "program p_e2e\n"
                "    implicit none\n"
                "    interface\n"
                "        subroutine run_e2e(out)\n"
                "            integer, intent(out) :: out\n"
                "        end subroutine\n"
                "    end interface\n"
                "    integer :: x\n"
                "    call run_e2e(x)\n"
                "    if (x /= 42) error stop 1\n"
                "end program\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "m.f90", "s.f90", "empty.f90", "p.f90"],
            cwd,
            "monolithic multi-file -c",
        )
        exe = os.path.join(cwd, "app.exe" if os.name == "nt" else "app")
        failures += expect_ok(
            [lfortran, "--no-color", "m.o", "s.o", "empty.o", "p.o", "-o", exe],
            cwd,
            "monolithic link",
        )
        if not failures:
            failures += expect_ok([exe], cwd, "run monolithic executable")

        # Linking only an empty monolithic object must still report no main program
        p_empty = run_cmd(
            [lfortran, "--no-color", "empty.o", "-o", exe + ".empty"],
            cwd,
        )
        if p_empty.returncode == 0:
            failures.append("expected linking only empty.o to fail")
        elif "no main program found" not in p_empty.stdout:
            failures.append(
                "unexpected diagnostic when linking only empty.o:\n"
                + p_empty.stdout
            )
    return failures


def test_monolithic_object_sentinel_with_external_linker(lfortran, workdir):
    if os.name == "nt":
        return []
    cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if not cc:
        return []
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write("program p\n    print *, 1\nend program\n")
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "main.f90", "-o", "main.o"],
            cwd,
            "compile monolithic main.o",
        )
        p = run_cmd([cc, "main.o", "-o", "app"], cwd)
        sentinel = (
            "__lfortran_monolithic_object_must_be_linked_with_lfortran_"
            "or_compiled_with_separate_compilation"
        )
        if p.returncode == 0:
            failures.append("expected system C linker to reject monolithic stub object")
        elif sentinel not in p.stdout:
            failures.append(
                f"expected sentinel '{sentinel}' in external linker output:\n"
                + p.stdout
            )
    return failures


def test_separate_compilation_rejects_monolithic_object(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write("program p\n    print *, 1\nend program\n")
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "main.f90", "-o", "main.o"],
            cwd,
            "compile monolithic main.o",
        )
        p = run_cmd(
            [
                lfortran,
                "--no-color",
                "--separate-compilation",
                "main.o",
                "-o",
                "app",
            ],
            cwd,
        )
        if p.returncode == 0:
            failures.append(
                "expected --separate-compilation link to reject monolithic main.o"
            )
        elif "--separate-compilation" not in p.stdout:
            failures.append(
                "expected clear --separate-compilation mismatch diagnostic:\n"
                + p.stdout
            )
    return failures


def test_monolithic_c_preserves_compile_options(lfortran, workdir):
    if os.name == "nt":
        return []
    cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if not cc:
        return []
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "c_helper.c"), "w") as f:
            f.write("int ext_add_(int *a, int *b) { return *a + *b; }\n")
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write(
                "program p_opts\n"
                "    implicit none\n"
                "    interface\n"
                "        integer function ext_add(a, b)\n"
                "            integer, intent(in) :: a, b\n"
                "        end function\n"
                "    end interface\n"
                "    if (ext_add(19, 23) /= 42) error stop 1\n"
                "end program\n"
            )
        failures += expect_ok(
            [cc, "-c", "c_helper.c", "-o", "c_helper.o"],
            cwd,
            "compile C helper",
        )
        failures += expect_ok(
            [
                lfortran,
                "--no-color",
                "--mangle-underscore-external",
                "-c",
                "main.f90",
                "-o",
                "main.o",
            ],
            cwd,
            "compile main.f90 with --mangle-underscore-external -c",
        )
        exe = os.path.join(cwd, "app")
        # Link WITHOUT passing --mangle-underscore-external on the link line
        failures += expect_ok(
            [lfortran, "--no-color", "main.o", "c_helper.o", "-o", exe],
            cwd,
            "link monolithic main.o without repeating -c options",
        )
        if not failures:
            failures += expect_ok([exe], cwd, "run app with preserved -c options")
    return failures


def test_monolithic_c_gpu_offload_diagnostics(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "bad_gpu.f90"), "w") as f:
            f.write(
                "program bad_gpu\n"
                "    implicit none\n"
                "    character(len=2) :: s(4)\n"
                "    integer :: i\n"
                "    do concurrent (i = 1:4)\n"
                "        s(i) = 'ok'\n"
                "    end do\n"
                "end program\n"
            )
        out_o = os.path.join(cwd, "bad_gpu.o")
        p = run_cmd(
            [lfortran, "--no-color", "--gpu=cuda", "-c", "bad_gpu.f90", "-o", out_o],
            cwd,
        )
        if p.returncode != 5:
            failures.append(
                f"expected --gpu=cuda -c on unsupported loop to exit 5, got {p.returncode}\n"
                + p.stdout
            )
        if "ASR pass error" not in p.stdout:
            failures.append(
                "expected ASR pass error diagnostic for --gpu=cuda -c:\n" + p.stdout
            )
        if os.path.exists(out_o):
            failures.append("expected no .o file to be written when --gpu=cuda -c fails")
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
    failures += test_monolithic_c_and_link_end_to_end(args.lfortran, args.workdir)
    failures += test_monolithic_object_sentinel_with_external_linker(
        args.lfortran, args.workdir
    )
    failures += test_separate_compilation_rejects_monolithic_object(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_c_preserves_compile_options(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_c_gpu_offload_diagnostics(
        args.lfortran, args.workdir
    )

    if failures:
        for failure in failures:
            print("FAIL:", failure, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
