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


def test_monolithic_distinct_bindc_both_link_orders(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write(
                "subroutine foo(x) bind(c, name='c_foo')\n"
                "    use iso_c_binding, only: c_int\n"
                "    implicit none\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 10\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "b.f90"), "w") as f:
            f.write(
                "subroutine foo(y)\n"
                "    implicit none\n"
                "    integer, intent(out) :: y\n"
                "    y = 32\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write(
                "program main\n"
                "    use iso_c_binding, only: c_int\n"
                "    implicit none\n"
                "    interface\n"
                "        subroutine foo(y)\n"
                "            integer, intent(out) :: y\n"
                "        end subroutine\n"
                "        subroutine call_c_foo(x) bind(c, name='c_foo')\n"
                "            import :: c_int\n"
                "            integer(c_int), intent(out) :: x\n"
                "        end subroutine\n"
                "    end interface\n"
                "    integer(c_int) :: x\n"
                "    integer :: y\n"
                "    call call_c_foo(x)\n"
                "    call foo(y)\n"
                "    if (x /= 10 .or. y /= 32) error stop 1\n"
                "end program\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "a.f90", "b.f90", "main.f90"],
            cwd,
            "compile distinct bind(c) and Source-ABI foo",
        )
        suffix = ".exe" if os.name == "nt" else ""
        for label, objs in [
            ("b_before_a", ["b.o", "a.o", "main.o"]),
            ("a_before_b", ["a.o", "b.o", "main.o"]),
            ("main_first", ["main.o", "a.o", "b.o"]),
        ]:
            exe = os.path.join(cwd, f"app_{label}{suffix}")
            link_failures = expect_ok(
                [lfortran, "--no-color"] + objs + ["-o", exe],
                cwd,
                f"link distinct bind(c) ({label})",
            )
            failures += link_failures
            if not link_failures:
                failures += expect_ok([exe], cwd, f"run distinct bind(c) ({label})")
    return failures


def test_monolithic_native_c_archive_calls_fortran(lfortran, workdir):
    if os.name == "nt":
        return []
    cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    ar = shutil.which("ar")
    if not cc or not ar:
        return []
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "c_driver.c"), "w") as f:
            f.write(
                "extern int f_from_archive(void);\n"
                "int c_driver(void) { return f_from_archive() + 1; }\n"
            )
        with open(os.path.join(cwd, "f_arch.f90"), "w") as f:
            f.write(
                "integer(c_int) function f_from_archive() bind(c, name='f_from_archive')\n"
                "    use iso_c_binding, only: c_int\n"
                "    f_from_archive = 41\n"
                "end function\n"
            )
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write(
                "program main\n"
                "    use iso_c_binding, only: c_int\n"
                "    implicit none\n"
                "    interface\n"
                "        integer(c_int) function c_driver() bind(c, name='c_driver')\n"
                "            import :: c_int\n"
                "        end function\n"
                "    end interface\n"
                "    if (c_driver() /= 42) error stop 1\n"
                "end program\n"
            )
        with open(os.path.join(cwd, "sep_mod.f90"), "w") as f:
            f.write(
                "module sep_arch_mod\n"
                "    implicit none\n"
                "contains\n"
                "    integer function sep_val()\n"
                "        sep_val = 77\n"
                "    end function\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "use_sep.f90"), "w") as f:
            f.write(
                "program use_sep\n"
                "    use sep_arch_mod, only: sep_val\n"
                "    implicit none\n"
                "    if (sep_val() /= 77) error stop 1\n"
                "end program\n"
            )

        failures += expect_ok(
            [cc, "-c", "c_driver.c", "-o", "c_driver.o"],
            cwd,
            "compile C archive member",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "f_arch.f90", "main.f90"],
            cwd,
            "compile monolithic f_arch.o and main.o",
        )
        failures += expect_ok(
            [ar, "rcs", "libmixed.a", "c_driver.o", "f_arch.o"],
            cwd,
            "create mixed C+Fortran archive",
        )
        failures += expect_ok(
            [ar, "rcs", "libc_wrap.a", "c_driver.o"],
            cwd,
            "create native C archive",
        )
        failures += expect_ok(
            [ar, "rcs", "libf_arch.a", "f_arch.o"],
            cwd,
            "create monolithic Fortran archive",
        )

        exe_mixed = os.path.join(cwd, "app_mixed")
        mixed_failures = expect_ok(
            [lfortran, "--no-color", "main.o", "libmixed.a", "-o", exe_mixed],
            cwd,
            "link monolithic main.o with mixed C+Fortran archive",
        )
        failures += mixed_failures
        if not mixed_failures:
            failures += expect_ok([exe_mixed], cwd, "run mixed archive app")

        exe_sep = os.path.join(cwd, "app_sep")
        sep_failures = expect_ok(
            [lfortran, "--no-color", "main.o", "libc_wrap.a", "libf_arch.a", "-o", exe_sep],
            cwd,
            "link monolithic main.o with separate C and Fortran archives",
        )
        failures += sep_failures
        if not sep_failures:
            failures += expect_ok([exe_sep], cwd, "run separate archives app")

        # Separately-compiled Fortran module inside a native .a archive linked
        # with a monolithic consumer object
        failures += expect_ok(
            [lfortran, "--no-color", "--separate-compilation", "-c", "sep_mod.f90", "-o", "sep_mod.o"],
            cwd,
            "compile separate-compilation module",
        )
        failures += expect_ok(
            [ar, "rcs", "libsep_mod.a", "sep_mod.o"],
            cwd,
            "create native archive with separately-compiled module",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "use_sep.f90", "-o", "use_sep.o"],
            cwd,
            "compile monolithic consumer of separately-compiled module",
        )
        exe_sep_mod = os.path.join(cwd, "app_sep_mod")
        sep_mod_failures = expect_ok(
            [lfortran, "--no-color", "use_sep.o", "libsep_mod.a", "-o", exe_sep_mod],
            cwd,
            "link monolithic consumer with native separately-compiled module archive",
        )
        failures += sep_mod_failures
        if not sep_mod_failures:
            failures += expect_ok([exe_sep_mod], cwd, "run separately-compiled module archive app")
    return failures


def test_monolithic_retained_pdt_module_location_reporting(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "m.f90"), "w") as f:
            f.write(
                "module pdt_loc_m\n"
                "    implicit none\n"
                "    type :: box(k)\n"
                "        integer, kind :: k = 4\n"
                "        integer(k) :: x\n"
                "    end type\n"
                "contains\n"
                "    subroutine m_oob(i)\n"
                "        integer, intent(in) :: i\n"
                "        integer :: a(2)\n"
                "        a = [1, 2]\n"
                "        print *, a(i)\n"
                "    end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "u.f90"), "w") as f:
            f.write(
                "program main\n"
                "    use pdt_loc_m\n"
                "    implicit none\n"
                "    type(box(8)) :: b\n"
                "    b%x = 1\n"
                "    call m_oob(5)\n"
                "end program\n"
            )
        with open(os.path.join(cwd, "other.f90"), "w") as f:
            f.write(
                "subroutine other_sub()\n"
                "    ! padding line 01\n"
                "    ! padding line 02\n"
                "    ! padding line 03\n"
                "    ! padding line 04\n"
                "    ! padding line 05\n"
                "    ! padding line 06\n"
                "    ! padding line 07\n"
                "    ! padding line 08\n"
                "    ! padding line 09\n"
                "    ! padding line 10\n"
                "    print *, 'other'\n"
                "end subroutine\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "m.f90", "u.f90", "other.f90"],
            cwd,
            "compile PDT module and consumer for location test",
        )
        suffix = ".exe" if os.name == "nt" else ""
        for label, objs in [
            ("u_before_other", ["u.o", "other.o"]),
            ("other_before_u", ["other.o", "u.o"]),
        ]:
            exe = os.path.join(cwd, f"app_{label}{suffix}")
            link_failures = expect_ok(
                [lfortran, "--no-color"] + objs + ["-o", exe],
                cwd,
                f"link retained PDT module ({label})",
            )
            failures += link_failures
            if not link_failures:
                p = run_cmd([exe], cwd)
                if p.returncode == 0:
                    failures.append(
                        f"expected bounds-check runtime failure ({label}), got exit 0"
                    )
                elif "m.f90:12" not in p.stdout or "other.f90" in p.stdout:
                    failures.append(
                        f"expected runtime error at m.f90:12 (not other.f90) for {label}, got:\n"
                        + p.stdout
                    )
    return failures


def test_temp_object_basename_collision_disambiguation(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as case_dir:
        dir1 = os.path.join(case_dir, "dir1")
        dir2 = os.path.join(case_dir, "dir2")
        tmp_root = os.path.join(case_dir, "tmp")
        os.makedirs(dir1, exist_ok=True)
        os.makedirs(dir2, exist_ok=True)
        os.makedirs(tmp_root, exist_ok=True)

        f1 = os.path.join(dir1, "unit.f90")
        f2 = os.path.join(dir2, "unit.f90")
        exe = os.path.join(case_dir, "app")
        with open(f1, "w") as f:
            f.write(
                "module unit_m1\n"
                "implicit none\n"
                "contains\n"
                "integer function get_val()\n"
                "    get_val = 7\n"
                "end function\n"
                "end module\n"
            )
        with open(f2, "w") as f:
            f.write(
                "program main\n"
                "use unit_m1, only: get_val\n"
                "implicit none\n"
                "if (get_val() /= 7) error stop 1\n"
                "print *, 'ok'\n"
                "end program\n"
            )

        env = os.environ.copy()
        env["TMPDIR"] = tmp_root
        res = subprocess.run(
            [lfortran, "--separate-compilation", "--save-temps", f1, f2, "-o", exe],
            cwd=case_dir,
            env=env,
            capture_output=True,
            text=True,
        )
        if res.returncode != 0:
            failures.append(
                f"colliding-basename --separate-compilation failed: {res.stderr}"
            )
            return failures
        kept = None
        for line in res.stderr.splitlines():
            prefix = "lfortran: temporary files kept in "
            if line.startswith(prefix):
                kept = line[len(prefix) :].strip()
        if not kept or not os.path.isdir(kept):
            failures.append(
                f"expected kept temp dir reported on stderr, got: {res.stderr!r}"
            )
            return failures
        try:
            entries = sorted(os.listdir(kept))
            if "unit.o" not in entries or "unit_1.o" not in entries:
                failures.append(
                    f"expected unit.o and unit_1.o in kept temp dir, got: {entries}"
                )
            run_res = run_cmd([exe], case_dir)
            if run_res.returncode != 0 or run_res.stdout.strip() != "ok":
                failures.append(
                    f"colliding-basename executable failed: rc={run_res.returncode} "
                    f"out={run_res.stdout!r} err={run_res.stderr!r}"
                )
        finally:
            shutil.rmtree(kept, ignore_errors=True)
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
    failures += test_monolithic_distinct_bindc_both_link_orders(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_native_c_archive_calls_fortran(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_retained_pdt_module_location_reporting(
        args.lfortran, args.workdir
    )
    failures += test_temp_object_basename_collision_disambiguation(
        args.lfortran, args.workdir
    )

    if failures:
        for failure in failures:
            print("FAIL:", failure, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
