#!/usr/bin/env python3
"""Driver tests for multi-file `-c` compilation and monolithic `.lfortran_asr` objects."""

import argparse
import os
import platform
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
        errors="replace",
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

        for flag, out_name in (("-c", "out.o"), ("-S", "out.s"), ("-E", "out.f90")):
            p = run_cmd(
                [lfortran, "--no-color", flag, "a.f90", "b.f90", "-o", out_name],
                cwd,
            )
            if p.returncode == 0:
                failures.append(f"expected {flag} with multiple files and -o to fail")
            elif "cannot specify -o with -c, -S or -E with multiple files" not in p.stdout:
                failures.append(
                    f"unexpected diagnostic for {flag} with multiple files and -o:\n"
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


def test_monolithic_underscore_external_duplicates(lfortran, workdir):
    failures = []
    sources = {
        "main_ue.f90": "program main_ue\n    call ue_f()\nend program\n",
        "ext1.f90": "subroutine ue_f()\nend subroutine\n",
        "ext2.f90": "subroutine ue_f()\nend subroutine\n",
        "label_f.f90": "subroutine ue_c() bind(c, name='ue_f')\nend subroutine\n",
        "label_f_.f90": "subroutine ue_d() bind(c, name='ue_f_')\nend subroutine\n",
    }
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        for name, text in sources.items():
            with open(os.path.join(cwd, name), "w") as f:
                f.write(text)
        base = [lfortran, "--no-color", "--implicit-interface", "--mangle=underscore-ext"]
        failures += expect_ok(base + ["-c"] + list(sources), cwd, "compile objects")
        if failures:
            return failures
        suffix = ".exe" if os.name == "nt" else ""
        # The external procedure `ue_f` is named `ue_f_`: only the label
        # "ue_f" differs from it.
        for other, is_duplicate in [
            ("ext2.o", True), ("label_f_.o", True), ("label_f.o", False),
        ]:
            exe = os.path.join(cwd, "app_" + other[:-2] + suffix)
            p = run_cmd(base + ["main_ue.o", "ext1.o", other, "-o", exe], cwd)
            if not is_duplicate and p.returncode != 0:
                failures.append(f"linking ue_f with {other} failed:\n{p.stdout}")
            elif is_duplicate and (p.returncode == 0
                    or "duplicate global procedure 'ue_f_'" not in p.stdout):
                failures.append(
                    f"expected a duplicate procedure error for {other}, "
                    f"got rc={p.returncode}:\n{p.stdout}"
                )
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


def test_monolithic_merged_object(lfortran, workdir):
    """`ld -r` puts the ASR of several objects into one section; use all of them."""
    if os.name == "nt":
        return []
    ld = shutil.which("ld")
    ar = shutil.which("ar")
    if not ld or not ar:
        return []
    sources = {
        "merged_one.f90": (
            "module merged_one_mod\n"
            "    implicit none\n"
            "    integer, parameter :: base = 10\n"
            "end module\n"
            "integer function merged_one()\n"
            "    use merged_one_mod, only: base\n"
            "    merged_one = base + 1\n"
            "end function\n"
        ),
        "merged_two.f90": (
            "integer function merged_two()\n"
            "    merged_two = 2\n"
            "end function\n"
        ),
        "merged_three.f90": (
            "integer function merged_three()\n"
            "    merged_three = 3\n"
            "end function\n"
        ),
        "merged_main.f90": (
            "program merged_main\n"
            "    implicit none\n"
            "    interface\n"
            "        integer function merged_one()\n"
            "        end function\n"
            "        integer function merged_two()\n"
            "        end function\n"
            "        integer function merged_three()\n"
            "        end function\n"
            "    end interface\n"
            "    if (merged_one() /= 11) error stop 1\n"
            "    if (merged_two() /= 2) error stop 2\n"
            "    if (merged_three() /= 3) error stop 3\n"
            "end program\n"
        ),
    }
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        for name, text in sources.items():
            with open(os.path.join(cwd, name), "w") as f:
                f.write(text)
        failures += expect_ok(
            [lfortran, "--no-color", "-c", *sources], cwd, "compile the merged objects"
        )
        failures += expect_ok(
            [ld, "-r", "merged_one.o", "merged_two.o", "merged_three.o",
             "-o", "merged.o"],
            cwd, "merge the objects",
        )
        failures += expect_ok(
            [ar, "rc", "libmerged.a", "merged.o"], cwd, "archive the merged object"
        )
        if failures:
            return failures
        for label, inputs in (
            ("object", ["merged.o"]),
            ("archive", ["-L.", "-lmerged"]),
        ):
            exe = os.path.join(cwd, "merged_" + label)
            link_failures = expect_ok(
                [lfortran, "--no-color", "merged_main.o", *inputs, "-o", exe],
                cwd, f"link a merged {label}",
            )
            failures += link_failures
            if not link_failures:
                failures += expect_ok([exe], cwd, f"run a merged {label}")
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
    suffix = ".exe" if os.name == "nt" else ""
    cases = [
        ("same_case", "unit.f90", "unit.f90", "unit.o", "unit_1.o"),
        ("mixed_case", "Unit.f90", "unit.f90", "Unit.o", "unit_1.o"),
    ]
    for label, name1, name2, obj1, obj2 in cases:
        with tempfile.TemporaryDirectory(dir=workdir) as case_dir:
            dir1 = os.path.join(case_dir, "dir1")
            dir2 = os.path.join(case_dir, "dir2")
            tmp_root = os.path.join(case_dir, "tmp")
            os.makedirs(dir1, exist_ok=True)
            os.makedirs(dir2, exist_ok=True)
            os.makedirs(tmp_root, exist_ok=True)

            f1 = os.path.join(dir1, name1)
            f2 = os.path.join(dir2, name2)
            exe = os.path.join(case_dir, f"app{suffix}")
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
            env["TMP"] = tmp_root
            env["TEMP"] = tmp_root
            res = subprocess.run(
                [lfortran, "--separate-compilation", "--save-temps", f1, f2, "-o", exe],
                cwd=case_dir,
                env=env,
                capture_output=True,
                text=True,
            )
            if res.returncode != 0:
                failures.append(
                    f"colliding-basename --separate-compilation ({label}) failed: {res.stderr}"
                )
                continue
            kept = None
            for line in res.stderr.splitlines():
                prefix = "lfortran: temporary files kept in "
                if line.startswith(prefix):
                    kept = line[len(prefix) :].strip()
            if not kept or not os.path.isdir(kept):
                failures.append(
                    f"expected kept temp dir reported on stderr ({label}), got: {res.stderr!r}"
                )
                continue
            try:
                entries = sorted(os.listdir(kept))
                if obj1 not in entries or obj2 not in entries:
                    failures.append(
                        f"expected {obj1} and {obj2} in kept temp dir ({label}), got: {entries}"
                    )
                run_res = run_cmd([exe], case_dir)
                if run_res.returncode != 0 or run_res.stdout.strip() != "ok":
                    failures.append(
                        f"colliding-basename executable ({label}) failed: rc={run_res.returncode} "
                        f"out={run_res.stdout!r} err={run_res.stderr!r}"
                    )
            finally:
                shutil.rmtree(kept, ignore_errors=True)
    return failures


def test_monolithic_cross_dir_user_omp_lib_and_runtime_omp_lib(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        d1 = os.path.join(cwd, "d1")
        d2 = os.path.join(cwd, "d2")
        os.makedirs(d1, exist_ok=True)
        os.makedirs(d2, exist_ok=True)

        with open(os.path.join(d1, "user_omp.f90"), "w") as f:
            f.write(
                "module omp_lib\n"
                "    implicit none\n"
                "    integer :: user_val = 42\n"
                "contains\n"
                "    integer function user_get()\n"
                "        user_get = user_val\n"
                "    end function\n"
                "end module omp_lib\n"
            )
        with open(os.path.join(d1, "user_caller.f90"), "w") as f:
            f.write(
                "subroutine get_user_omp_val(res)\n"
                "    use omp_lib, only: user_val, user_get\n"
                "    implicit none\n"
                "    integer, intent(out) :: res\n"
                "    res = user_get() + (user_val - 42)\n"
                "end subroutine get_user_omp_val\n"
            )
        with open(os.path.join(d2, "rt_const_caller.f90"), "w") as f:
            f.write(
                "subroutine get_rt_const_val(res)\n"
                "    use omp_lib, only: omp_sched_static, omp_sched_dynamic\n"
                "    implicit none\n"
                "    integer, intent(out) :: res\n"
                "    res = omp_sched_static + omp_sched_dynamic\n"
                "end subroutine get_rt_const_val\n"
            )
        with open(os.path.join(cwd, "main_const.f90"), "w") as f:
            f.write(
                "program main_const\n"
                "    implicit none\n"
                "    interface\n"
                "        subroutine get_user_omp_val(res)\n"
                "            integer, intent(out) :: res\n"
                "        end subroutine\n"
                "        subroutine get_rt_const_val(res)\n"
                "            integer, intent(out) :: res\n"
                "        end subroutine\n"
                "    end interface\n"
                "    integer :: u, r\n"
                "    call get_user_omp_val(u)\n"
                "    call get_rt_const_val(r)\n"
                "    if (u /= 42) error stop 1\n"
                "    if (r /= 3) error stop 2\n"
                "    print *, u, r\n"
                "end program main_const\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "user_omp.f90", "-o", "user_omp.o"],
            d1,
            "compile user module omp_lib in d1",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "user_caller.f90", "-o", "user_caller.o"],
            d1,
            "compile user omp_lib caller in d1",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "rt_const_caller.f90", "-o", "rt_const_caller.o"],
            d2,
            "compile runtime omp_lib parameter consumer in d2",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "main_const.f90", "-o", "main_const.o"],
            cwd,
            "compile main_const.f90",
        )

        suffix = ".exe" if os.name == "nt" else ""
        u_omp = os.path.join(d1, "user_omp.o")
        u_call = os.path.join(d1, "user_caller.o")
        rt_call = os.path.join(d2, "rt_const_caller.o")
        m_const = os.path.join(cwd, "main_const.o")

        for extra_flags, tag in [
            (["--verify-all-passes"], "verify"),
            (["--fast"], "fast"),
        ]:
            for order_tag, objs in [
                ("user_first", [u_omp, u_call, rt_call, m_const]),
                ("rt_first", [rt_call, u_omp, u_call, m_const]),
            ]:
                exe = os.path.join(cwd, f"app_const_{tag}_{order_tag}{suffix}")
                link_failures = expect_ok(
                    [lfortran, "--no-color"] + extra_flags + objs + ["-o", exe],
                    cwd,
                    f"link cross-dir user+runtime omp_lib const ({tag}, {order_tag})",
                )
                failures += link_failures
                if not link_failures:
                    p = run_cmd([exe], cwd)
                    if p.returncode != 0 or p.stdout.split() != ["42", "3"]:
                        failures.append(
                            f"cross-dir omp_lib const app ({tag}, {order_tag}) failed: "
                            f"rc={p.returncode} out={p.stdout!r}"
                        )

        if os.name != "nt":
            with open(os.path.join(d2, "omp_caller.f90"), "w") as f:
                f.write(
                    "subroutine get_rt_omp_val(res)\n"
                    "    use omp_lib, only: omp_get_max_threads\n"
                    "    implicit none\n"
                    "    integer, intent(out) :: res\n"
                    "    integer :: i, s, nt\n"
                    "    nt = omp_get_max_threads()\n"
                    "    if (nt < 1) error stop 10\n"
                    "    s = 0\n"
                    "!$omp parallel do reduction(+:s)\n"
                    "    do i = 1, 10\n"
                    "        s = s + i\n"
                    "    end do\n"
                    "!$omp end parallel do\n"
                    "    res = s\n"
                    "end subroutine get_rt_omp_val\n"
                )
            with open(os.path.join(cwd, "main_omp.f90"), "w") as f:
                f.write(
                    "program main_omp\n"
                    "    implicit none\n"
                    "    interface\n"
                    "        subroutine get_user_omp_val(res)\n"
                    "            integer, intent(out) :: res\n"
                    "        end subroutine\n"
                    "        subroutine get_rt_omp_val(res)\n"
                    "            integer, intent(out) :: res\n"
                    "        end subroutine\n"
                    "    end interface\n"
                    "    integer :: u, r\n"
                    "    call get_user_omp_val(u)\n"
                    "    call get_rt_omp_val(r)\n"
                    "    if (u /= 42) error stop 1\n"
                    "    if (r /= 55) error stop 2\n"
                    "    print *, u, r\n"
                    "end program main_omp\n"
                )
            failures += expect_ok(
                [lfortran, "--no-color", "--openmp", "-c", "omp_caller.f90", "-o", "omp_caller.o"],
                d2,
                "compile --openmp runtime omp_lib caller in d2",
            )
            failures += expect_ok(
                [lfortran, "--no-color", "--openmp", "-c", "main_omp.f90", "-o", "main_omp.o"],
                cwd,
                "compile main_omp.f90",
            )
            omp_call = os.path.join(d2, "omp_caller.o")
            m_omp = os.path.join(cwd, "main_omp.o")
            for extra_flags, tag in [
                (["--openmp", "--verify-all-passes"], "verify"),
                (["--openmp", "--fast"], "fast"),
            ]:
                for order_tag, objs in [
                    ("user_first", [u_omp, u_call, omp_call, m_omp]),
                    ("rt_first", [omp_call, u_omp, u_call, m_omp]),
                ]:
                    exe = os.path.join(cwd, f"app_omp_{tag}_{order_tag}")
                    link_failures = expect_ok(
                        [lfortran, "--no-color"] + extra_flags + objs + ["-o", exe],
                        cwd,
                        f"link cross-dir user+runtime --openmp omp_lib ({tag}, {order_tag})",
                    )
                    failures += link_failures
                    if not link_failures:
                        p = run_cmd([exe], cwd)
                        if p.returncode != 0 or p.stdout.split() != ["42", "55"]:
                            failures.append(
                                f"cross-dir --openmp omp_lib app ({tag}, {order_tag}) failed: "
                                f"rc={p.returncode} out={p.stdout!r}"
                            )
    return failures


def test_monolithic_incompatible_user_modules_clean_diagnostic(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        d1 = os.path.join(cwd, "d1")
        d2 = os.path.join(cwd, "d2")
        os.makedirs(d1, exist_ok=True)
        os.makedirs(d2, exist_ok=True)

        with open(os.path.join(d1, "m.f90"), "w") as f:
            f.write(
                "module m\n"
                "    implicit none\n"
                "    integer, parameter :: a = 1\n"
                "end module m\n"
            )
        with open(os.path.join(d2, "m.f90"), "w") as f:
            f.write(
                "module m\n"
                "    implicit none\n"
                "    integer, parameter :: b = 2\n"
                "end module m\n"
            )
        with open(os.path.join(d2, "p.f90"), "w") as f:
            f.write(
                "program p\n"
                "    use m, only: b\n"
                "    implicit none\n"
                "    print *, b\n"
                "end program p\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "m.f90", "-o", "m.o"],
            d1,
            "compile d1/m.f90",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "m.f90", "-o", "m.o"],
            d2,
            "compile d2/m.f90",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "p.f90", "-o", "p.o"],
            d2,
            "compile d2/p.f90 against d2/m.mod",
        )

        exe = os.path.join(cwd, "app.exe" if os.name == "nt" else "app")
        p = run_cmd(
            [lfortran, "--no-color", os.path.join(d1, "m.o"), os.path.join(d2, "p.o"), "-o", exe],
            cwd,
        )
        if p.returncode == 0:
            failures.append("expected incompatible user module link to fail")
        else:
            if "error:" not in p.stdout or "not found in the module 'm'" not in p.stdout:
                failures.append(
                    "expected clean error diagnostic for unresolved symbol in module 'm', got:\n"
                    + p.stdout
                )
            for forbidden in ("Internal Compiler Error", "Traceback", "LCompilersException", "ExternalSymbol"):
                if forbidden in p.stdout:
                    failures.append(
                        f"unexpected internal diagnostic token {forbidden!r} in output:\n"
                        + p.stdout
                    )
    return failures


def test_user_omp_lib_c_backend(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "user_omp_c.f90")
        with open(src, "w") as f:
            f.write(
                "module omp_lib\n"
                "    implicit none\n"
                "    integer :: user_val = 42\n"
                "contains\n"
                "    integer function my_extra()\n"
                "        my_extra = user_val\n"
                "    end function my_extra\n"
                "end module omp_lib\n"
                "\n"
                "program user_omp_c\n"
                "    use omp_lib, only: my_extra\n"
                "    implicit none\n"
                "    if (my_extra() /= 42) error stop\n"
                "    print *, my_extra()\n"
                "end program user_omp_c\n"
            )

        p_show = run_cmd([lfortran, "--no-color", "--show-c", src], cwd)
        if p_show.returncode != 0:
            failures.append(f"--show-c on user module omp_lib failed:\n{p_show.stdout}")
        else:
            if "#include <omp.h>" in p_show.stdout:
                failures.append(
                    "non-intrinsic user module omp_lib must not emit #include <omp.h>:\n"
                    + p_show.stdout
                )
            if "my_extra" not in p_show.stdout:
                failures.append(
                    "non-intrinsic user module omp_lib procedure missing from --show-c:\n"
                    + p_show.stdout
                )

        if os.name != "nt":
            exe = os.path.join(cwd, "app_c")
            c_failures = expect_ok(
                [lfortran, "--no-color", "--backend=c", src, "-o", exe],
                cwd,
                "compile user module omp_lib with --backend=c",
            )
            failures += c_failures
            if not c_failures:
                p_run = run_cmd([exe], cwd)
                if p_run.returncode != 0 or p_run.stdout.strip() != "42":
                    failures.append(
                        f"user module omp_lib --backend=c executable failed: "
                        f"rc={p_run.returncode} out={p_run.stdout!r}"
                    )
    return failures


def test_monolithic_bindc_duplicate_diagnostics(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        # (a) 3-way same-Fortran-name bind(c) collision where the first
        # occurrence is relocated and the third collides on its binding label.
        with open(os.path.join(cwd, "s1.f90"), "w") as f:
            f.write(
                "subroutine s(x) bind(c, name='c1')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 1\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "s2.f90"), "w") as f:
            f.write(
                "subroutine s(x) bind(c, name='c2')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 2\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "s3.f90"), "w") as f:
            f.write(
                "subroutine s(x) bind(c, name='c1')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 3\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "main_dup.f90"), "w") as f:
            f.write(
                "program main_dup\n"
                "    print *, 'ok'\n"
                "end program\n"
            )
        # (b) Cross-Fortran-name bind(c) collision.
        with open(os.path.join(cwd, "a_dup.f90"), "w") as f:
            f.write(
                "subroutine a_dup(x) bind(c, name='dup_c')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 10\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "b_dup.f90"), "w") as f:
            f.write(
                "subroutine b_dup(x) bind(c, name='dup_c')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 20\n"
                "end subroutine\n"
            )
        # (c)-(e) Module bind(c) var/proc collisions and global vs module collision.
        with open(os.path.join(cwd, "m1.f90"), "w") as f:
            f.write(
                "module m_bc1\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), bind(c, name='shared_var') :: x = 1\n"
                "contains\n"
                "    subroutine m1_sub() bind(c, name='shared_proc')\n"
                "    end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "m2.f90"), "w") as f:
            f.write(
                "module m_bc2\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), bind(c, name='shared_var') :: y = 2\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "m3.f90"), "w") as f:
            f.write(
                "module m_bc3\n"
                "    use iso_c_binding, only: c_int\n"
                "contains\n"
                "    subroutine m3_sub() bind(c, name='shared_proc')\n"
                "    end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "g_shared.f90"), "w") as f:
            f.write(
                "subroutine g_shared() bind(c, name='shared_proc')\n"
                "end subroutine\n"
            )

        failures += expect_ok(
            [
                lfortran, "--no-color", "-c",
                "s1.f90", "s2.f90", "s3.f90", "main_dup.f90",
                "a_dup.f90", "b_dup.f90",
                "m1.f90", "m2.f90", "m3.f90", "g_shared.f90",
            ],
            cwd,
            "compile bind(c) collision test objects",
        )

        suffix = ".exe" if os.name == "nt" else ""
        for label, objs, expected_msg in [
            ("3way_s1_s2_s3", ["s1.o", "s2.o", "s3.o", "main_dup.o"], "duplicate global procedure 'c1'"),
            ("3way_s2_s1_s3", ["s2.o", "s1.o", "s3.o", "main_dup.o"], "duplicate global procedure 'c1'"),
            ("cross_name_ab", ["a_dup.o", "b_dup.o", "main_dup.o"], "duplicate global procedure 'dup_c'"),
            ("cross_name_ba", ["b_dup.o", "a_dup.o", "main_dup.o"], "duplicate global procedure 'dup_c'"),
            ("mod_var_dup", ["m1.o", "m2.o", "main_dup.o"], "duplicate bind(c) symbol 'shared_var'"),
            ("mod_proc_dup", ["m1.o", "m3.o", "main_dup.o"], "duplicate bind(c) symbol 'shared_proc'"),
            ("global_vs_mod_gm", ["g_shared.o", "m1.o", "main_dup.o"], "duplicate bind(c) symbol 'shared_proc'"),
            ("global_vs_mod_mg", ["m1.o", "g_shared.o", "main_dup.o"], "duplicate bind(c) symbol 'shared_proc'"),
        ]:
            exe = os.path.join(cwd, f"app_{label}{suffix}")
            p = run_cmd([lfortran, "--no-color"] + objs + ["-o", exe], cwd)
            if p.returncode == 0:
                failures.append(f"expected bind(c) collision ({label}) to fail link")
            elif expected_msg not in p.stdout:
                failures.append(
                    f"expected {expected_msg!r} for {label}, got:\n{p.stdout}"
                )

        # (f) Non-duplicate bind(c) declarations/tentatives/empty names must succeed.
        with open(os.path.join(cwd, "iface_m1.f90"), "w") as f:
            f.write(
                "module iface_m1\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), bind(c, name='c_tentative') :: v1\n"
                "    integer(c_int), bind(c, name='') :: empty_v1 = 5\n"
                "    interface\n"
                "        subroutine c_ext_fn(x) bind(c, name='c_ext_fn')\n"
                "            import :: c_int\n"
                "            integer(c_int), intent(out) :: x\n"
                "        end subroutine\n"
                "    end interface\n"
                "contains\n"
                "    subroutine empty_s1(x) bind(c, name='')\n"
                "        integer(c_int), intent(out) :: x\n"
                "        x = empty_v1\n"
                "    end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "iface_m2.f90"), "w") as f:
            f.write(
                "module iface_m2\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), bind(c, name='c_tentative') :: v2\n"
                "    integer(c_int), bind(c, name='') :: empty_v2 = 7\n"
                "    interface\n"
                "        subroutine c_ext_fn(x) bind(c, name='c_ext_fn')\n"
                "            import :: c_int\n"
                "            integer(c_int), intent(out) :: x\n"
                "        end subroutine\n"
                "    end interface\n"
                "contains\n"
                "    subroutine empty_s2(x) bind(c, name='')\n"
                "        integer(c_int), intent(out) :: x\n"
                "        x = empty_v2\n"
                "    end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "c_ext_impl.f90"), "w") as f:
            f.write(
                "subroutine c_ext_impl(x) bind(c, name='c_ext_fn')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 30\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "main_nondup.f90"), "w") as f:
            f.write(
                "program main_nondup\n"
                "    use iso_c_binding, only: c_int\n"
                "    use iface_m1, only: v1, empty_s1, c_ext_fn\n"
                "    use iface_m2, only: v2, empty_s2\n"
                "    implicit none\n"
                "    integer(c_int) :: a, b, c\n"
                "    v1 = 11\n"
                "    call empty_s1(a)\n"
                "    call empty_s2(b)\n"
                "    call c_ext_fn(c)\n"
                "    if (v2 /= 11 .or. a /= 5 .or. b /= 7 .or. c /= 30) error stop 1\n"
                "    print *, a + b + c\n"
                "end program\n"
            )
        failures += expect_ok(
            [
                lfortran, "--no-color", "-c",
                "iface_m1.f90", "iface_m2.f90", "c_ext_impl.f90", "main_nondup.f90",
            ],
            cwd,
            "compile non-duplicate bind(c) interface/tentative/empty-name objects",
        )
        exe_nd = os.path.join(cwd, f"app_nondup{suffix}")
        nd_failures = expect_ok(
            [
                lfortran, "--no-color", "--verify-all-passes",
                "iface_m1.o", "iface_m2.o", "c_ext_impl.o", "main_nondup.o",
                "-o", exe_nd,
            ],
            cwd,
            "link non-duplicate bind(c) interface/tentative/empty-name objects",
        )
        failures += nd_failures
        if not nd_failures:
            p = run_cmd([exe_nd], cwd)
            if p.returncode != 0 or p.stdout.strip() != "42":
                failures.append(
                    f"non-duplicate bind(c) app failed: rc={p.returncode} out={p.stdout!r}"
                )
    return failures


def test_monolithic_three_way_distinct_bindc_and_interface_orders(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "s_src.f90"), "w") as f:
            f.write(
                "subroutine s(x)\n"
                "    integer, intent(out) :: x\n"
                "    x = 10\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "s_c1.f90"), "w") as f:
            f.write(
                "subroutine s(x) bind(c, name='c1')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 20\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "s_c2.f90"), "w") as f:
            f.write(
                "subroutine s(x) bind(c, name='c2')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 30\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "s_c3.f90"), "w") as f:
            f.write(
                "subroutine s(x) bind(c, name='c3')\n"
                "    use iso_c_binding, only: c_int\n"
                "    integer(c_int), intent(out) :: x\n"
                "    x = 40\n"
                "end subroutine\n"
            )
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write(
                "program main\n"
                "    use iso_c_binding, only: c_int\n"
                "    implicit none\n"
                "    interface\n"
                "        subroutine s(x)\n"
                "            integer, intent(out) :: x\n"
                "        end subroutine\n"
                "        subroutine call_c1(x) bind(c, name='c1')\n"
                "            import :: c_int\n"
                "            integer(c_int), intent(out) :: x\n"
                "        end subroutine\n"
                "        subroutine call_c2(x) bind(c, name='c2')\n"
                "            import :: c_int\n"
                "            integer(c_int), intent(out) :: x\n"
                "        end subroutine\n"
                "        subroutine call_c3(x) bind(c, name='c3')\n"
                "            import :: c_int\n"
                "            integer(c_int), intent(out) :: x\n"
                "        end subroutine\n"
                "    end interface\n"
                "    integer :: x0\n"
                "    integer(c_int) :: x1, x2, x3\n"
                "    call s(x0)\n"
                "    call call_c1(x1)\n"
                "    call call_c2(x2)\n"
                "    call call_c3(x3)\n"
                "    if (x0 /= 10 .or. x1 /= 20 .or. x2 /= 30 .or. x3 /= 40) error stop 1\n"
                "    print *, x0 + x1 + x2 + x3\n"
                "end program\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "s_src.f90", "s_c1.f90", "s_c2.f90", "s_c3.f90", "main.f90"],
            cwd,
            "compile 3-way distinct bind(c) + Source ABI s",
        )
        suffix = ".exe" if os.name == "nt" else ""
        for extra_flags, mode in [
            (["--verify-all-passes"], "verify"),
            (["--fast"], "fast"),
        ]:
            for label, objs in [
                ("bindc_first", ["s_c1.o", "s_c2.o", "s_c3.o", "s_src.o", "main.o"]),
                ("src_first", ["s_src.o", "s_c1.o", "s_c2.o", "s_c3.o", "main.o"]),
                ("main_first", ["main.o", "s_c2.o", "s_src.o", "s_c3.o", "s_c1.o"]),
            ]:
                exe = os.path.join(cwd, f"app_{mode}_{label}{suffix}")
                link_failures = expect_ok(
                    [lfortran, "--no-color"] + extra_flags + objs + ["-o", exe],
                    cwd,
                    f"link 3-way distinct bind(c) ({mode}, {label})",
                )
                failures += link_failures
                if not link_failures:
                    p = run_cmd([exe], cwd)
                    if p.returncode != 0 or p.stdout.strip() != "100":
                        failures.append(
                            f"3-way distinct bind(c) app ({mode}, {label}) failed: "
                            f"rc={p.returncode} out={p.stdout!r}"
                        )
    return failures


def test_monolithic_submodule_compiled_after_program_and_archive(lfortran, workdir):
    # Regression test for #14167:
    # Compiling m.f90, then p.f90 (before any .smod exists), then s.f90 and
    # child submodule s2.f90, then linking direct .o files and a .a archive,
    # plus incremental recompilation of a submodule without recompiling p.f90.
    failures = []
    suffix = ".exe" if os.name == "nt" else ""
    ar = None if os.name == "nt" else shutil.which("ar")

    for mode_flags, mode_tag in [([], "default"), (["--fast"], "fast")]:
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            with open(os.path.join(cwd, "m.f90"), "w") as f:
                f.write(
                    "module m_14167\n"
                    "    implicit none\n"
                    "    interface\n"
                    "        module subroutine f(x)\n"
                    "            integer, intent(out) :: x\n"
                    "        end subroutine\n"
                    "    end interface\n"
                    "end module\n"
                )
            with open(os.path.join(cwd, "p.f90"), "w") as f:
                f.write(
                    "program p_14167\n"
                    "    use m_14167, only: f\n"
                    "    implicit none\n"
                    "    integer :: x\n"
                    "    call f(x)\n"
                    "    print '(I0)', x\n"
                    "end program\n"
                )
            with open(os.path.join(cwd, "s.f90"), "w") as f:
                f.write(
                    "submodule (m_14167) s\n"
                    "    implicit none\n"
                    "    interface\n"
                    "        module subroutine g(y)\n"
                    "            integer, intent(out) :: y\n"
                    "        end subroutine\n"
                    "    end interface\n"
                    "contains\n"
                    "    module procedure f\n"
                    "        call g(x)\n"
                    "        x = x + 2\n"
                    "    end procedure\n"
                    "end submodule\n"
                )
            with open(os.path.join(cwd, "s2.f90"), "w") as f:
                f.write(
                    "submodule (m_14167:s) s2\n"
                    "    implicit none\n"
                    "contains\n"
                    "    module procedure g\n"
                    "        y = 40\n"
                    "    end procedure\n"
                    "end submodule\n"
                )

            # Compile m.f90, then p.f90 BEFORE any submodule is compiled.
            failures += expect_ok(
                [lfortran, "--no-color"] + mode_flags + ["-c", "m.f90"],
                cwd,
                f"#14167 compile m.f90 ({mode_tag})",
            )
            failures += expect_ok(
                [lfortran, "--no-color"] + mode_flags + ["-c", "p.f90"],
                cwd,
                f"#14167 compile p.f90 before submodules ({mode_tag})",
            )
            if os.path.exists(os.path.join(cwd, "m_14167@s.smod")):
                failures.append(
                    f"#14167 ({mode_tag}): unexpected m_14167@s.smod before compiling s.f90"
                )

            # Now compile the submodule and nested child submodule.
            failures += expect_ok(
                [lfortran, "--no-color"] + mode_flags + ["-c", "s.f90"],
                cwd,
                f"#14167 compile s.f90 ({mode_tag})",
            )
            failures += expect_ok(
                [lfortran, "--no-color"] + mode_flags + ["-c", "s2.f90"],
                cwd,
                f"#14167 compile s2.f90 ({mode_tag})",
            )

            # Link direct .o files.
            exe_o = os.path.join(cwd, f"app_o_{mode_tag}{suffix}")
            link_failures = expect_ok(
                [lfortran, "--no-color"]
                + mode_flags
                + ["m.o", "p.o", "s.o", "s2.o", "-o", exe_o],
                cwd,
                f"#14167 link m.o p.o s.o s2.o ({mode_tag})",
            )
            failures += link_failures
            if not link_failures:
                p = run_cmd([exe_o], cwd)
                if p.returncode != 0 or p.stdout.strip() != "42":
                    failures.append(
                        f"#14167 direct .o run ({mode_tag}) failed: "
                        f"rc={p.returncode} out={p.stdout!r}"
                    )

            # Link via static archive libms.a containing m.o, s.o, s2.o.
            if ar:
                ar_failures = expect_ok(
                    [ar, "rcs", "libms.a", "m.o", "s.o", "s2.o"],
                    cwd,
                    f"#14167 archive libms.a ({mode_tag})",
                )
                failures += ar_failures
                if not ar_failures:
                    exe_a = os.path.join(cwd, f"app_a_{mode_tag}{suffix}")
                    link_a_failures = expect_ok(
                        [lfortran, "--no-color"]
                        + mode_flags
                        + ["p.o", "libms.a", "-o", exe_a],
                        cwd,
                        f"#14167 link p.o libms.a ({mode_tag})",
                    )
                    failures += link_a_failures
                    if not link_a_failures:
                        p = run_cmd([exe_a], cwd)
                        if p.returncode != 0 or p.stdout.strip() != "42":
                            failures.append(
                                f"#14167 archive run ({mode_tag}) failed: "
                                f"rc={p.returncode} out={p.stdout!r}"
                            )

            # Incremental rebuild: modify only s2.f90 and relink without
            # recompiling p.f90, m.f90, or s.f90.
            with open(os.path.join(cwd, "s2.f90"), "w") as f:
                f.write(
                    "submodule (m_14167:s) s2\n"
                    "    implicit none\n"
                    "contains\n"
                    "    module procedure g\n"
                    "        y = 97\n"
                    "    end procedure\n"
                    "end submodule\n"
                )
            incr_compile = expect_ok(
                [lfortran, "--no-color"] + mode_flags + ["-c", "s2.f90"],
                cwd,
                f"#14167 incremental recompile s2.f90 ({mode_tag})",
            )
            failures += incr_compile
            if not incr_compile:
                exe_incr = os.path.join(cwd, f"app_incr_{mode_tag}{suffix}")
                incr_link = expect_ok(
                    [lfortran, "--no-color"]
                    + mode_flags
                    + ["m.o", "p.o", "s.o", "s2.o", "-o", exe_incr],
                    cwd,
                    f"#14167 incremental relink ({mode_tag})",
                )
                failures += incr_link
                if not incr_link:
                    p = run_cmd([exe_incr], cwd)
                    if p.returncode != 0 or p.stdout.strip() != "99":
                        failures.append(
                            f"#14167 incremental rebuild run ({mode_tag}) failed: "
                            f"rc={p.returncode} out={p.stdout!r}"
                        )
    return failures


def test_monolithic_external_proc_uses_module_unreferenced_by_main(lfortran, workdir):
    # Regression test for #17288:
    # An external subroutine compiled with --implicit-interface references both
    # a module variable and a module procedure, while the main program does not
    # USE that module. Verify both same-file (module + external sub) and
    # separate-file layouts in single-invocation and -c + link builds.
    failures = []
    suffix = ".exe" if os.name == "nt" else ""

    for mode_flags, mode_tag in [([], "default"), (["--fast"], "fast")]:
        for layout in ("same_file", "separate_files"):
            with tempfile.TemporaryDirectory(dir=workdir) as cwd:
                if layout == "same_file":
                    with open(os.path.join(cwd, "lib.f90"), "w") as f:
                        f.write(
                            "module sizes_17288\n"
                            "    implicit none\n"
                            "    integer :: n = 3\n"
                            "contains\n"
                            "    subroutine bump(k)\n"
                            "        integer, intent(inout) :: k\n"
                            "        k = k + 39\n"
                            "    end subroutine\n"
                            "end module\n"
                            "\n"
                            "subroutine show_17288()\n"
                            "    use sizes_17288, only: n, bump\n"
                            "    implicit none\n"
                            "    integer :: val\n"
                            "    val = n\n"
                            "    call bump(val)\n"
                            "    print '(I0)', val\n"
                            "end subroutine\n"
                        )
                    srcs = ["lib.f90", "main.f90"]
                    objs = ["lib.o", "main.o"]
                else:
                    with open(os.path.join(cwd, "sizes.f90"), "w") as f:
                        f.write(
                            "module sizes_17288\n"
                            "    implicit none\n"
                            "    integer :: n = 3\n"
                            "contains\n"
                            "    subroutine bump(k)\n"
                            "        integer, intent(inout) :: k\n"
                            "        k = k + 39\n"
                            "    end subroutine\n"
                            "end module\n"
                        )
                    with open(os.path.join(cwd, "show.f90"), "w") as f:
                        f.write(
                            "subroutine show_17288()\n"
                            "    use sizes_17288, only: n, bump\n"
                            "    implicit none\n"
                            "    integer :: val\n"
                            "    val = n\n"
                            "    call bump(val)\n"
                            "    print '(I0)', val\n"
                            "end subroutine\n"
                        )
                    srcs = ["sizes.f90", "show.f90", "main.f90"]
                    objs = ["sizes.o", "show.o", "main.o"]

                with open(os.path.join(cwd, "main.f90"), "w") as f:
                    f.write(
                        "program main_17288\n"
                        "    implicit none\n"
                        "    call show_17288()\n"
                        "end program\n"
                    )

                # (a) Single-invocation build
                exe_single = os.path.join(
                    cwd, f"app_single_{layout}_{mode_tag}{suffix}"
                )
                single_fail = expect_ok(
                    [lfortran, "--no-color", "--implicit-interface"]
                    + mode_flags
                    + srcs
                    + ["-o", exe_single],
                    cwd,
                    f"#17288 single-invocation ({layout}, {mode_tag})",
                )
                failures += single_fail
                if not single_fail:
                    p = run_cmd([exe_single], cwd)
                    if p.returncode != 0 or p.stdout.strip() != "42":
                        failures.append(
                            f"#17288 single-invocation run ({layout}, {mode_tag}) failed: "
                            f"rc={p.returncode} out={p.stdout!r}"
                        )

                # (b) Separate -c + link build
                c_fail = []
                for src in srcs:
                    c_fail += expect_ok(
                        [lfortran, "--no-color", "--implicit-interface"]
                        + mode_flags
                        + ["-c", src],
                        cwd,
                        f"#17288 -c {src} ({layout}, {mode_tag})",
                    )
                failures += c_fail
                if not c_fail:
                    exe_link = os.path.join(
                        cwd, f"app_link_{layout}_{mode_tag}{suffix}"
                    )
                    link_fail = expect_ok(
                        [lfortran, "--no-color"] + mode_flags + objs + ["-o", exe_link],
                        cwd,
                        f"#17288 link ({layout}, {mode_tag})",
                    )
                    failures += link_fail
                    if not link_fail:
                        p = run_cmd([exe_link], cwd)
                        if p.returncode != 0 or p.stdout.strip() != "42":
                            failures.append(
                                f"#17288 -c + link run ({layout}, {mode_tag}) failed: "
                                f"rc={p.returncode} out={p.stdout!r}"
                            )
    return failures


def test_multi_file_show_gpu_kernel(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write(
                "module ma\n"
                "implicit none\n"
                "contains\n"
                "subroutine scale_a(n, x)\n"
                "integer, intent(in) :: n\n"
                "real, intent(inout) :: x(n)\n"
                "integer :: i\n"
                "do concurrent (i = 1:n)\n"
                "    x(i) = 2*x(i)\n"
                "end do\n"
                "end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "b.f90"), "w") as f:
            f.write(
                "module mb\n"
                "implicit none\n"
                "contains\n"
                "subroutine shift_b(n, x)\n"
                "integer, intent(in) :: n\n"
                "real, intent(inout) :: x(n)\n"
                "integer :: i\n"
                "do concurrent (i = 1:n)\n"
                "    x(i) = x(i) + 1\n"
                "end do\n"
                "end subroutine\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "use_ma.f90"), "w") as f:
            f.write(
                "program use_ma\n"
                "use ma, only: scale_a\n"
                "implicit none\n"
                "real :: x(16)\n"
                "integer :: i\n"
                "do concurrent (i = 1:16)\n"
                "    x(i) = real(i)\n"
                "end do\n"
                "call scale_a(16, x)\n"
                "end program\n"
            )

        for label, files in [("a_then_b", ["a.f90", "b.f90"]), ("b_then_a", ["b.f90", "a.f90"])]:
            p = run_cmd(
                [lfortran, "--no-color", "--gpu=cuda", "--show-gpu-kernel"] + files,
                cwd,
            )
            if p.returncode != 0:
                failures.append(f"--gpu=cuda --show-gpu-kernel ({label}) failed: {p.stdout}")
            else:
                if "scale_a" not in p.stdout or "shift_b" not in p.stdout:
                    failures.append(
                        f"--gpu=cuda --show-gpu-kernel ({label}) missing a kernel:\n{p.stdout}"
                    )

        # Deprecated quiet alias --show-gpu-kernel-source works identically
        p_alias = run_cmd(
            [lfortran, "--no-color", "--gpu=cuda", "--show-gpu-kernel-source", "a.f90", "b.f90"],
            cwd,
        )
        if p_alias.returncode != 0:
            failures.append(f"--gpu=cuda --show-gpu-kernel-source alias failed: {p_alias.stdout}")
        elif "scale_a" not in p_alias.stdout or "shift_b" not in p_alias.stdout:
            failures.append(
                f"--gpu=cuda --show-gpu-kernel-source alias missing a kernel:\n{p_alias.stdout}"
            )

        p_metal = run_cmd(
            [lfortran, "--no-color", "--gpu=metal", "--show-gpu-kernel", "a.f90", "b.f90"],
            cwd,
        )
        if p_metal.returncode != 0:
            failures.append(f"--gpu=metal --show-gpu-kernel failed: {p_metal.stdout}")
        elif "scale_a" not in p_metal.stdout or "shift_b" not in p_metal.stdout:
            failures.append(
                f"--gpu=metal --show-gpu-kernel missing a kernel:\n{p_metal.stdout}"
            )

        p_use = run_cmd(
            [lfortran, "--no-color", "--gpu=cuda", "--show-gpu-kernel", "use_ma.f90", "a.f90"],
            cwd,
        )
        if p_use.returncode != 0:
            failures.append(
                f"--gpu=cuda --show-gpu-kernel with cross-file USE failed: {p_use.stdout}"
            )
        elif "scale_a" not in p_use.stdout or "use_ma" not in p_use.stdout:
            failures.append(
                f"--gpu=cuda --show-gpu-kernel with cross-file USE missing kernels:\n{p_use.stdout}"
            )
        if os.path.exists(os.path.join(cwd, "ma.mod")):
            failures.append("--show-gpu-kernel should not write ma.mod to disk")

        # Monolithic `.o` files passed to --show-gpu-kernel
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "a.f90", "b.f90"],
            cwd,
            "compile monolithic objects for --show-gpu-kernel",
        )
        p_obj = run_cmd(
            [lfortran, "--no-color", "--gpu=cuda", "--show-gpu-kernel", "a.o", "b.o"],
            cwd,
        )
        if p_obj.returncode != 0:
            failures.append(
                f"--gpu=cuda --show-gpu-kernel on .o files failed: {p_obj.stdout}"
            )
        elif "scale_a" not in p_obj.stdout or "shift_b" not in p_obj.stdout:
            failures.append(
                f"--gpu=cuda --show-gpu-kernel on .o files missing kernels:\n{p_obj.stdout}"
            )
    return failures


def test_multi_file_show_llvm_and_cross_file_use(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write(
                "module ma\n"
                "implicit none\n"
                "contains\n"
                "integer function fn_a(x)\n"
                "integer, intent(in) :: x\n"
                "fn_a = x + 1\n"
                "end function\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "b.f90"), "w") as f:
            f.write(
                "module mb\n"
                "implicit none\n"
                "contains\n"
                "integer function fn_b(x)\n"
                "integer, intent(in) :: x\n"
                "fn_b = x + 2\n"
                "end function\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "use_a.f90"), "w") as f:
            f.write(
                "program use_a\n"
                "use ma, only: fn_a\n"
                "implicit none\n"
                "print *, fn_a(41)\n"
                "end program\n"
            )

        p_llvm = run_cmd([lfortran, "--no-color", "--show-llvm", "a.f90", "b.f90"], cwd)
        if p_llvm.returncode != 0:
            failures.append(f"--show-llvm a.f90 b.f90 failed: {p_llvm.stdout}")
        elif "__module_2_ma_fn_a" not in p_llvm.stdout or "__module_2_mb_fn_b" not in p_llvm.stdout:
            failures.append(f"--show-llvm a.f90 b.f90 missing function:\n{p_llvm.stdout}")

        # Consumer listed BEFORE provider, with no ma.mod on disk
        p_rev = run_cmd([lfortran, "--no-color", "--show-llvm", "use_a.f90", "a.f90"], cwd)
        if p_rev.returncode != 0:
            failures.append(f"--show-llvm use_a.f90 a.f90 failed: {p_rev.stdout}")
        elif "__module_2_ma_fn_a" not in p_rev.stdout or "define i32 @main(" not in p_rev.stdout:
            failures.append(f"--show-llvm use_a.f90 a.f90 missing main or fn_a:\n{p_rev.stdout}")
        if os.path.exists(os.path.join(cwd, "ma.mod")):
            failures.append("--show-llvm should not write ma.mod to disk")

        # --show-asm across multiple files
        p_asm = run_cmd([lfortran, "--no-color", "--show-asm", "a.f90", "b.f90"], cwd)
        if p_asm.returncode != 0:
            failures.append(f"--show-asm a.f90 b.f90 failed: {p_asm.stdout}")
        elif "__module_2_ma_fn_a" not in p_asm.stdout or "__module_2_mb_fn_b" not in p_asm.stdout:
            failures.append(f"--show-asm a.f90 b.f90 missing symbol:\n{p_asm.stdout}")

        # --separate-compilation --show-llvm emits both files sequentially
        p_sep = run_cmd(
            [lfortran, "--no-color", "--separate-compilation", "--show-llvm", "a.f90", "b.f90"],
            cwd,
        )
        if p_sep.returncode != 0:
            failures.append(f"--separate-compilation --show-llvm failed: {p_sep.stdout}")
        elif "__module_2_ma_fn_a" not in p_sep.stdout or "__module_2_mb_fn_b" not in p_sep.stdout:
            failures.append(
                f"--separate-compilation --show-llvm missing function:\n{p_sep.stdout}"
            )

        # Monolithic `.o` files passed to --show-llvm and --show-asr
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "a.f90", "b.f90"],
            cwd,
            "compile monolithic objects for --show-llvm",
        )
        p_obj_llvm = run_cmd([lfortran, "--no-color", "--show-llvm", "a.o", "b.o"], cwd)
        if p_obj_llvm.returncode != 0:
            failures.append(f"--show-llvm a.o b.o failed: {p_obj_llvm.stdout}")
        elif "__module_2_ma_fn_a" not in p_obj_llvm.stdout or "__module_2_mb_fn_b" not in p_obj_llvm.stdout:
            failures.append(f"--show-llvm a.o b.o missing function:\n{p_obj_llvm.stdout}")
    return failures


def test_multi_file_show_asr_and_backends(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write(
                "module ma\n"
                "implicit none\n"
                "contains\n"
                "integer function add_a(x)\n"
                "integer, intent(in) :: x\n"
                "add_a = x + 1\n"
                "end function\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "b.f90"), "w") as f:
            f.write(
                "module mb\n"
                "implicit none\n"
                "contains\n"
                "integer function sub_b(x)\n"
                "integer, intent(in) :: x\n"
                "sub_b = x - 1\n"
                "end function\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "use_a.f90"), "w") as f:
            f.write(
                "program main_use\n"
                "use ma, only: add_a\n"
                "use mb, only: sub_b\n"
                "implicit none\n"
                "print *, add_a(10) + sub_b(20)\n"
                "end program\n"
            )

        for flag in ("--show-asr", "--show-c", "--show-cpp", "--show-fortran", "--show-wat"):
            p = run_cmd([lfortran, "--no-color", flag, "use_a.f90", "a.f90", "b.f90"], cwd)
            if p.returncode != 0:
                failures.append(f"{flag} use_a.f90 a.f90 b.f90 failed: {p.stdout}")
            elif "add_a" not in p.stdout or "sub_b" not in p.stdout:
                failures.append(f"{flag} use_a.f90 a.f90 b.f90 missing symbol:\n{p.stdout}")

        for flag in ("--show-asr", "--show-c", "--show-fortran"):
            p = run_cmd([lfortran, "--no-color", flag, "a.f90", "b.f90"], cwd)
            if p.returncode != 0:
                failures.append(f"{flag} a.f90 b.f90 failed: {p.stdout}")
            elif "add_a" not in p.stdout or "sub_b" not in p.stdout:
                failures.append(f"{flag} a.f90 b.f90 missing symbol:\n{p.stdout}")

        failures += expect_ok(
            [lfortran, "--no-color", "--semantics-only", "use_a.f90", "a.f90", "b.f90"],
            cwd,
            "--semantics-only with reverse-order cross-file USE",
        )

        # -S with multiple files emits one .s file per input
        s_dir = os.path.join(cwd, "asm_files")
        os.makedirs(s_dir, exist_ok=True)
        failures += expect_ok(
            [lfortran, "--no-color", "-S", os.path.join(cwd, "a.f90"), os.path.join(cwd, "b.f90")],
            s_dir,
            "multi-file -S emits assembly for each input",
        )
        for expected_s in ("a.s", "b.s"):
            if not os.path.isfile(os.path.join(s_dir, expected_s)):
                failures.append(f"multi-file -S did not create {expected_s}")

        # --dump-passes across multiple files in monolithic mode
        dump_dir = os.path.join(cwd, "dump_passes")
        os.makedirs(dump_dir, exist_ok=True)
        p_dump = run_cmd(
            [
                lfortran, "--no-color", "--dump-passes", "--show-asr",
                os.path.join(cwd, "a.f90"), os.path.join(cwd, "b.f90"),
            ],
            dump_dir,
        )
        if p_dump.returncode != 0:
            failures.append(f"--dump-passes a.f90 b.f90 failed: {p_dump.stdout}")
        else:
            pass_files = sorted(
                fn for fn in os.listdir(dump_dir) if fn.startswith("pass_") and fn.endswith(".clj")
            )
            if not pass_files:
                failures.append("--dump-passes did not create any pass_*.clj files")
            else:
                with open(os.path.join(dump_dir, pass_files[0])) as pf:
                    content = pf.read()
                if "add_a" not in content or "sub_b" not in content:
                    failures.append(
                        f"--dump-passes {pass_files[0]} missing symbols from both files"
                    )
    return failures


def test_multi_file_show_pre_asr_and_diagnostics(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write(
                "module ma\n"
                "    integer, parameter :: val_a = 1\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "b.f90"), "w") as f:
            f.write(
                "module mb\n"
                "    integer, parameter :: val_b = 2\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "fixed_c.f"), "w") as f:
            f.write(
                "C     Fixed form file\n"
                "      SUBROUTINE SUB_FIXED(X)\n"
                "      INTEGER X\n"
                "      X = X + 1\n"
                "      END\n"
            )
        with open(os.path.join(cwd, "helper.c"), "w") as f:
            f.write("int c_helper(void) { return 0; }\n")
        with open(os.path.join(cwd, "bad_b.f90"), "w") as f:
            f.write(
                "module bad_mb\n"
                "    implicit none\n"
                "    integer :: x = 'not_an_int'\n"
                "end module\n"
            )

        for flag in ("--show-ast", "--show-ast-f90", "--show-tokens", "--show-prescan", "-E"):
            p = run_cmd([lfortran, "--no-color", flag, "a.f90", "b.f90"], cwd)
            if p.returncode != 0:
                failures.append(f"{flag} a.f90 b.f90 failed: {p.stdout}")
            elif "val_a" not in p.stdout or "val_b" not in p.stdout:
                failures.append(f"{flag} a.f90 b.f90 missing content from both files:\n{p.stdout}")

        p_mix = run_cmd(
            [lfortran, "--no-color", "--fixed-form-infer", "--show-ast", "a.f90", "fixed_c.f"],
            cwd,
        )
        if p_mix.returncode != 0:
            failures.append(f"--fixed-form-infer --show-ast mixed failed: {p_mix.stdout}")
        elif "val_a" not in p_mix.stdout or "sub_fixed" not in p_mix.stdout.lower():
            failures.append(f"--fixed-form-infer --show-ast mixed missing units:\n{p_mix.stdout}")

        # Non-Fortran input with --show-* produces clear lowercase diagnostic
        for flag_args in (
            ["--show-llvm"],
            ["--gpu=cuda", "--show-gpu-kernel"],
            ["--show-ast"],
        ):
            p_nonf = run_cmd([lfortran, "--no-color"] + flag_args + ["a.f90", "helper.c"], cwd)
            if p_nonf.returncode == 0:
                failures.append(f"expected {' '.join(flag_args)} a.f90 helper.c to fail")
            elif "helper.c" not in p_nonf.stdout or "error:" not in p_nonf.stdout:
                failures.append(
                    f"expected clear lowercase diagnostic for {' '.join(flag_args)} helper.c:\n{p_nonf.stdout}"
                )

        # Single-document / position-based LSP CLI options reject >1 file cleanly
        for flag_args in (
            ["--lookup-name", "--line=1", "--column=1"],
            ["--rename-symbol", "--line=1", "--column=1"],
            ["--show-document-symbols"],
            ["--show-errors"],
        ):
            p_lsp = run_cmd([lfortran, "--no-color"] + flag_args + ["a.f90", "b.f90"], cwd)
            if p_lsp.returncode == 0:
                failures.append(f"expected {' '.join(flag_args)} with 2 files to fail")
            elif "single input file" not in p_lsp.stdout:
                failures.append(
                    f"expected 'single input file' diagnostic for {' '.join(flag_args)}:\n{p_lsp.stdout}"
                )

        # Multi-file diagnostic reports the second file's name and line accurately
        p_err = run_cmd([lfortran, "--no-color", "--show-llvm", "a.f90", "bad_b.f90"], cwd)
        if p_err.returncode == 0:
            failures.append("expected --show-llvm a.f90 bad_b.f90 to fail on semantic error")
        elif "bad_b.f90:3" not in p_err.stdout:
            failures.append(f"expected bad_b.f90:3 in multi-file diagnostic:\n{p_err.stdout}")

        # Single-file --separate-compilation --show-* rejects non-Fortran inputs cleanly
        # while preserving direct .asr input support
        failures += expect_ok(
            [lfortran, "--no-color", "--separate-compilation", "-c", "a.f90", "-o", "sep_a.o"],
            cwd,
            "compile separate-compilation native object sep_a.o",
        )
        for bad_file in ("helper.c", "sep_a.o"):
            for flag_args in (
                ["--separate-compilation", "--show-llvm"],
                ["--separate-compilation", "--dump-passes"],
            ):
                p_sep_bad = run_cmd([lfortran, "--no-color"] + flag_args + [bad_file], cwd)
                if p_sep_bad.returncode == 0:
                    failures.append(f"expected {' '.join(flag_args)} {bad_file} to fail")
                elif (
                    "does not support non-Fortran input file" not in p_sep_bad.stdout
                    or bad_file not in p_sep_bad.stdout
                ):
                    failures.append(
                        f"expected clean non-Fortran diagnostic for {' '.join(flag_args)} "
                        f"{bad_file}:\n{p_sep_bad.stdout}"
                    )

        # Native object without monolithic ASR gets a clear diagnostic in monolithic --show-*
        p_nat_obj = run_cmd([lfortran, "--no-color", "--show-llvm", "sep_a.o"], cwd)
        if p_nat_obj.returncode == 0:
            failures.append("expected --show-llvm sep_a.o (native object) to fail")
        elif (
            "native object file 'sep_a.o' without monolithic ASR" not in p_nat_obj.stdout
        ):
            failures.append(
                f"expected native object diagnostic for --show-llvm sep_a.o:\n{p_nat_obj.stdout}"
            )

        # Direct .asr input still works with --separate-compilation --show-asr/--show-llvm
        asr_path = os.path.join(cwd, "prog.asr")
        with open(asr_path, "w") as f:
            f.write(
                "(TranslationUnit\n"
                "  (SymbolTable\n"
                "    0\n"
                "    {\n"
                "      \"prog_asr\" (Program\n"
                "        (SymbolTable 1 {})\n"
                "        \"prog_asr\"\n"
                "        []\n"
                "        []\n"
                "        nil\n"
                "      )\n"
                "    }\n"
                "  )\n"
                "  []\n"
                "  nil\n"
                ")\n"
            )
        p_from_asr = run_cmd(
            [lfortran, "--no-color", "--separate-compilation", "--show-asr", "prog.asr"],
            cwd,
        )
        if p_from_asr.returncode != 0 or "prog_asr" not in p_from_asr.stdout:
            failures.append(
                f"--separate-compilation --show-asr prog.asr failed:\n{p_from_asr.stdout}"
            )
        p_from_asr_llvm = run_cmd(
            [lfortran, "--no-color", "--separate-compilation", "--show-llvm", "prog.asr"],
            cwd,
        )
        if p_from_asr_llvm.returncode != 0 or "define i32 @main(" not in p_from_asr_llvm.stdout:
            failures.append(
                f"--separate-compilation --show-llvm prog.asr failed:\n{p_from_asr_llvm.stdout}"
            )
    return failures


def test_dump_passes_with_mixed_fortran_and_c_link(lfortran, workdir):
    if os.name == "nt":
        return []
    cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if not cc:
        return []
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        with open(os.path.join(cwd, "a.f90"), "w") as f:
            f.write(
                "module ma_dump\n"
                "implicit none\n"
                "contains\n"
                "integer function fn_a(x)\n"
                "integer, intent(in) :: x\n"
                "fn_a = x + 1\n"
                "end function\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "use_a.f90"), "w") as f:
            f.write(
                "program use_a\n"
                "use ma_dump, only: fn_a\n"
                "use iso_c_binding, only: c_int\n"
                "implicit none\n"
                "interface\n"
                "    integer(c_int) function c_add(x) bind(c, name='c_add')\n"
                "        import :: c_int\n"
                "        integer(c_int), value :: x\n"
                "    end function\n"
                "end interface\n"
                "if (fn_a(40) + c_add(1) /= 42) error stop 1\n"
                "print *, fn_a(40) + c_add(1)\n"
                "end program\n"
            )
        with open(os.path.join(cwd, "single.f90"), "w") as f:
            f.write(
                "program single_dump\n"
                "use iso_c_binding, only: c_int\n"
                "implicit none\n"
                "interface\n"
                "    integer(c_int) function c_add(x) bind(c, name='c_add')\n"
                "        import :: c_int\n"
                "        integer(c_int), value :: x\n"
                "    end function\n"
                "end interface\n"
                "if (c_add(42) /= 42) error stop 1\n"
                "print *, c_add(42)\n"
                "end program\n"
            )
        with open(os.path.join(cwd, "helper.c"), "w") as f:
            f.write("int c_add(int x) { return x; }\n")

        failures += expect_ok(
            [cc, "-c", "helper.c", "-o", "helper.o"],
            cwd,
            "compile helper.c for --dump-passes mixed link test",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "a.f90", "use_a.f90"],
            cwd,
            "compile monolithic a.o and use_a.o for --dump-passes mixed link test",
        )

        # 1. Multi-file Fortran + helper.c
        d1 = os.path.join(cwd, "d_multi_c")
        os.makedirs(d1, exist_ok=True)
        exe1 = os.path.join(d1, "app")
        p1 = run_cmd(
            [
                lfortran, "--no-color", "--dump-passes",
                os.path.join(cwd, "use_a.f90"),
                os.path.join(cwd, "a.f90"),
                os.path.join(cwd, "helper.c"),
                "-o", exe1,
            ],
            d1,
        )
        if p1.returncode != 0:
            failures.append(f"--dump-passes use_a.f90 a.f90 helper.c -o app failed:\n{p1.stdout}")
        else:
            pass_files = sorted(
                fn for fn in os.listdir(d1) if fn.startswith("pass_") and fn.endswith(".clj")
            )
            if not pass_files:
                failures.append("--dump-passes use_a.f90 a.f90 helper.c did not dump pass_*.clj")
            else:
                with open(os.path.join(d1, pass_files[0])) as pf:
                    txt = pf.read()
                if "fn_a" not in txt or "use_a" not in txt:
                    failures.append(f"{pass_files[0]} missing symbols from merged Fortran units")
            r1 = run_cmd([exe1], d1)
            if r1.returncode != 0 or r1.stdout.strip() != "42":
                failures.append(f"app from --dump-passes + helper.c failed: rc={r1.returncode} out={r1.stdout!r}")

        # 2. Multi-file Fortran + native helper.o
        d2 = os.path.join(cwd, "d_multi_o")
        os.makedirs(d2, exist_ok=True)
        exe2 = os.path.join(d2, "app")
        p2 = run_cmd(
            [
                lfortran, "--no-color", "--dump-passes",
                os.path.join(cwd, "use_a.f90"),
                os.path.join(cwd, "a.f90"),
                os.path.join(cwd, "helper.o"),
                "-o", exe2,
            ],
            d2,
        )
        if p2.returncode != 0:
            failures.append(f"--dump-passes use_a.f90 a.f90 helper.o -o app failed:\n{p2.stdout}")
        else:
            r2 = run_cmd([exe2], d2)
            if r2.returncode != 0 or r2.stdout.strip() != "42":
                failures.append(f"app from --dump-passes + helper.o failed: rc={r2.returncode} out={r2.stdout!r}")

        # 3. Single Fortran + helper.c with --dump-passes-f90
        d3 = os.path.join(cwd, "d_single_f90")
        os.makedirs(d3, exist_ok=True)
        exe3 = os.path.join(d3, "app")
        p3 = run_cmd(
            [
                lfortran, "--no-color", "--dump-passes-f90",
                os.path.join(cwd, "single.f90"),
                os.path.join(cwd, "helper.c"),
                "-o", exe3,
            ],
            d3,
        )
        if p3.returncode != 0:
            failures.append(f"--dump-passes-f90 single.f90 helper.c -o app failed:\n{p3.stdout}")
        else:
            f_dumps = sorted(
                fn for fn in os.listdir(d3) if fn.startswith("pass_fortran_") and fn.endswith(".f90")
            )
            if not f_dumps:
                failures.append("--dump-passes-f90 did not create pass_fortran_*.f90")
            r3 = run_cmd([exe3], d3)
            if r3.returncode != 0 or r3.stdout.strip() != "42":
                failures.append(f"app from --dump-passes-f90 failed: rc={r3.returncode} out={r3.stdout!r}")

        # 4. Monolithic .o + native helper.o with --dump-passes
        d4 = os.path.join(cwd, "d_mono_o")
        os.makedirs(d4, exist_ok=True)
        exe4 = os.path.join(d4, "app")
        p4 = run_cmd(
            [
                lfortran, "--no-color", "--dump-passes",
                os.path.join(cwd, "use_a.o"),
                os.path.join(cwd, "a.o"),
                os.path.join(cwd, "helper.o"),
                "-o", exe4,
            ],
            d4,
        )
        if p4.returncode != 0:
            failures.append(f"--dump-passes use_a.o a.o helper.o -o app failed:\n{p4.stdout}")
        else:
            r4 = run_cmd([exe4], d4)
            if r4.returncode != 0 or r4.stdout.strip() != "42":
                failures.append(f"app from --dump-passes on monolithic .o + helper.o failed: rc={r4.returncode} out={r4.stdout!r}")

        # 5. --separate-compilation --dump-passes with single Fortran + helper.c
        d5 = os.path.join(cwd, "d_sep_c")
        os.makedirs(d5, exist_ok=True)
        exe5 = os.path.join(d5, "app")
        p5 = run_cmd(
            [
                lfortran, "--no-color", "--separate-compilation", "--dump-passes",
                os.path.join(cwd, "single.f90"),
                os.path.join(cwd, "helper.c"),
                "-o", exe5,
            ],
            d5,
        )
        if p5.returncode != 0:
            failures.append(f"--separate-compilation --dump-passes single.f90 helper.c failed:\n{p5.stdout}")
        else:
            r5 = run_cmd([exe5], d5)
            if r5.returncode != 0 or r5.stdout.strip() != "42":
                failures.append(f"app from --separate-compilation --dump-passes failed: rc={r5.returncode} out={r5.stdout!r}")

        # 6. Multi-file --dump-passes -c preserves merged pass_00_initial_asr_02.clj
        # without being overwritten by per-file -c fall-through
        d6 = os.path.join(cwd, "d_multi_c_obj")
        os.makedirs(d6, exist_ok=True)
        p6 = run_cmd(
            [
                lfortran, "--no-color", "--dump-passes", "-c",
                os.path.join(cwd, "a.f90"),
                os.path.join(cwd, "use_a.f90"),
            ],
            d6,
        )
        if p6.returncode != 0:
            failures.append(f"--dump-passes -c a.f90 use_a.f90 failed:\n{p6.stdout}")
        else:
            p00 = os.path.join(d6, "pass_00_initial_asr_02.clj")
            if not os.path.isfile(p00):
                failures.append("--dump-passes -c did not create pass_00_initial_asr_02.clj")
            else:
                with open(p00) as pf:
                    txt00 = pf.read()
                if "fn_a" not in txt00 or "use_a" not in txt00:
                    failures.append(
                        "--dump-passes -c pass_00_initial_asr_02.clj missing symbols from both files"
                    )

        # 7. Deprecated aliases --dump-all-passes / --dump-all-passes-fortran still work identically
        d7 = os.path.join(cwd, "d_alias")
        os.makedirs(d7, exist_ok=True)
        exe7 = os.path.join(d7, "app")
        p7 = run_cmd(
            [
                lfortran, "--no-color", "--dump-all-passes",
                os.path.join(cwd, "use_a.f90"),
                os.path.join(cwd, "a.f90"),
                os.path.join(cwd, "helper.c"),
                "-o", exe7,
            ],
            d7,
        )
        if p7.returncode != 0:
            failures.append(f"--dump-all-passes alias failed:\n{p7.stdout}")
        else:
            r7 = run_cmd([exe7], d7)
            if r7.returncode != 0 or r7.stdout.strip() != "42":
                failures.append(f"app from --dump-all-passes alias failed: rc={r7.returncode} out={r7.stdout!r}")

        # 8. Non-Fortran-only inputs with --dump-passes / --dump-passes-f90 fail cleanly
        # naming the canonical active flag
        for flag, target, expected_substr in (
            ("--dump-passes", "helper.c", "'--dump-passes' does not support non-Fortran input file 'helper.c'"),
            ("--dump-passes-f90", "helper.o", "'--dump-passes-f90' does not support native object file 'helper.o' without monolithic ASR"),
            ("--dump-all-passes", "helper.c", "'--dump-passes' does not support non-Fortran input file 'helper.c'"),
        ):
            p_bad = run_cmd([lfortran, "--no-color", flag, target], cwd)
            if p_bad.returncode == 0:
                failures.append(f"expected {flag} {target} to fail")
            elif expected_substr not in p_bad.stdout:
                failures.append(f"unexpected diagnostic for {flag} {target}:\n{p_bad.stdout}")
    return failures


def test_monolithic_static_lib_linker_resolution(lfortran, workdir):
    if os.name == "nt":
        return []
    ar = shutil.which("ar")
    if not ar:
        return []
    cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        def write(rel, content):
            path = os.path.join(cwd, rel)
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w") as f:
                f.write(content)
            return path

        # 1. Direct .o overrides archive external procedure (e.g., XERBLA)
        #    and co-resident needed symbol still triggers duplicate error.
        write(
            "t1_driver.f90",
            "program t1\n"
            "    implicit none\n"
            "    interface\n"
            "        subroutine t1_handler(x)\n"
            "            integer, intent(out) :: x\n"
            "        end subroutine\n"
            "    end interface\n"
            "    integer :: x\n"
            "    call t1_handler(x)\n"
            "    if (x /= 99) error stop 1\n"
            "end program\n",
        )
        write(
            "t1_override.f90",
            "subroutine t1_handler(x)\n"
            "    implicit none\n"
            "    integer, intent(out) :: x\n"
            "    x = 99\n"
            "end subroutine\n",
        )
        write(
            "t1_lib_handler.f90",
            "subroutine t1_handler(x)\n"
            "    implicit none\n"
            "    integer, intent(out) :: x\n"
            "    x = 1\n"
            "end subroutine\n"
            "subroutine t1_extra(y)\n"
            "    implicit none\n"
            "    integer, intent(out) :: y\n"
            "    y = 2\n"
            "end subroutine\n",
        )
        write(
            "t1_both_driver.f90",
            "program t1_both\n"
            "    implicit none\n"
            "    interface\n"
            "        subroutine t1_handler(x)\n"
            "            integer, intent(out) :: x\n"
            "        end subroutine\n"
            "        subroutine t1_extra(y)\n"
            "            integer, intent(out) :: y\n"
            "        end subroutine\n"
            "    end interface\n"
            "    integer :: x, y\n"
            "    call t1_handler(x)\n"
            "    call t1_extra(y)\n"
            "    print *, x, y\n"
            "end program\n",
        )
        for src in ("t1_driver.f90", "t1_override.f90", "t1_lib_handler.f90", "t1_both_driver.f90"):
            failures += expect_ok([lfortran, "--no-color", "-c", src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libt1.a", "t1_lib_handler.o"], cwd, "ar libt1.a")
        exe1 = os.path.join(cwd, "t1.out")
        failures += expect_ok(
            [lfortran, "--no-color", "t1_driver.o", "t1_override.o", "libt1.a", "-o", exe1],
            cwd,
            "link object override of archive procedure",
        )
        if os.path.isfile(exe1):
            failures += expect_ok([exe1], cwd, "run object override of archive procedure")
        p_dup = run_cmd(
            [lfortran, "--no-color", "t1_both_driver.o", "t1_override.o", "libt1.a", "-o", os.path.join(cwd, "t1_dup.out")],
            cwd,
        )
        if p_dup.returncode == 0 or "duplicate global procedure 't1_handler'" not in p_dup.stdout:
            failures.append(f"expected duplicate global procedure for co-resident archive symbol:\n{p_dup.stdout}")

        # 2. First static library wins for external procedure, even when a later
        #    library's member calls the contested procedure.
        write(
            "t2_main.f90",
            "program t2\n"
            "    implicit none\n"
            "    interface\n"
            "        subroutine t2_caller(v)\n"
            "            integer, intent(out) :: v\n"
            "        end subroutine\n"
            "    end interface\n"
            "    integer :: v\n"
            "    call t2_caller(v)\n"
            "    print '(i0)', v\n"
            "end program\n",
        )
        write(
            "t2_first.f90",
            "subroutine t2_target(v)\n"
            "    implicit none\n"
            "    integer, intent(out) :: v\n"
            "    v = 10\n"
            "end subroutine\n",
        )
        write(
            "t2_caller.f90",
            "subroutine t2_caller(v)\n"
            "    implicit none\n"
            "    interface\n"
            "        subroutine t2_target(v)\n"
            "            integer, intent(out) :: v\n"
            "        end subroutine\n"
            "    end interface\n"
            "    integer, intent(out) :: v\n"
            "    call t2_target(v)\n"
            "end subroutine\n",
        )
        write(
            "t2_second.f90",
            "subroutine t2_target(v)\n"
            "    implicit none\n"
            "    integer, intent(out) :: v\n"
            "    v = 20\n"
            "end subroutine\n",
        )
        for src in ("t2_main.f90", "t2_first.f90", "t2_caller.f90", "t2_second.f90"):
            failures += expect_ok([lfortran, "--no-color", "-c", src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libt2_a.a", "t2_first.o"], cwd, "ar libt2_a.a")
        failures += expect_ok([ar, "rcs", "libt2_b.a", "t2_caller.o", "t2_second.o"], cwd, "ar libt2_b.a")
        exe2a = os.path.join(cwd, "t2a.out")
        failures += expect_ok(
            [lfortran, "--no-color", "t2_main.o", "libt2_a.a", "libt2_b.a", "-o", exe2a],
            cwd,
            "link first archive wins (a then b)",
        )
        if os.path.isfile(exe2a):
            r = run_cmd([exe2a], cwd)
            if r.returncode != 0 or r.stdout.strip() != "10":
                failures.append(f"expected 10 from libt2_a first, got rc={r.returncode} out={r.stdout!r}")
        exe2b = os.path.join(cwd, "t2b.out")
        failures += expect_ok(
            [lfortran, "--no-color", "t2_main.o", "libt2_b.a", "libt2_a.a", "-o", exe2b],
            cwd,
            "link first archive wins (b then a)",
        )
        if os.path.isfile(exe2b):
            r = run_cmd([exe2b], cwd)
            if r.returncode != 0 or r.stdout.strip() != "20":
                failures.append(f"expected 20 from libt2_b first, got rc={r.returncode} out={r.stdout!r}")

        # 3. Repeated static library (-la -lb -la and libx.a libx.a) with modules
        #    and procedures, while a repeated direct .o still fails.
        write(
            "t3_mod.f90",
            "module t3_mod\n"
            "    implicit none\n"
            "contains\n"
            "    integer function t3_f()\n"
            "        t3_f = 7\n"
            "    end function\n"
            "end module\n",
        )
        write(
            "t3_sub.f90",
            "subroutine t3_sub(x)\n"
            "    use t3_mod, only: t3_f\n"
            "    implicit none\n"
            "    integer, intent(out) :: x\n"
            "    x = t3_f() * 6\n"
            "end subroutine\n",
        )
        write(
            "t3_main.f90",
            "program t3\n"
            "    use t3_mod, only: t3_f\n"
            "    implicit none\n"
            "    interface\n"
            "        subroutine t3_sub(x)\n"
            "            integer, intent(out) :: x\n"
            "        end subroutine\n"
            "    end interface\n"
            "    integer :: x\n"
            "    call t3_sub(x)\n"
            "    if (x /= 42 .or. t3_f() /= 7) error stop 1\n"
            "end program\n",
        )
        for src in ("t3_mod.f90", "t3_sub.f90", "t3_main.f90"):
            failures += expect_ok([lfortran, "--no-color", "-c", src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libt3_mod.a", "t3_mod.o"], cwd, "ar libt3_mod.a")
        failures += expect_ok([ar, "rcs", "libt3_sub.a", "t3_sub.o"], cwd, "ar libt3_sub.a")
        exe3 = os.path.join(cwd, "t3.out")
        failures += expect_ok(
            [
                lfortran, "--no-color", "t3_main.o",
                "-L.", "-lt3_mod", "-lt3_sub", "-lt3_mod",
                "-o", exe3,
            ],
            cwd,
            "link repeated static library -la -lb -la",
        )
        if os.path.isfile(exe3):
            failures += expect_ok([exe3], cwd, "run repeated static library")
        p_dup_o = run_cmd(
            [lfortran, "--no-color", "t3_main.o", "t3_mod.o", "t3_mod.o", "t3_sub.o", "-o", os.path.join(cwd, "t3_dup.out")],
            cwd,
        )
        if p_dup_o.returncode == 0:
            failures.append("expected repeated direct .o file to fail")

        # 4. Two different static libraries each containing their own compilation
        #    of the same module.
        write(
            "t4_a/t4_m.f90",
            "module t4_m\n"
            "    implicit none\n"
            "contains\n"
            "    integer function t4_val()\n"
            "        t4_val = 111\n"
            "    end function\n"
            "end module\n",
        )
        write(
            "t4_b/t4_m.f90",
            "module t4_m\n"
            "    implicit none\n"
            "contains\n"
            "    integer function t4_val()\n"
            "        t4_val = 222\n"
            "    end function\n"
            "end module\n",
        )
        write(
            "t4_main.f90",
            "program t4\n"
            "    use t4_m, only: t4_val\n"
            "    implicit none\n"
            "    print '(i0)', t4_val()\n"
            "end program\n",
        )
        failures += expect_ok([lfortran, "--no-color", "-c", "t4_m.f90"], os.path.join(cwd, "t4_a"), "compile t4_a/t4_m.f90")
        failures += expect_ok([lfortran, "--no-color", "-c", "t4_m.f90"], os.path.join(cwd, "t4_b"), "compile t4_b/t4_m.f90")
        failures += expect_ok([ar, "rcs", os.path.join(cwd, "libt4_a.a"), "t4_m.o"], os.path.join(cwd, "t4_a"), "ar libt4_a.a")
        failures += expect_ok([ar, "rcs", os.path.join(cwd, "libt4_b.a"), "t4_m.o"], os.path.join(cwd, "t4_b"), "ar libt4_b.a")
        failures += expect_ok([lfortran, "--no-color", "-I", "t4_a", "-c", "t4_main.f90"], cwd, "compile t4_main.f90")
        exe4 = os.path.join(cwd, "t4.out")
        failures += expect_ok(
            [lfortran, "--no-color", "t4_main.o", "libt4_a.a", "libt4_b.a", "-o", exe4],
            cwd,
            "link module in two archives",
        )
        if os.path.isfile(exe4):
            r = run_cmd([exe4], cwd)
            if r.returncode != 0 or r.stdout.strip() != "111":
                failures.append(f"expected 111 from libt4_a first, got rc={r.returncode} out={r.stdout!r}")

        # 5. Duplicate BLOCK DATA initializing the same COMMON block:
        #    direct .o overrides archive, and first archive wins.
        write(
            "t5_main.f90",
            "program t5\n"
            "    implicit none\n"
            "    integer :: trees\n"
            "    common /t5_grove/ trees\n"
            "    print '(i0)', trees\n"
            "end program\n",
        )
        write(
            "t5_bd1.f90",
            "block data t5_bd1\n"
            "    implicit none\n"
            "    integer :: trees\n"
            "    common /t5_grove/ trees\n"
            "    data trees /12/\n"
            "end block data\n",
        )
        write(
            "t5_bd2.f90",
            "block data t5_bd2\n"
            "    implicit none\n"
            "    integer :: trees\n"
            "    common /t5_grove/ trees\n"
            "    data trees /7/\n"
            "end block data\n",
        )
        for src in ("t5_main.f90", "t5_bd1.f90", "t5_bd2.f90"):
            failures += expect_ok([lfortran, "--no-color", "-c", src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libt5_1.a", "t5_bd1.o"], cwd, "ar libt5_1.a")
        failures += expect_ok([ar, "rcs", "libt5_2.a", "t5_bd2.o"], cwd, "ar libt5_2.a")
        exe5a = os.path.join(cwd, "t5a.out")
        failures += expect_ok(
            [lfortran, "--no-color", "t5_main.o", "t5_bd1.o", "libt5_2.a", "-o", exe5a],
            cwd,
            "link object BLOCK DATA override of archive",
        )
        if os.path.isfile(exe5a):
            r = run_cmd([exe5a], cwd)
            if r.returncode != 0 or r.stdout.strip() != "12":
                failures.append(f"expected 12 from object BLOCK DATA, got rc={r.returncode} out={r.stdout!r}")
        exe5b = os.path.join(cwd, "t5b.out")
        failures += expect_ok(
            [lfortran, "--no-color", "t5_main.o", "libt5_1.a", "libt5_2.a", "-o", exe5b],
            cwd,
            "link first archive BLOCK DATA wins",
        )
        if os.path.isfile(exe5b):
            r = run_cmd([exe5b], cwd)
            if r.returncode != 0 or r.stdout.strip() != "12":
                failures.append(f"expected 12 from first archive BLOCK DATA, got rc={r.returncode} out={r.stdout!r}")

        # 6. Native C object overrides archive procedure (strong vs weak),
        #    and native C tentative common symbol pulls Fortran BLOCK DATA.
        if cc:
            write(
                "t6_override.c",
                "void t1_handler(int *x) { *x = 99; }\n",
            )
            write(
                "t6_weak.c",
                "__attribute__((weak)) void t1_handler(int *x) { *x = 55; }\n",
            )
            write(
                "t6_main_weak.f90",
                "program t6_weak\n"
                "    implicit none\n"
                "    interface\n"
                "        subroutine t1_handler(x)\n"
                "            integer, intent(out) :: x\n"
                "        end subroutine\n"
                "    end interface\n"
                "    integer :: x\n"
                "    call t1_handler(x)\n"
                "    if (x /= 1) error stop 1\n"
                "end program\n",
            )
            failures += expect_ok([cc, "-c", "t6_override.c", "-o", "t6_override.o"], cwd, "cc t6_override.c")
            failures += expect_ok([cc, "-c", "t6_weak.c", "-o", "t6_weak.o"], cwd, "cc t6_weak.c")
            failures += expect_ok([lfortran, "--no-color", "-c", "t6_main_weak.f90"], cwd, "compile t6_main_weak.f90")
            exe6a = os.path.join(cwd, "t6a.out")
            failures += expect_ok(
                [lfortran, "--no-color", "t1_driver.o", "t6_override.o", "libt1.a", "-o", exe6a],
                cwd,
                "link strong native C .o override of archive",
            )
            if os.path.isfile(exe6a):
                failures += expect_ok([exe6a], cwd, "run strong native C .o override")
            exe6b = os.path.join(cwd, "t6b.out")
            failures += expect_ok(
                [lfortran, "--no-color", "t6_main_weak.o", "t6_weak.o", "libt1.a", "-o", exe6b],
                cwd,
                "link weak native C .o does not override archive",
            )
            if os.path.isfile(exe6b):
                failures += expect_ok([exe6b], cwd, "run weak native C .o archive fallback")

            # Native C object referencing tentative common symbol pulls Fortran BLOCK DATA
            write(
                "t6_common_user.c",
                "struct { int trees; } t5_grove_;\n"
                "int get_grove_trees(void) { return t5_grove_.trees; }\n",
            )
            write(
                "t6_common_main.f90",
                "program t6_common\n"
                "    use iso_c_binding, only: c_int\n"
                "    implicit none\n"
                "    interface\n"
                "        integer(c_int) function get_grove_trees() bind(c, name='get_grove_trees')\n"
                "            import :: c_int\n"
                "        end function\n"
                "    end interface\n"
                "    if (get_grove_trees() /= 12) error stop 1\n"
                "end program\n",
            )
            failures += expect_ok(
                [cc, "-fcommon", "-c", "t6_common_user.c", "-o", "t6_common_user.o"],
                cwd,
                "cc -fcommon t6_common_user.c",
            )
            failures += expect_ok([lfortran, "--no-color", "-c", "t6_common_main.f90"], cwd, "compile t6_common_main.f90")
            exe6c = os.path.join(cwd, "t6c.out")
            failures += expect_ok(
                [lfortran, "--no-color", "t6_common_main.o", "t6_common_user.o", "libt5_1.a", "-o", exe6c],
                cwd,
                "link native common symbol pulls Fortran BLOCK DATA",
            )
            if os.path.isfile(exe6c):
                failures += expect_ok([exe6c], cwd, "run native common symbol BLOCK DATA")

    return failures


def test_monolithic_native_object_symbol_names(lfortran, workdir):
    """A native object replaces an archive member only if it defines its symbol."""
    if os.name == "nt":
        return []
    ar = shutil.which("ar")
    cc = os.environ.get("CC") or shutil.which("cc") or shutil.which("clang") or shutil.which("gcc")
    if not ar or not cc:
        return []
    compile_implicit = [lfortran, "--no-color", "--implicit-interface", "-c"]
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        def write(name, content):
            with open(os.path.join(cwd, name), "w") as f:
                f.write(content)

        def expect_output(cmd, label, expected):
            exe = os.path.join(cwd, label + ".out")
            result = expect_ok([lfortran, "--no-color", *cmd, "-o", exe], cwd, f"link {label}")
            if not result:
                r = run_cmd([exe], cwd)
                if r.returncode != 0 or r.stdout.split() != expected:
                    result.append(
                        f"{label}: expected {expected}, got rc={r.returncode} out={r.stdout!r}"
                    )
            return result

        write(
            "scale_lib.f90",
            "integer function scale_it(n)\n"
            "    implicit none\n"
            "    integer, intent(in) :: n\n"
            "    scale_it = 10*n\n"
            "end function\n",
        )
        write(
            "scale_main.f90",
            "program scale_main\n"
            "    implicit none\n"
            "    integer, external :: scale_it\n"
            "    print '(i0)', scale_it(4)\n"
            "end program\n",
        )

        # 1. With underscores the C function `scale_it` is another symbol than
        #    the external function `scale_it_` of the archive.
        mangle = "--mangle=underscore-ext"
        write(
            "scale_c.c",
            "int scale_it(int n) { return n; }\n"
            "void twice_(int *n) { *n = 2*scale_it(*n); }\n",
        )
        write(
            "scale_both.f90",
            "program scale_both\n"
            "    implicit none\n"
            "    external :: twice\n"
            "    integer, external :: scale_it\n"
            "    integer :: n\n"
            "    n = 3\n"
            "    call twice(n)\n"
            "    print '(i0,1x,i0)', n, scale_it(4)\n"
            "end program\n",
        )
        failures += expect_ok([cc, "-c", "scale_c.c"], cwd, "cc scale_c.c")
        for src in ("scale_both.f90", "scale_lib.f90"):
            failures += expect_ok([*compile_implicit, mangle, src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libscale_u.a", "scale_lib.o"], cwd, "ar libscale_u.a")
        failures += expect_output(
            [mangle, "scale_both.o", "scale_c.o", "libscale_u.a"], "c_name_mangled", ["6", "40"]
        )

        #    The same if the underscore comes from `all,fortran`, or from `all`
        #    in the object files and `underscore` on the link command.
        for label, compile_flag, link_flag in (
            ("c_name_all_fortran", "--mangle=all,fortran", "--mangle=all,fortran"),
            ("c_name_split_options", "--mangle=all", "--mangle=underscore"),
        ):
            for src in ("scale_both.f90", "scale_lib.f90"):
                failures += expect_ok([*compile_implicit, compile_flag, src], cwd, f"compile {src}")
            failures += expect_ok([ar, "rcs", f"lib{label}.a", "scale_lib.o"], cwd, f"ar lib{label}.a")
            failures += expect_output(
                [link_flag, "scale_both.o", "scale_c.o", f"lib{label}.a"], label, ["6", "40"]
            )

        # 2. Without underscores the C function `scale_it_` is another symbol
        #    than the external function `scale_it` of the archive.
        write("scale_u.c", "int scale_it_(int *n) { return *n; }\n")
        failures += expect_ok([cc, "-c", "scale_u.c"], cwd, "cc scale_u.c")
        for src in ("scale_main.f90", "scale_lib.f90"):
            failures += expect_ok([*compile_implicit, src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libscale.a", "scale_lib.o"], cwd, "ar libscale.a")
        failures += expect_output(
            ["scale_main.o", "scale_u.o", "libscale.a"], "c_name_default", ["40"]
        )

        # 3. The symbol of a BIND(C) procedure is its binding label, so it does
        #    not replace the external procedure with its Fortran name.
        write(
            "scale_bindc.f90",
            "integer(c_int) function scale_it(n) bind(c, name=\"scale_label\")\n"
            "    use iso_c_binding, only: c_int\n"
            "    implicit none\n"
            "    integer(c_int), intent(in) :: n\n"
            "    scale_it = n\n"
            "end function\n",
        )
        failures += expect_ok([lfortran, "--no-color", "-c", "scale_bindc.f90"], cwd, "compile scale_bindc.f90")
        failures += expect_output(
            ["scale_main.o", "scale_bindc.o", "libscale.a"], "bindc_label", ["40"]
        )

        # 4. A native object with an initialized common block replaces the
        #    BLOCK DATA member of the archive.
        write(
            "tank_main.f90",
            "program tank_main\n"
            "    implicit none\n"
            "    integer :: level\n"
            "    common /tank/ level\n"
            "    print '(i0)', level\n"
            "end program\n",
        )
        for name, value in (("tank_native", 5), ("tank_lib", 9)):
            write(
                f"{name}.f90",
                f"block data {name}\n"
                "    implicit none\n"
                "    integer :: level\n"
                "    common /tank/ level\n"
                f"    data level /{value}/\n"
                "end block data\n",
            )
        failures += expect_ok(
            [lfortran, "--no-color", "--separate-compilation", "-c", "tank_native.f90"],
            cwd,
            "compile tank_native.f90 to a native object",
        )
        for src in ("tank_main.f90", "tank_lib.f90"):
            failures += expect_ok([lfortran, "--no-color", "-c", src], cwd, f"compile {src}")
        failures += expect_ok([ar, "rcs", "libtank.a", "tank_lib.o"], cwd, "ar libtank.a")
        failures += expect_output(
            ["tank_main.o", "tank_native.o", "libtank.a"], "native_block_data", ["5"]
        )

        # 5. The macOS linker ignores an object for another CPU type, so it
        #    replaces nothing.
        if sys.platform == "darwin":
            other = "x86_64" if platform.machine() == "arm64" else "arm64"
            write("scale_other.c", "int scale_it(int *n) { return *n; }\n")
            failures += expect_ok([cc, "-arch", other, "-c", "scale_other.c"], cwd, "cc scale_other.c")
            failures += expect_output(
                ["scale_main.o", "scale_other.o", "libscale.a"], "other_cpu_type", ["40"]
            )

    return failures


def test_monolithic_archive_interface_module_not_linked(lfortran, workdir):
    # A module with only interface bodies has no code, so its object file may be
    # missing in the link. The procedures that are called through it must still
    # be extracted from a static library, and those that are not called must not.
    ar = shutil.which("ar")
    if os.name == "nt" or not ar:
        return []
    failures = []
    files = {
        "ifaces.f90":
            "module ifaces\n"
            "    implicit none\n"
            "    interface\n"
            "        subroutine sub_opt(n, d)\n"
            "            integer, intent(out) :: n\n"
            "            integer, intent(in), optional :: d(:)\n"
            "        end subroutine\n"
            "        integer function fun_ext(i)\n"
            "            integer, intent(in) :: i\n"
            "        end function\n"
            "        integer function fun_arg(i)\n"
            "            integer, intent(in) :: i\n"
            "        end function\n"
            "        integer function fun_ptr(i)\n"
            "            integer, intent(in) :: i\n"
            "        end function\n"
            "        subroutine sub_label(n) bind(c, name='Sub_Label_C')\n"
            "            integer, intent(out) :: n\n"
            "        end subroutine\n"
            "        integer function fun_bound(i)\n"
            "            integer, intent(in) :: i\n"
            "        end function\n"
            "        integer function replaced(i)\n"
            "            integer, intent(in) :: i\n"
            "        end function\n"
            "        subroutine not_called(n)\n"
            "            integer, intent(out) :: n\n"
            "        end subroutine\n"
            "    end interface\n"
            "    interface gen\n"
            "        subroutine gen_int(x)\n"
            "            integer, intent(inout) :: x\n"
            "        end subroutine\n"
            "        subroutine gen_real(x)\n"
            "            real, intent(inout) :: x\n"
            "        end subroutine\n"
            "    end interface\n"
            "end module\n",
        "reexport.f90":
            "module reexport\n"
            "    use ifaces\n"
            "end module\n",
        "types.f90":
            "module types\n"
            "    use ifaces\n"
            "    implicit none\n"
            "    type :: t\n"
            "    contains\n"
            "        procedure, nopass :: b => fun_bound\n"
            "    end type\n"
            "end module\n",
        "sub_opt.f90":
            "subroutine sub_opt(n, d)\n"
            "    integer, intent(out) :: n\n"
            "    integer, intent(in), optional :: d(:)\n"
            "    n = -1\n"
            "    if (present(d)) n = sum(d)\n"
            "end subroutine\n",
        "fun_ext.f90":
            "integer function fun_ext(i)\n"
            "    integer, intent(in) :: i\n"
            "    fun_ext = i + 1\n"
            "end function\n",
        "fun_arg.f90":
            "integer function fun_arg(i)\n"
            "    integer, intent(in) :: i\n"
            "    fun_arg = i + 2\n"
            "end function\n",
        "fun_ptr.f90":
            "integer function fun_ptr(i)\n"
            "    integer, intent(in) :: i\n"
            "    fun_ptr = i + 3\n"
            "end function\n",
        "sub_label.f90":
            "subroutine other_name(n) bind(c, name='Sub_Label_C')\n"
            "    integer, intent(out) :: n\n"
            "    n = 5\n"
            "end subroutine\n",
        # The Fortran name of sub_label, but not its binding label: not needed
        "label_clash.f90":
            "subroutine sub_label(n)\n"
            "    integer, intent(out) :: n\n"
            "    interface\n"
            "        subroutine missing_everywhere(n)\n"
            "            integer, intent(out) :: n\n"
            "        end subroutine\n"
            "    end interface\n"
            "    call missing_everywhere(n)\n"
            "end subroutine\n",
        "fun_bound.f90":
            "integer function fun_bound(i)\n"
            "    integer, intent(in) :: i\n"
            "    fun_bound = i + 4\n"
            "end function\n",
        # The object file my_replaced.o defines this procedure too: not needed
        "replaced.f90":
            "integer function replaced(i)\n"
            "    integer, intent(in) :: i\n"
            "    interface\n"
            "        subroutine missing_everywhere(n)\n"
            "            integer, intent(out) :: n\n"
            "        end subroutine\n"
            "    end interface\n"
            "    call missing_everywhere(replaced)\n"
            "end function\n",
        "my_replaced.f90":
            "integer function replaced(i)\n"
            "    integer, intent(in) :: i\n"
            "    replaced = i + 5\n"
            "end function\n",
        "gen.f90":
            "subroutine gen_int(x)\n"
            "    integer, intent(inout) :: x\n"
            "    x = 2*x\n"
            "end subroutine\n"
            "subroutine gen_real(x)\n"
            "    real, intent(inout) :: x\n"
            "    x = 3*x\n"
            "end subroutine\n",
        "not_called.f90":
            "subroutine not_called(n)\n"
            "    integer, intent(out) :: n\n"
            "    interface\n"
            "        subroutine missing_everywhere(n)\n"
            "            integer, intent(out) :: n\n"
            "        end subroutine\n"
            "    end interface\n"
            "    call missing_everywhere(n)\n"
            "end subroutine\n",
        "main.f90":
            "program main\n"
            "    use reexport\n"
            "    use types\n"
            "    implicit none\n"
            "    type(t) :: obj\n"
            "    procedure(fun_ptr), pointer :: p\n"
            "    integer :: n\n"
            "    real :: x\n"
            "    call sub_opt(n, [1, 2, 3])\n"
            "    if (n /= 6) error stop 1\n"
            "    call sub_opt(n)\n"
            "    if (n /= -1) error stop 2\n"
            "    if (fun_ext(10) /= 11) error stop 3\n"
            "    if (apply(fun_arg, 10) /= 12) error stop 4\n"
            "    p => fun_ptr\n"
            "    if (p(10) /= 13) error stop 5\n"
            "    call sub_label(n)\n"
            "    if (n /= 5) error stop 6\n"
            "    x = 2.0\n"
            "    call gen(n)\n"
            "    call gen(x)\n"
            "    if (n /= 10 .or. abs(x - 6.0) > 1e-6) error stop 7\n"
            "    if (obj%b(10) /= 14) error stop 8\n"
            "    if (replaced(10) /= 15) error stop 9\n"
            "contains\n"
            "    integer function apply(f, i)\n"
            "        interface\n"
            "            integer function f(i)\n"
            "                integer, intent(in) :: i\n"
            "            end function\n"
            "        end interface\n"
            "        integer, intent(in) :: i\n"
            "        apply = f(i)\n"
            "    end function\n"
            "end program\n",
    }
    members = ["sub_opt", "fun_ext", "fun_arg", "fun_ptr", "fun_bound", "label_clash",
               "sub_label", "gen", "replaced", "not_called"]
    for flags in [[], ["--mangle=underscore-ext"], ["--fast"], ["--separate-compilation"]]:
        label = " ".join(flags) or "default"
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            for name, text in files.items():
                with open(os.path.join(cwd, name), "w") as f:
                    f.write(text)
            for name in files:
                failures += expect_ok(
                    [lfortran, "--no-color"] + flags + ["-c", name], cwd,
                    f"compile {name} ({label})")
            failures += expect_ok(
                [ar, "rcs", "libext.a"] + [m + ".o" for m in members], cwd,
                f"create the library of external procedures ({label})")
            exe = os.path.join(cwd, "app")
            link_failures = expect_ok(
                [lfortran, "--no-color"] + flags + ["main.o", "types.o", "my_replaced.o",
                                                 "libext.a", "-o", exe], cwd,
                f"link without the object files of the interface modules ({label})")
            failures += link_failures
            if not link_failures:
                failures += expect_ok([exe], cwd, f"run the app ({label})")
    return failures


def test_monolithic_archive_deferred_binding_interface(lfortran, workdir):
    # The interface of a deferred type-bound procedure is never called, so a
    # library member that happens to have its name must not be extracted.
    ar = shutil.which("ar")
    if os.name == "nt" or not ar:
        return []
    failures = []
    unrelated = (
        "subroutine {name}(n)\n"
        "    integer, intent(out) :: n\n"
        "    interface\n"
        "        subroutine missing_everywhere(n)\n"
        "            integer, intent(out) :: n\n"
        "        end subroutine\n"
        "    end interface\n"
        "    call missing_everywhere(n)\n"
        "end subroutine\n")
    files = {
        "shapes_if.f90":
            "module shapes_if\n"
            "    implicit none\n"
            "    abstract interface\n"
            "        integer function corners_if(scale)\n"
            "            integer, intent(in) :: scale\n"
            "        end function\n"
            "    end interface\n"
            "    interface\n"
            "        integer function edges_if(scale)\n"
            "            integer, intent(in) :: scale\n"
            "        end function\n"
            "    end interface\n"
            "end module\n",
        "shapes.f90":
            "module shapes\n"
            "    use shapes_if\n"
            "    implicit none\n"
            "    type, abstract :: shape\n"
            "    contains\n"
            "        procedure(corners_if), nopass, deferred :: corners\n"
            "        procedure(edges_if), nopass, deferred :: edges\n"
            "    end type\n"
            "end module\n",
        "squares.f90":
            "module squares\n"
            "    use shapes\n"
            "    implicit none\n"
            "    type, extends(shape) :: square\n"
            "    contains\n"
            "        procedure, nopass :: corners => square_corners\n"
            "        procedure, nopass :: edges => square_edges\n"
            "    end type\n"
            "contains\n"
            "    integer function square_corners(scale)\n"
            "        integer, intent(in) :: scale\n"
            "        square_corners = 4*scale\n"
            "    end function\n"
            "    integer function square_edges(scale)\n"
            "        integer, intent(in) :: scale\n"
            "        square_edges = 4*scale + 1\n"
            "    end function\n"
            "end module\n",
        "corners_if.f90": unrelated.format(name="corners_if"),
        "edges_if.f90": unrelated.format(name="edges_if"),
        "main.f90":
            "program main\n"
            "    use squares\n"
            "    implicit none\n"
            "    class(shape), allocatable :: s\n"
            "    allocate(square :: s)\n"
            "    if (s%corners(2) /= 8) error stop 1\n"
            "    if (s%edges(2) /= 9) error stop 2\n"
            "end program\n",
    }
    for flags in [[], ["--mangle=underscore-ext"], ["--fast"], ["--separate-compilation"]]:
        label = " ".join(flags) or "default"
        with tempfile.TemporaryDirectory(dir=workdir) as cwd:
            for name, text in files.items():
                with open(os.path.join(cwd, name), "w") as f:
                    f.write(text)
                failures += expect_ok(
                    [lfortran, "--no-color"] + flags + ["-c", name], cwd,
                    f"compile {name} ({label})")
            failures += expect_ok(
                [ar, "rcs", "libnames.a", "corners_if.o", "edges_if.o"], cwd,
                f"create the library with unrelated procedures ({label})")
            exe = os.path.join(cwd, "app")
            link_failures = expect_ok(
                [lfortran, "--no-color"] + flags + ["main.o", "shapes.o", "squares.o",
                                                 "libnames.a", "-o", exe], cwd,
                f"link with unrelated procedures in the library ({label})")
            failures += link_failures
            if not link_failures:
                failures += expect_ok([exe], cwd, f"run the app ({label})")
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
    failures += test_monolithic_underscore_external_duplicates(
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
    failures += test_monolithic_merged_object(args.lfortran, args.workdir)
    failures += test_monolithic_retained_pdt_module_location_reporting(
        args.lfortran, args.workdir
    )
    failures += test_temp_object_basename_collision_disambiguation(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_cross_dir_user_omp_lib_and_runtime_omp_lib(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_incompatible_user_modules_clean_diagnostic(
        args.lfortran, args.workdir
    )
    failures += test_user_omp_lib_c_backend(args.lfortran, args.workdir)
    failures += test_monolithic_bindc_duplicate_diagnostics(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_three_way_distinct_bindc_and_interface_orders(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_submodule_compiled_after_program_and_archive(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_external_proc_uses_module_unreferenced_by_main(
        args.lfortran, args.workdir
    )
    failures += test_multi_file_show_gpu_kernel(args.lfortran, args.workdir)
    failures += test_multi_file_show_llvm_and_cross_file_use(args.lfortran, args.workdir)
    failures += test_multi_file_show_asr_and_backends(args.lfortran, args.workdir)
    failures += test_multi_file_show_pre_asr_and_diagnostics(args.lfortran, args.workdir)
    failures += test_dump_passes_with_mixed_fortran_and_c_link(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_static_lib_linker_resolution(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_native_object_symbol_names(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_archive_interface_module_not_linked(
        args.lfortran, args.workdir
    )
    failures += test_monolithic_archive_deferred_binding_interface(
        args.lfortran, args.workdir
    )

    if failures:
        for failure in failures:
            print("FAIL:", failure, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
