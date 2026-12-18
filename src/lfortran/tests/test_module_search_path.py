#!/usr/bin/env python3
"""Check that `-J<dir>` keeps the current directory in the module search path.

When `-J<dir>` is passed, `.mod` and `.smod` files are written to `<dir>`, and
module lookup searches `<dir>`, `-I` directories, and still falls back to `.`.
"""

import argparse
import os
import subprocess
import sys
import tempfile


def run_cmd(cmd, cwd):
    p = subprocess.run(
        cmd,
        cwd=cwd,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        universal_newlines=True,
    )
    return p


def expect_ok(cmd, cwd, label):
    p = run_cmd(cmd, cwd)
    if p.returncode != 0:
        return [f"{label}: {' '.join(cmd)} exited with {p.returncode}\n{p.stdout}"]
    return []


def test_j_flag_finds_cwd_module(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        os.makedirs(os.path.join(cwd, "sub"))
        with open(os.path.join(cwd, "m.f90"), "w") as f:
            f.write(
                "module m_cwd\n"
                "    integer, parameter :: x = 42\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "m2.f90"), "w") as f:
            f.write(
                "module m_sub\n"
                "    use m_cwd, only: x\n"
                "    integer, parameter :: y = x + 1\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "main.f90"), "w") as f:
            f.write(
                "program p\n"
                "    use m_cwd, only: x\n"
                "    use m_sub, only: y\n"
                "    if (x /= 42 .or. y /= 43) error stop 1\n"
                "end program\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "m.f90", "-o", "m.o"],
            cwd,
            "compile m.f90 in cwd",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-Jsub", "-c", "m2.f90", "-o", "m2.o"],
            cwd,
            "compile m2.f90 with -Jsub using cwd module",
        )
        if not os.path.isfile(os.path.join(cwd, "sub", "m_sub.mod")):
            failures.append("expected sub/m_sub.mod to be written in -J dir")
        if os.path.isfile(os.path.join(cwd, "m_sub.mod")):
            failures.append("m_sub.mod should not be written in cwd when -Jsub is set")
        failures += expect_ok(
            [lfortran, "--no-color", "-Jsub", "-c", "main.f90", "-o", "main.o"],
            cwd,
            "compile main.f90 with -Jsub using both cwd and sub modules",
        )
    return failures


def test_j_flag_finds_cwd_submodule(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        os.makedirs(os.path.join(cwd, "sub"))
        with open(os.path.join(cwd, "parent.f90"), "w") as f:
            f.write(
                "module p_cwd\n"
                "    interface\n"
                "        module integer function f()\n"
                "        end function\n"
                "    end interface\n"
                "end module\n"
            )
        with open(os.path.join(cwd, "child.f90"), "w") as f:
            f.write(
                "submodule (p_cwd) c_cwd\n"
                "contains\n"
                "    module integer function f()\n"
                "        f = 7\n"
                "    end function\n"
                "end submodule\n"
            )
        with open(os.path.join(cwd, "use_sub.f90"), "w") as f:
            f.write(
                "program p\n"
                "    use p_cwd, only: f\n"
                "    if (f() /= 7) error stop 1\n"
                "end program\n"
            )

        failures += expect_ok(
            [lfortran, "--no-color", "-c", "parent.f90", "-o", "parent.o"],
            cwd,
            "compile parent.f90 in cwd",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "child.f90", "-o", "child.o"],
            cwd,
            "compile child.f90 in cwd",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-Jsub", "-c", "use_sub.f90", "-o", "use_sub.o"],
            cwd,
            "compile use_sub.f90 with -Jsub using cwd parent+submodule",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-J.", "-I.", "-c", "use_sub.f90", "-o", "use_sub_dot.o"],
            cwd,
            "compile use_sub.f90 with -J. -I. without duplicate submodule error",
        )
    return failures


def test_j_i_cwd_precedence(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        os.makedirs(os.path.join(cwd, "jdir"))
        os.makedirs(os.path.join(cwd, "idir"))
        for fname, sym, val in [
            ("m_j.f90", "from_j", 1),
            ("m_i.f90", "from_i", 2),
            ("m_c.f90", "from_cwd", 3),
        ]:
            with open(os.path.join(cwd, fname), "w") as f:
                f.write(
                    f"module m_order\n"
                    f"    integer, parameter :: {sym} = {val}\n"
                    f"end module\n"
                )
        for fname, sym in [
            ("use_j.f90", "from_j"),
            ("use_i.f90", "from_i"),
            ("use_c.f90", "from_cwd"),
        ]:
            with open(os.path.join(cwd, fname), "w") as f:
                f.write(
                    f"program p\n"
                    f"    use m_order, only: {sym}\n"
                    f"    integer :: a\n"
                    f"    a = {sym}\n"
                    f"end program\n"
                )

        failures += expect_ok(
            [lfortran, "--no-color", "-Jjdir", "-c", "m_j.f90", "-o", "m_j.o"],
            cwd,
            "compile m_j into jdir",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-Jidir", "-c", "m_i.f90", "-o", "m_i.o"],
            cwd,
            "compile m_i into idir",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-c", "m_c.f90", "-o", "m_c.o"],
            cwd,
            "compile m_c into cwd",
        )

        # 1. With -Jjdir -Iidir and all three present, -J wins.
        failures += expect_ok(
            [lfortran, "--no-color", "-Jjdir", "-Iidir", "-c", "use_j.f90", "-o", "use_j.o"],
            cwd,
            "-J takes precedence over -I and cwd",
        )

        # 2. Without jdir/m_order.mod, -I wins over cwd.
        os.remove(os.path.join(cwd, "jdir", "m_order.mod"))
        failures += expect_ok(
            [lfortran, "--no-color", "-Jjdir", "-Iidir", "-c", "use_i.f90", "-o", "use_i.o"],
            cwd,
            "-I takes precedence over cwd when -J is set",
        )

        # 3. Without jdir/m_order.mod and idir/m_order.mod, cwd is found.
        os.remove(os.path.join(cwd, "idir", "m_order.mod"))
        failures += expect_ok(
            [lfortran, "--no-color", "-Jjdir", "-Iidir", "-c", "use_c.f90", "-o", "use_c.o"],
            cwd,
            "cwd is searched as fallback when -J and -I are set",
        )

        # 4. Without -J, cwd still takes precedence over -I.
        failures += expect_ok(
            [lfortran, "--no-color", "-Jidir", "-c", "m_i.f90", "-o", "m_i2.o"],
            cwd,
            "recreate idir/m_order.mod",
        )
        failures += expect_ok(
            [lfortran, "--no-color", "-Iidir", "-c", "use_c.f90", "-o", "use_c2.o"],
            cwd,
            "without -J, cwd takes precedence over -I",
        )
    return failures


def test_empty_modfile_does_not_shadow_intrinsic(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        idir = os.path.join(cwd, "idir")
        os.makedirs(idir)
        with open(os.path.join(idir, "iso_fortran_env.mod"), "wb"):
            pass
        with open(os.path.join(cwd, "use_intrinsic.f90"), "w") as f:
            f.write(
                "program p\n"
                "    use iso_fortran_env, only: int32\n"
                "    integer(int32) :: x\n"
                "    x = 42\n"
                "    if (x /= 42) error stop 1\n"
                "end program\n"
            )
        failures += expect_ok(
            [lfortran, "--no-color", "-Iidir", "-c", "use_intrinsic.f90", "-o", "use_intrinsic.o"],
            cwd,
            "0-byte iso_fortran_env.mod in -I must not shadow intrinsic module",
        )
    return failures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()
    lfortran = os.path.abspath(args.lfortran)
    os.makedirs(args.workdir, exist_ok=True)

    failures = []
    failures += test_j_flag_finds_cwd_module(lfortran, args.workdir)
    failures += test_j_flag_finds_cwd_submodule(lfortran, args.workdir)
    failures += test_j_i_cwd_precedence(lfortran, args.workdir)
    failures += test_empty_modfile_does_not_shadow_intrinsic(lfortran, args.workdir)
    if failures:
        sys.exit("\n".join(failures))
    print("ok")


if __name__ == "__main__":
    main()
