#!/usr/bin/env python3
"""End-to-end driver checks for -flto / -flto=full / -flto=thin / -fno-lto."""

import argparse
import os
import shutil
import subprocess
import sys

MOD_SRC = """\
module flto_test_mod
    implicit none
contains
    integer function square(x) result(r)
        integer, intent(in) :: x
        if (x < 0) error stop 2
        r = x * x
    end function square
end module flto_test_mod
"""

MAIN_SRC = """\
program flto_test_main
    use flto_test_mod, only: square
    implicit none
    integer :: r
    r = square(7)
    if (r /= 49) error stop 1
    print '(I0)', r
end program flto_test_main
"""

BITCODE_MAGICS = (
    b"BC\xc0\xde",          # Raw LLVM bitcode
    b"\xde\xc0\x17\x0b",    # Darwin bitcode wrapper (0x0b17c0de LE)
)


def is_bitcode(path):
    with open(path, "rb") as f:
        header = f.read(4)
    return header in BITCODE_MAGICS


def run_cmd(cmd, cwd, env=None, expect_ok=True):
    p = subprocess.run(
        cmd,
        cwd=cwd,
        env=env,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=180,
    )
    if expect_ok and p.returncode != 0:
        raise AssertionError(
            f"Command failed (rc={p.returncode}): {cmd}\n"
            f"stdout:\n{p.stdout}\nstderr:\n{p.stderr}"
        )
    if not expect_ok and p.returncode == 0:
        raise AssertionError(
            f"Command unexpectedly succeeded: {cmd}\n"
            f"stdout:\n{p.stdout}\nstderr:\n{p.stderr}"
        )
    return p


def check_exe_output(exe_path, cwd, expected="49"):
    p = run_cmd([exe_path], cwd=cwd)
    out = p.stdout.strip()
    assert out == expected, f"Expected '{expected}', got '{out}' from {exe_path}"


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    parser.add_argument("--has-lld", action="store_true")
    args = parser.parse_args()

    lfortran = os.path.abspath(args.lfortran)
    workdir = os.path.abspath(args.workdir)
    if os.path.exists(workdir):
        shutil.rmtree(workdir)
    os.makedirs(workdir, exist_ok=True)

    mod_f90 = os.path.join(workdir, "flto_test_mod.f90")
    main_f90 = os.path.join(workdir, "flto_test_main.f90")
    with open(mod_f90, "w", encoding="utf-8") as f:
        f.write(MOD_SRC)
    with open(main_f90, "w", encoding="utf-8") as f:
        f.write(MAIN_SRC)

    llvm_dis = shutil.which("llvm-dis")

    # 1. Invalid -flto value and non-LLVM backend diagnostics
    p = run_cmd([lfortran, "-flto=bogus", "-c", mod_f90], cwd=workdir, expect_ok=False)
    combined = p.stdout + p.stderr
    assert "supported values for `-flto` are: full, thin" in combined, combined

    p = run_cmd([lfortran, "-flto", "--backend=c", "-c", mod_f90], cwd=workdir, expect_ok=False)
    combined = p.stdout + p.stderr
    assert "only supported with the LLVM backend" in combined, combined

    # 2. -flto -c and -flto=full -c emit LLVM bitcode
    mod_full = os.path.join(workdir, "mod_full.o")
    run_cmd([lfortran, "--separate-compilation", "-flto", "-c", mod_f90, "-o", mod_full], cwd=workdir)
    assert is_bitcode(mod_full), f"{mod_full} is not LLVM bitcode"

    main_full = os.path.join(workdir, "main_full.o")
    run_cmd([lfortran, "--separate-compilation", "-flto=full", "-c", main_f90, "-o", main_full], cwd=workdir)
    assert is_bitcode(main_full), f"{main_full} is not LLVM bitcode"

    # 3. -flto=thin -c emits LLVM bitcode with a module summary index
    mod_thin = os.path.join(workdir, "mod_thin.o")
    run_cmd([lfortran, "--separate-compilation", "-flto=thin", "-c", mod_f90, "-o", mod_thin], cwd=workdir)
    assert is_bitcode(mod_thin), f"{mod_thin} is not LLVM bitcode"

    main_thin = os.path.join(workdir, "main_thin.o")
    run_cmd([lfortran, "--separate-compilation", "-flto=thin", "-c", main_f90, "-o", main_thin], cwd=workdir)
    assert is_bitcode(main_thin), f"{main_thin} is not LLVM bitcode"

    if llvm_dis:
        dis_full = run_cmd([llvm_dis, main_full, "-o", "-"], cwd=workdir)
        assert "define " in dis_full.stdout, dis_full.stdout
        dis_thin = run_cmd([llvm_dis, main_thin, "-o", "-"], cwd=workdir)
        assert "^0 = module:" in dis_thin.stdout, dis_thin.stdout
        assert 'source_filename = "LFortran"' not in dis_thin.stdout, dis_thin.stdout

    # 4. -flto -fno-lto -c emits a native object file (not bitcode)
    main_native = os.path.join(workdir, "main_native.o")
    run_cmd([lfortran, "-flto", "-fno-lto", "-c", main_f90, "-o", main_native], cwd=workdir)
    assert os.path.getsize(main_native) > 0
    assert not is_bitcode(main_native), f"{main_native} unexpectedly contains bitcode"

    # 5. -flto -S emits text assembly (not bitcode)
    main_asm = os.path.join(workdir, "main.s")
    run_cmd([lfortran, "-flto", "-S", main_f90, "-o", main_asm], cwd=workdir)
    assert os.path.getsize(main_asm) > 0
    assert not is_bitcode(main_asm), f"{main_asm} unexpectedly contains bitcode"

    # 6. Default monolithic mode -c writes .lfortran_asr objects whose
    # link step emits and links LLVM bitcode under -flto and -flto=thin.
    mod_default = os.path.join(workdir, "mod_default.o")
    run_cmd([lfortran, "-flto", "-c", mod_f90, "-o", mod_default], cwd=workdir)
    assert os.path.getsize(mod_default) > 0
    assert not is_bitcode(mod_default), f"{mod_default} (monolithic ASR object) should not be raw bitcode"

    main_default = os.path.join(workdir, "main_default.o")
    run_cmd([lfortran, "-flto", "-c", main_f90, "-o", main_default], cwd=workdir)
    assert os.path.getsize(main_default) > 0
    assert not is_bitcode(main_default), f"{main_default} (monolithic ASR object) should not be raw bitcode"

    mod_default_thin = os.path.join(workdir, "mod_default_thin.o")
    run_cmd([lfortran, "-flto=thin", "-c", mod_f90, "-o", mod_default_thin], cwd=workdir)
    assert os.path.getsize(mod_default_thin) > 0
    assert not is_bitcode(mod_default_thin), f"{mod_default_thin} (monolithic ASR object) should not be raw bitcode"

    main_default_thin = os.path.join(workdir, "main_default_thin.o")
    run_cmd([lfortran, "-flto=thin", "-c", main_f90, "-o", main_default_thin], cwd=workdir)
    assert os.path.getsize(main_default_thin) > 0
    assert not is_bitcode(main_default_thin), f"{main_default_thin} (monolithic ASR object) should not be raw bitcode"

    if llvm_dis:
        dis_mod_thin = run_cmd([llvm_dis, mod_thin, "-o", "-"], cwd=workdir)
        assert "^0 = module:" in dis_mod_thin.stdout, dis_mod_thin.stdout
        assert 'source_filename = "<string>"' not in dis_mod_thin.stdout, dis_mod_thin.stdout
        assert 'source_filename = "LFortran"' not in dis_mod_thin.stdout, dis_mod_thin.stdout

    # 7. Linker diagnostics for unsupported linkers
    if sys.platform == "win32":
        p = run_cmd(
            [lfortran, "-flto", mod_full, main_full, "-o", os.path.join(workdir, "exe_msvc.exe")],
            cwd=workdir,
            expect_ok=False,
        )
        combined = p.stdout + p.stderr
        assert "not supported with MSVC link.exe" in combined, combined
    else:
        p = run_cmd(
            [lfortran, "--linker=gcc", "-flto", mod_full, main_full, "-o", os.path.join(workdir, "exe_gcc")],
            cwd=workdir,
            expect_ok=False,
        )
        combined = p.stdout + p.stderr
        assert "not supported with `gcc`" in combined, combined

    # 8. End-to-end link and run when an LLVM-bitcode-capable linker is available
    can_link_lto = (
        (args.has_lld or sys.platform == "darwin")
        and os.environ.get("LFORTRAN_LINKER") != "gcc"
    )
    if not can_link_lto:
        return 0

    # 8a. Single-invocation -flto and -flto=thin
    exe_single = os.path.join(workdir, "exe_single")
    run_cmd([lfortran, "-flto", mod_f90, main_f90, "-o", exe_single], cwd=workdir)
    check_exe_output(exe_single, workdir)

    exe_single_thin = os.path.join(workdir, "exe_single_thin")
    run_cmd([lfortran, "-flto=thin", mod_f90, main_f90, "-o", exe_single_thin], cwd=workdir)
    check_exe_output(exe_single_thin, workdir)

    # 8b. Separate compilation Full LTO (link-only invocation)
    exe_full = os.path.join(workdir, "exe_full")
    run_cmd([lfortran, "-flto", mod_full, main_full, "-o", exe_full], cwd=workdir)
    check_exe_output(exe_full, workdir)

    # 8c. Separate compilation ThinLTO (link-only invocation)
    exe_thin = os.path.join(workdir, "exe_thin")
    run_cmd([lfortran, "-flto=thin", mod_thin, main_thin, "-o", exe_thin], cwd=workdir)
    check_exe_output(exe_thin, workdir)

    # 8d. Default monolithic mode .o + main .o with -flto and -flto=thin
    exe_default = os.path.join(workdir, "exe_default")
    run_cmd([lfortran, "-flto", mod_default, main_default, "-o", exe_default], cwd=workdir)
    check_exe_output(exe_default, workdir)

    exe_default_thin = os.path.join(workdir, "exe_default_thin")
    run_cmd([lfortran, "-flto=thin", mod_default_thin, main_default_thin, "-o", exe_default_thin], cwd=workdir)
    check_exe_output(exe_default_thin, workdir)

    # 8e. Linking bitcode .o files without repeating -flto on the link line
    exe_autodetect = os.path.join(workdir, "exe_autodetect")
    run_cmd([lfortran, mod_full, main_full, "-o", exe_autodetect], cwd=workdir)
    check_exe_output(exe_autodetect, workdir)

    # 8f. Enzyme-style .bc output and link
    main_bc = os.path.join(workdir, "main.bc")
    run_cmd([lfortran, "--separate-compilation", "-flto", "-c", main_f90, "-o", main_bc], cwd=workdir)
    assert is_bitcode(main_bc), f"{main_bc} is not LLVM bitcode"
    exe_bc = os.path.join(workdir, "exe_bc")
    run_cmd([lfortran, "-flto", mod_full, main_bc, "-o", exe_bc], cwd=workdir)
    check_exe_output(exe_bc, workdir)

    # 8g. --fast -flto single-invocation
    exe_fast = os.path.join(workdir, "exe_fast")
    run_cmd([lfortran, "--fast", "-flto", mod_f90, main_f90, "-o", exe_fast], cwd=workdir)
    check_exe_output(exe_fast, workdir)

    # 8h. macOS without MACOSX_DEPLOYMENT_TARGET (verifies darwin -> macosx triple normalization)
    if sys.platform == "darwin":
        env_no_mdt = dict(os.environ)
        env_no_mdt.pop("MACOSX_DEPLOYMENT_TARGET", None)
        exe_no_mdt = os.path.join(workdir, "exe_no_mdt")
        run_cmd(
            [lfortran, "-flto", mod_f90, main_f90, "-o", exe_no_mdt],
            cwd=workdir,
            env=env_no_mdt,
        )
        check_exe_output(exe_no_mdt, workdir)

    return 0


if __name__ == "__main__":
    sys.exit(main())
