#!/usr/bin/env python3
"""Check OpenMP runtime library discovery and linking options.

Verifies that:
1. `--openmp` links and runs without `--openmp-lib-dir` when `libomp` is
   discoverable in the environment.
2. `LFORTRAN_OPENMP_LIB_DIR` is used when `--openmp-lib-dir` is not passed.
3. `--openmp-lib-dir` takes precedence over `LFORTRAN_OPENMP_LIB_DIR`.
4. A foreign `liblfortran_runtime` in the discovered OpenMP directory is not
   linked instead of LFortran's own runtime.
5. External `--linker=gcc` works with `--openmp` on the LLVM backend.
6. Link failures with `--openmp` print a tip mentioning `--openmp-lib-dir`
   and `LFORTRAN_OPENMP_LIB_DIR`.
"""

import argparse
import glob
import os
import shutil
import subprocess
import sys
import tempfile


HELLO_OMP_SRC = """\
program hello_omp
    use omp_lib
    implicit none
    integer :: n
    n = 0
    !$omp parallel
    !$omp atomic
    n = n + 1
    !$omp end parallel
    if (n < 1) error stop 1
    print *, "ok", n
end program
"""


def run_cmd(cmd, cwd, env=None):
    return subprocess.run(
        cmd,
        cwd=cwd,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        universal_newlines=True,
    )


def find_libomp_dir():
    candidates = []
    for var in ("LFORTRAN_OPENMP_LIB_DIR",):
        val = os.environ.get(var)
        if val:
            candidates.append(val)
    omp_root = os.environ.get("OpenMP_ROOT")
    if omp_root:
        candidates.append(os.path.join(omp_root, "lib"))
        candidates.append(os.path.join(omp_root, "lib64"))
    conda_prefix = os.environ.get("CONDA_PREFIX")
    if conda_prefix:
        candidates.append(os.path.join(conda_prefix, "lib"))
    if sys.platform == "darwin":
        candidates.extend([
            "/opt/homebrew/opt/libomp/lib",
            "/usr/local/opt/libomp/lib",
            "/opt/local/lib/libomp",
        ])
    else:
        candidates.extend([
            "/usr/lib/x86_64-linux-gnu",
            "/usr/lib/aarch64-linux-gnu",
            "/usr/lib64",
            "/usr/lib",
            "/usr/local/lib",
        ])

    lib_names = ("libomp.dylib", "libomp.a") if sys.platform == "darwin" else ("libomp.so", "libomp.a")
    for d in candidates:
        if not os.path.isdir(d):
            continue
        for name in lib_names:
            if os.path.exists(os.path.join(d, name)):
                return d
    return None


def base_env():
    env = os.environ.copy()
    env.pop("LFORTRAN_OPENMP_LIB_DIR", None)
    # Keep LFORTRAN_LINKER and LFORTRAN_LINKER_PATH: they configure the
    # platform's linker driver (on macOS, /usr/bin so that Apple's clang
    # matches the SDK linker; with LLVM 7 and 8 on Linux, gcc, because the
    # environment's clang cannot find the C runtime). The discovered libomp
    # directory must work with whichever driver links.
    return env


def test_default_discovery(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_omp.f90")
        exe = os.path.join(cwd, "hello_omp")
        with open(src, "w") as f:
            f.write(HELLO_OMP_SRC)

        p = run_cmd([lfortran, "--no-color", "--openmp", src, "-o", exe], cwd, env=base_env())
        if p.returncode != 0:
            failures.append(f"default discovery compile failed ({p.returncode}):\n{p.stdout}")
            return failures

        r = run_cmd([exe], cwd, env=base_env())
        if r.returncode != 0 or "ok" not in r.stdout:
            failures.append(f"default discovery run failed ({r.returncode}):\n{r.stdout}")
    return failures


def test_env_var_and_cli_precedence(lfortran, workdir, real_omp_dir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_omp.f90")
        with open(src, "w") as f:
            f.write(HELLO_OMP_SRC)

        # Create a distinct directory with symlinks to libomp* so we can verify
        # LFORTRAN_OPENMP_LIB_DIR is actually picked up.
        custom_dir = os.path.join(cwd, "custom_omp_lib")
        os.makedirs(custom_dir)
        for path in glob.glob(os.path.join(real_omp_dir, "libomp*")):
            os.symlink(path, os.path.join(custom_dir, os.path.basename(path)))

        # 1. LFORTRAN_OPENMP_LIB_DIR is used when --openmp-lib-dir is omitted.
        env = base_env()
        env["LFORTRAN_OPENMP_LIB_DIR"] = custom_dir
        exe_env = os.path.join(cwd, "hello_env")
        p = run_cmd([lfortran, "--no-color", "-v", "--openmp", src, "-o", exe_env], cwd, env=env)
        if p.returncode != 0:
            failures.append(f"LFORTRAN_OPENMP_LIB_DIR compile failed ({p.returncode}):\n{p.stdout}")
        else:
            if f"-L{custom_dir}" not in p.stdout and f"-L'{custom_dir}'" not in p.stdout:
                failures.append(
                    f"expected -L{custom_dir} in verbose link output for LFORTRAN_OPENMP_LIB_DIR:\n{p.stdout}"
                )
            r = run_cmd([exe_env], cwd, env=base_env())
            if r.returncode != 0 or "ok" not in r.stdout:
                failures.append(f"LFORTRAN_OPENMP_LIB_DIR run failed ({r.returncode}):\n{r.stdout}")

        # 2. --openmp-lib-dir overrides LFORTRAN_OPENMP_LIB_DIR.
        bogus_dir = os.path.join(cwd, "nonexistent_omp_dir")
        env2 = base_env()
        env2["LFORTRAN_OPENMP_LIB_DIR"] = bogus_dir
        exe_cli = os.path.join(cwd, "hello_cli")
        p2 = run_cmd(
            [
                lfortran,
                "--no-color",
                "-v",
                "--openmp",
                f"--openmp-lib-dir={custom_dir}",
                src,
                "-o",
                exe_cli,
            ],
            cwd,
            env=env2,
        )
        if p2.returncode != 0:
            failures.append(f"--openmp-lib-dir override compile failed ({p2.returncode}):\n{p2.stdout}")
        else:
            if bogus_dir in p2.stdout:
                failures.append(
                    f"LFORTRAN_OPENMP_LIB_DIR ({bogus_dir}) should be overridden by --openmp-lib-dir:\n{p2.stdout}"
                )
            if f"-L{custom_dir}" not in p2.stdout and f"-L'{custom_dir}'" not in p2.stdout:
                failures.append(
                    f"expected -L{custom_dir} in verbose link output for --openmp-lib-dir:\n{p2.stdout}"
                )
            r2 = run_cmd([exe_cli], cwd, env=base_env())
            if r2.returncode != 0 or "ok" not in r2.stdout:
                failures.append(f"--openmp-lib-dir override run failed ({r2.returncode}):\n{r2.stdout}")
    return failures


def test_foreign_runtime_in_openmp_dir(lfortran, workdir, real_omp_dir):
    # Another LFortran's runtime in the discovered OpenMP library directory
    # must not replace the compiler's own runtime (dynamic or --static).
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_omp.f90")
        with open(src, "w") as f:
            f.write(HELLO_OMP_SRC)

        custom_dir = os.path.join(cwd, "omp_with_foreign_runtime")
        os.makedirs(custom_dir)
        for path in glob.glob(os.path.join(real_omp_dir, "libomp*")):
            os.symlink(path, os.path.join(custom_dir, os.path.basename(path)))

        shared_name = (
            "liblfortran_runtime.dylib"
            if sys.platform == "darwin"
            else "liblfortran_runtime.so"
        )
        with open(os.path.join(custom_dir, shared_name), "w") as f:
            f.write("foreign shared runtime\n")
        with open(os.path.join(custom_dir, "liblfortran_runtime_static.a"), "w") as f:
            f.write("foreign static runtime\n")

        env = base_env()
        env["LFORTRAN_OPENMP_LIB_DIR"] = custom_dir

        exe = os.path.join(cwd, "hello_foreign_rt")
        p = run_cmd([lfortran, "--no-color", "-v", "--openmp", src, "-o", exe], cwd, env=env)
        if p.returncode != 0:
            failures.append(
                f"foreign runtime in OpenMP dir (dynamic) compile failed ({p.returncode}):\n{p.stdout}"
            )
        else:
            r = run_cmd([exe], cwd, env=base_env())
            if r.returncode != 0 or "ok" not in r.stdout:
                failures.append(
                    f"foreign runtime in OpenMP dir (dynamic) run failed ({r.returncode}):\n{r.stdout}"
                )

        if sys.platform == "darwin" and "ld64.lld" in p.stdout:
            exe_static = os.path.join(cwd, "hello_foreign_rt_static")
            ps = run_cmd(
                [lfortran, "--no-color", "-v", "--openmp", "--static", src, "-o", exe_static],
                cwd,
                env=env,
            )
            if ps.returncode != 0:
                failures.append(
                    f"foreign runtime in OpenMP dir (--static) compile failed ({ps.returncode}):\n{ps.stdout}"
                )
            else:
                rs = run_cmd([exe_static], cwd, env=base_env())
                if rs.returncode != 0 or "ok" not in rs.stdout:
                    failures.append(
                        f"foreign runtime in OpenMP dir (--static) run failed ({rs.returncode}):\n{rs.stdout}"
                    )
    return failures


def test_gcc_linker(lfortran, workdir):
    if shutil.which("gcc") is None:
        return []
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_omp.f90")
        exe = os.path.join(cwd, "hello_gcc")
        with open(src, "w") as f:
            f.write(HELLO_OMP_SRC)

        p = run_cmd(
            [lfortran, "--no-color", "--openmp", "--linker=gcc", src, "-o", exe],
            cwd,
            env=base_env(),
        )
        if p.returncode != 0:
            failures.append(f"--linker=gcc with --openmp compile failed ({p.returncode}):\n{p.stdout}")
            return failures

        r = run_cmd([exe], cwd, env=base_env())
        if r.returncode != 0 or "ok" not in r.stdout:
            failures.append(f"--linker=gcc with --openmp run failed ({r.returncode}):\n{r.stdout}")
    return failures


def test_linker_failure_tip(lfortran, workdir):
    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_omp.f90")
        exe = os.path.join(cwd, "hello_fail")
        with open(src, "w") as f:
            f.write(HELLO_OMP_SRC)

        p = run_cmd(
            [
                lfortran,
                "--no-color",
                "--openmp",
                "-lnonexistent_lfortran_openmp_test_lib",
                src,
                "-o",
                exe,
            ],
            cwd,
            env=base_env(),
        )
        if p.returncode == 0:
            failures.append("expected link failure with nonexistent library, but succeeded")
            return failures
        if "--openmp-lib-dir" not in p.stdout or "LFORTRAN_OPENMP_LIB_DIR" not in p.stdout:
            failures.append(
                f"expected OpenMP linker tip mentioning --openmp-lib-dir and LFORTRAN_OPENMP_LIB_DIR:\n{p.stdout}"
            )
    return failures


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()

    real_omp_dir = find_libomp_dir()
    if real_omp_dir is None:
        print("Skipping: libomp not found in environment")
        return 77

    lfortran = os.path.abspath(args.lfortran)
    workdir = os.path.abspath(args.workdir)
    os.makedirs(workdir, exist_ok=True)
    failures = []
    failures += test_default_discovery(lfortran, workdir)
    failures += test_env_var_and_cli_precedence(lfortran, workdir, real_omp_dir)
    failures += test_foreign_runtime_in_openmp_dir(lfortran, workdir, real_omp_dir)
    failures += test_gcc_linker(lfortran, workdir)
    failures += test_linker_failure_tip(lfortran, workdir)

    if failures:
        for msg in failures:
            print("FAIL:", msg, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
