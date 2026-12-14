#!/usr/bin/env python3
"""Check built-in ELF LLD toolchain discovery from PATH and the installation.

Verifies that when CONDA_PREFIX is unset, empty, or points to an environment
without GCC (such as a Pixi global tool trampoline), discover_elf_toolchain
falls back to prefixes derived from `<prefix>/bin` entries on PATH, and uses
the discovered prefix's `lib` directory for library search and rpath.
"""

import argparse
import glob
import os
import shutil
import subprocess
import sys
import tempfile


HELLO_SRC = """\
program hello_lld
    implicit none
    print *, "hello from lld"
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


def has_crtbegin(prefix):
    gcc_dir = os.path.join(prefix, "lib", "gcc")
    if not os.path.isdir(gcc_dir):
        return False
    for name in ("crtbeginS.o", "crtbegin.o"):
        if glob.glob(os.path.join(gcc_dir, "*", "*", name)):
            return True
    return False


def find_gcc_prefix():
    candidates = []
    for var in ("CONDA_PREFIX", "PREFIX"):
        val = os.environ.get(var)
        if val:
            candidates.append(val.rstrip("/") or "/")
    for entry in os.environ.get("PATH", "").split(os.pathsep):
        entry = entry.rstrip("/")
        if os.path.isabs(entry) and os.path.basename(entry) == "bin":
            parent = os.path.dirname(entry)
            if parent and parent != "/":
                candidates.append(parent)
    candidates.extend(["/usr/local", "/usr"])
    for prefix in candidates:
        if has_crtbegin(prefix):
            return prefix
    return None


def make_fake_prefix(base_dir, real_prefix):
    fake_prefix = os.path.join(base_dir, "path_toolchain_prefix")
    os.makedirs(os.path.join(fake_prefix, "bin"))
    os.makedirs(os.path.join(fake_prefix, "lib64"))
    os.symlink(os.path.join(real_prefix, "lib"), os.path.join(fake_prefix, "lib"))
    real_gcc_dir = os.path.join(real_prefix, "lib", "gcc")
    for name in os.listdir(real_gcc_dir):
        triple_dir = os.path.join(real_prefix, name)
        if os.path.isdir(triple_dir):
            os.symlink(triple_dir, os.path.join(fake_prefix, name))
    return fake_prefix


def base_env():
    env = os.environ.copy()
    env.pop("PREFIX", None)
    env.pop("LFORTRAN_LINKER", None)
    env.pop("LFORTRAN_LINKER_PATH", None)
    env.pop("LD_LIBRARY_PATH", None)
    return env


def check_link_and_run(lfortran, cwd, src, exe_name, env, fake_prefix, label):
    failures = []
    exe = os.path.join(cwd, exe_name)
    p = run_cmd(
        [lfortran, "--no-color", "-v", "--linker=lld", src, "-o", exe],
        cwd,
        env=env,
    )
    if p.returncode != 0:
        failures.append(f"{label}: compile failed ({p.returncode}):\n{p.stdout}")
        return failures

    expected_gcc = os.path.join(fake_prefix, "lib", "gcc") + os.sep
    expected_lib = os.path.join(fake_prefix, "lib")
    expected_lib64 = os.path.join(fake_prefix, "lib64")
    if expected_gcc not in p.stdout:
        failures.append(
            f"{label}: expected crtbegin under {expected_gcc} in verbose link output:\n{p.stdout}"
        )
    for lib_dir in (expected_lib, expected_lib64):
        if f"-L{lib_dir}" not in p.stdout:
            failures.append(
                f"{label}: expected -L{lib_dir} in verbose link output:\n{p.stdout}"
            )
        if f"-rpath {lib_dir}" not in p.stdout:
            failures.append(
                f"{label}: expected -rpath {lib_dir} in verbose link output:\n{p.stdout}"
            )
        if f"-rpath-link {lib_dir}" not in p.stdout:
            failures.append(
                f"{label}: expected -rpath-link {lib_dir} in verbose link output:\n{p.stdout}"
            )
    if "-rpath /lib " in p.stdout:
        failures.append(
            f"{label}: unexpected '-rpath /lib' from empty CONDA_PREFIX:\n{p.stdout}"
        )

    r = run_cmd([exe], cwd, env=env)
    if r.returncode != 0 or "hello from lld" not in r.stdout:
        failures.append(f"{label}: run failed ({r.returncode}):\n{r.stdout}")
    return failures


def check_installed_link(binary, cwd, src, exe, env, prefix):
    p = run_cmd([binary, "--no-color", "-v", src, "-o", exe], cwd, env)
    if p.returncode != 0:
        return f"{binary}: default link failed ({p.returncode}):\n{p.stdout}"
    # A complete host toolchain wins. Check the actual search order even
    # on those machines, where a missing fallback would still link.
    expected = f"ELF toolchain prefixes: /usr/local /usr {prefix}"
    if expected not in p.stdout.splitlines():
        return f"{binary}: wrong toolchain search order:\n{p.stdout}"
    if not any(has_crtbegin(host) for host in ("/usr/local", "/usr")):
        if f"{prefix}/lib/gcc/" not in p.stdout:
            return f"{binary}: did not link with the installed GCC:\n{p.stdout}"


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lfortran", required=True)
    parser.add_argument("--workdir", required=True)
    args = parser.parse_args()

    real_prefix = find_gcc_prefix()
    if real_prefix is None:
        print("Skipping: no GCC prefix found in environment")
        return 77

    lfortran = os.path.abspath(args.lfortran)
    workdir = os.path.abspath(args.workdir)
    os.makedirs(workdir, exist_ok=True)

    failures = []
    with tempfile.TemporaryDirectory(dir=workdir) as cwd:
        src = os.path.join(cwd, "hello_lld.f90")
        with open(src, "w") as f:
            f.write(HELLO_SRC)

        fake_prefix = make_fake_prefix(cwd, real_prefix)
        fake_bin = os.path.join(fake_prefix, "bin")
        empty_conda = os.path.join(cwd, "empty_conda")
        os.makedirs(empty_conda)

        # Case 1: CONDA_PREFIX points to an environment without GCC (e.g. Pixi
        # global trampoline), while the real toolchain prefix's bin is on PATH.
        env1 = base_env()
        env1["CONDA_PREFIX"] = empty_conda
        env1["PATH"] = fake_bin + os.pathsep + env1.get("PATH", "")
        failures += check_link_and_run(
            lfortran, cwd, src, "hello_trampoline", env1, fake_prefix,
            "clobbered CONDA_PREFIX",
        )

        # Case 2: empty CONDA_PREFIX and PATH entry with trailing slash and
        # empty `::` segment.
        env2 = base_env()
        env2["CONDA_PREFIX"] = ""
        env2["PATH"] = fake_bin + "//" + os.pathsep + os.pathsep + env2.get("PATH", "")
        failures += check_link_and_run(
            lfortran, cwd, src, "hello_trailing_slash", env2, fake_prefix,
            "empty CONDA_PREFIX + trailing slash PATH",
        )

        # A symlink to the build tree would still resolve to src/bin.
        fake_prefix = os.path.realpath(fake_prefix)
        driver = os.path.join(fake_prefix, "bin", "lfortran")
        shutil.copy2(lfortran, driver)
        alias = os.path.join(cwd, "lf")
        os.symlink(driver, alias)
        env = base_env()
        env.pop("CONDA_PREFIX", None)
        env["PATH"] = cwd
        env["LFORTRAN_RUNTIME_LIBRARY_DIR"] = os.path.join(
            os.path.dirname(lfortran), "..", "runtime"
        )
        for name, binary in (("absolute", driver), ("symlink", "lf")):
            exe = os.path.join(cwd, "hello_" + name)
            failure = check_installed_link(binary, cwd, src, exe, env, fake_prefix)
            if failure:
                failures.append(failure)
                continue
            r = run_cmd([exe], cwd, env)
            if r.returncode != 0 or "hello from lld" not in r.stdout:
                failures.append(f"{exe}: run failed ({r.returncode}):\n{r.stdout}")

    if failures:
        for msg in failures:
            print("FAIL:", msg, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
