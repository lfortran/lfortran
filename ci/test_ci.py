#!/usr/bin/env python3

import gzip
import importlib.util
import io
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import tarfile
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import call, patch


ROOT = Path(__file__).resolve().parent.parent
INTEGRATION = ROOT / "integration_tests"
# Pinned to a release commit; every use must name the same one.
CCACHE_ACTION = ("uses: hendrikmuhs/ccache-action@"
                 "f09c25b45002a07be2955cbe52e8cee55643f89d # v1.2.24\n")


class SmokeSelectionTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.workspace = tempfile.TemporaryDirectory(prefix="lfortran-ci-tests-")
        cls.addClassCleanup(cls.workspace.cleanup)
        cls.directory = Path(cls.workspace.name).resolve()
        cls.bin = cls.directory / "bin"
        cls.bin.mkdir()
        # Configure-time backends must select tests before invoking the compiler.
        compiler = cls.bin / "lfortran"
        compiler.write_text(
            f"#!{sys.executable}\n"
            "import json, os, sys\n"
            "with open(os.environ['CI_COMPILER_LOG'], 'a') as log:\n"
            "    log.write(json.dumps(sys.argv[1:]) + '\\n')\n"
        )
        compiler.chmod(0o755)
        # The lean backend finds elan when it is configured, and runs it only
        # when its tests are built.
        elan = cls.bin / "elan"
        elan.write_text(f"#!{sys.executable}\nimport sys\nsys.exit(1)\n")
        elan.chmod(0o755)
        cls.configurations = {}
        cls.targets = {}

    def configure(self, backend, smoke=True, flags=()):
        key = (backend, smoke, flags)
        if key not in self.configurations:
            build = Path(tempfile.mkdtemp(prefix="build-", dir=self.directory))
            compiler_log = build.with_suffix(".jsonl")
            env = dict(os.environ)
            env["PATH"] = str(self.bin) + os.pathsep + env["PATH"]
            env["FC"] = str(self.bin / "lfortran")
            env["CI_COMPILER_LOG"] = str(compiler_log)
            command = [
                "cmake", "-S", str(INTEGRATION), "-B", str(build),
                f"-DCURRENT_BINARY_DIR={build}",
                f"-DLFORTRAN_BACKEND={backend}",
                f"-DLFORTRAN_SMOKE={'ON' if smoke else 'OFF'}",
                "-DCMAKE_Fortran_COMPILER_WORKS=ON",
                "-DCMAKE_Fortran_COMPILER_FORCED=ON",
                *flags,
            ]
            result = subprocess.run(command, cwd=build, env=env, capture_output=True, text=True)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            result = subprocess.run(
                ["ctest", "--show-only=json-v1"], cwd=build,
                capture_output=True, text=True,
            )
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            names = {test["name"] for test in json.loads(result.stdout)["tests"]}
            calls = [json.loads(line) for line in compiler_log.read_text().splitlines()]
            targets = (build / "CMakeFiles/TargetDirectories.txt").read_text()
            self.targets[key] = {Path(line).name.removesuffix(".dir")
                                 for line in targets.splitlines()}
            self.configurations[key] = (names, calls)
        return self.configurations[key]

    def test_manifest_names_are_registered_and_unique(self):
        source = (INTEGRATION / "CMakeLists.txt").read_text()
        registered = set(re.findall(r"(?:RUN|COMPILE)\(\s*NAME\s+([^\s)]+)", source))
        manifest = re.sub(r"#.*", "", (INTEGRATION / "smoke_tests.cmake").read_text())
        names = manifest.split("set(LFORTRAN_SMOKE_TESTS", 1)[1].rsplit(")", 1)[0].split()
        self.assertEqual(len(names), len(set(names)))
        self.assertFalse(set(names) - registered, set(names) - registered)

    def test_llvm_smoke_is_bounded_and_full_remains_full(self):
        smoke, _ = self.configure("llvm")
        full, _ = self.configure("llvm", smoke=False)
        self.assertGreaterEqual(len(smoke), 200)
        self.assertLessEqual(len(smoke), 300)
        self.assertGreater(len(full), 4000)
        self.assertLess(smoke, full)
        self.assertTrue({
            "program_cmake_01", "arrays_28", "derived_types_01",
            "finalization_01", "bindc_iso_fb_01", "read_94",
            "preprocessor_define_equals", "fixed_form_module_01",
        } <= smoke)

    def test_gpu_smoke_keeps_a_capability_check(self):
        expected = {
            "gpu_metal_01", "gpu_metal_02", "gpu_metal_03",
            "gpu_scalar_reduction_actual_01",
        }
        for backend in ("metal", "cuda", "cuda_cpu"):
            with self.subTest(backend=backend):
                smoke, _ = self.configure(backend)
                full, _ = self.configure(backend, smoke=False)
                self.assertTrue(expected <= smoke, smoke)
                self.assertLess(len(smoke), 20)
                self.assertGreater(len(full), 300)

    def test_lean_backend_selects_its_label_or_the_one_given(self):
        labeled, _ = self.configure("lean", smoke=False)
        self.assertIn("stop_01", labeled)
        self.assertNotIn("abort_01", labeled)
        # Trying the tests of the llvm label: the others are selected too,
        # and a test with several sources is left out, as lean translates one.
        tried, _ = self.configure("lean", smoke=False,
                                  flags=("-DLFORTRAN_SELECT_LABEL=llvm",))
        self.assertTrue(labeled <= tried)
        self.assertIn("abort_01", tried)
        self.assertNotIn("intrinsics_483", tried)
        self.assertGreater(len(tried), 10 * len(labeled))

    def test_option_suffixes_do_not_change_selection(self):
        names, _ = self.configure("llvm", flags=(
            "-DFAST=ON", "-DSTD_F23=ON", "-DLLVM_GOC=ON", "-DDETECT_LEAKS=ON",
        ))
        self.assertIn("expr_02_STD_F23_LLVM_GOC_DETECT_LEAKS_FAST", names)
        self.assertGreaterEqual(len(names), 200)
        self.assertLessEqual(len(names), 300)

    def test_excluded_tests_are_removed_in_every_mode(self):
        excluded = {"expr_02", "arrays_28"}
        exclude = "-DLFORTRAN_EXCLUDE_TESTS=" + ";".join(sorted(excluded))
        suffixes = r"(_STD_F23|_LLVM_GOC|_DETECT_LEAKS|_FAST)*$"
        for flags in ((), ("-DFAST=ON", "-DSTD_F23=ON")):
            with self.subTest(flags=flags):
                full, _ = self.configure("llvm", flags=flags)
                names, _ = self.configure("llvm", flags=(*flags, exclude))
                removed = {n for n in full if re.sub(suffixes, "", n) in excluded}
                self.assertEqual(len(removed), len(excluded))
                self.assertEqual(names, full - removed)

    def test_full_suite_exclusion_covers_run_and_compile(self):
        # COMPILE tests create a target, not a ctest test.
        compiled = "character_len_of_function_12614"
        flags = (f"-DLFORTRAN_EXCLUDE_TESTS=real128_intrinsic_math_01;{compiled}",)
        full, _ = self.configure("llvm", smoke=False)
        names, _ = self.configure("llvm", smoke=False, flags=flags)
        self.assertEqual(names, full - {"real128_intrinsic_math_01"})
        target = f"{compiled}_lfortran"
        self.assertIn(target, self.targets[("llvm", False, ())])
        self.assertNotIn(target, self.targets[("llvm", False, flags)])

    def test_excluded_configure_time_tests_are_not_compiled(self):
        selected, _ = self.configure("wasm")
        name = sorted(selected)[0]
        names, calls = self.configure(
            "wasm", flags=(f"-DLFORTRAN_EXCLUDE_TESTS={name}",))
        compiled = [args for args in calls if any(arg.endswith(".f90") for arg in args)]
        self.assertEqual(names, selected - {name})
        self.assertEqual(len(compiled), len(names))

    def test_unregistered_excluded_test_is_an_error(self):
        with self.assertRaisesRegex(AssertionError,
                "Excluded test is not registered: 'no_such_test_01'"):
            self.configure("llvm", flags=(
                "-DLFORTRAN_EXCLUDE_TESTS=expr_02;no_such_test_01",))

    def test_empty_selection_is_an_error(self):
        with self.assertRaisesRegex(AssertionError, "No smoke tests selected"):
            self.configure("missing_backend")

    def test_configure_time_compilation_is_filtered(self):
        for backend in ("wasm", "llvmImplicit"):
            with self.subTest(backend=backend):
                selected, calls = self.configure(backend)
                full, full_calls = self.configure(backend, smoke=False)
                compiled = [
                    args for args in calls
                    if any(arg.endswith(".f90") for arg in args)
                ]
                full_compiled = [
                    args for args in full_calls
                    if any(arg.endswith(".f90") for arg in args)
                ]
                self.assertEqual(len(compiled), len(selected))
                self.assertEqual(len(full_compiled), len(full))
                self.assertTrue(selected <= full)
                if backend == "wasm":
                    self.assertLess(len(compiled), len(full_compiled))

    def test_small_backend_coverage_is_nonempty(self):
        for backend in ("llvm2", "llvm_rtlib", "llvm_integer_8", "llvm_nopragma",
                        "llvm_submodule", "llvm_single_invocation", "mlir",
                        "llvm_wasm", "llvm_wasm_emcc"):
            with self.subTest(backend=backend):
                names, _ = self.configure(backend)
                self.assertTrue(names)


class MacOSEnvironmentTests(unittest.TestCase):
    def test_platform_environment_is_the_pixi_environment(self):
        source = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        self.assertNotIn("micromamba", source)
        setup = source.split("uses: prefix-dev/setup-pixi@", 1)[1]
        setup = setup.split("\n    - name:", 1)[0]
        self.assertIn("environments: llvm${{ inputs.llvm-version }}\n", setup)
        self.assertIn("activate-environment: llvm${{ inputs.llvm-version }}\n", setup)

    def test_compatibility_jobs_activate_their_llvm_environment(self):
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        self.assertNotIn("micromamba", source)
        self.assertEqual(source.count("uses: prefix-dev/setup-pixi@"), 1)
        setup = source.split("uses: prefix-dev/setup-pixi@", 1)[1].split("\n\n", 1)[0]
        self.assertIn("environments: llvm${{ matrix.llvm-version }}\n", setup)
        self.assertIn("activate-environment: llvm${{ matrix.llvm-version }}\n", setup)
        # ccache-action uses the sccache of the activated environment.
        self.assertLess(source.index("uses: prefix-dev/setup-pixi@"),
                        source.index("uses: hendrikmuhs/ccache-action@"))

    def checker(self):
        spec = importlib.util.spec_from_file_location(
            "check_macos_environment", ROOT / "ci/check_macos_environment.py"
        )
        checker = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(checker)
        return checker

    def tools(self, directory):
        prefix = directory.resolve() / "env"
        (prefix / "bin").mkdir(parents=True)
        for name in ("cmake", "ctest", "cpack"):
            (prefix / "bin" / name).write_text("fixture executable\n")
        return prefix

    def test_private_copies_are_accepted(self):
        with tempfile.TemporaryDirectory() as workspace:
            prefix = self.tools(Path(workspace))
            paths = self.checker().private_tools(prefix)
            self.assertEqual(paths, [prefix / "bin" / name
                                    for name in ("cmake", "ctest", "cpack")])

    def test_cache_hardlink_is_rejected(self):
        with tempfile.TemporaryDirectory() as workspace:
            directory = Path(workspace)
            prefix = self.tools(directory)
            cache = directory / "package-cache"
            cache.mkdir()
            tool = prefix / "bin/ctest"
            os.link(tool, cache / "ctest")
            self.assertEqual(tool.stat().st_nlink, 2)
            with self.assertRaisesRegex(RuntimeError, "hard-linked"):
                self.checker().private_tools(prefix)
            tool.unlink()
            shutil.copy2(cache / "ctest", tool)
            self.assertEqual(tool.stat().st_nlink, 1)
            self.assertEqual(len(self.checker().private_tools(prefix)), 3)

    @unittest.skipIf(os.name == "nt", "symlink creation requires Windows privileges")
    def test_symlink_outside_environment_is_rejected(self):
        with tempfile.TemporaryDirectory() as workspace:
            directory = Path(workspace)
            prefix = self.tools(directory)
            cached = directory / "cached-ctest"
            tool = prefix / "bin/ctest"
            tool.rename(cached)
            tool.symlink_to(cached)
            with self.assertRaisesRegex(RuntimeError, "outside"):
                self.checker().private_tools(prefix)

    def test_missing_tool_is_rejected(self):
        with tempfile.TemporaryDirectory() as workspace:
            prefix = self.tools(Path(workspace))
            (prefix / "bin/ctest").unlink()
            with self.assertRaisesRegex(RuntimeError, "missing"):
                self.checker().private_tools(prefix)

    def test_all_versions_are_probed_and_failures_propagate(self):
        checker = self.checker()
        with tempfile.TemporaryDirectory() as workspace:
            prefix = self.tools(Path(workspace))
            with patch.object(checker.subprocess, "run") as run:
                checker.check_environment(prefix)
            self.assertEqual(run.call_args_list, [
                call([str(prefix / "bin" / name), "--version"], check=True)
                for name in ("cmake", "ctest", "cpack")
            ])
            with patch.object(checker.subprocess, "run",
                              side_effect=subprocess.CalledProcessError(7, "ctest")):
                with self.assertRaises(subprocess.CalledProcessError):
                    checker.check_environment(prefix)

    def test_verification_runs_after_installation_and_before_build(self):
        source = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        check = source.index("python ci/check_macos_environment.py")
        self.assertGreater(check, source.index("uses: prefix-dev/setup-pixi@"))
        self.assertLess(check, source.index("- name: Build (Linux / macOS)"))
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        check = source.index("python ci/check_macos_environment.py")
        self.assertGreater(check, source.index("uses: prefix-dev/setup-pixi@"))
        self.assertLess(check, source.index("      - name: Build\n"))


class RunnerTests(unittest.TestCase):
    def test_quick_has_no_status_aggregate(self):
        # Branch protection requires every Quick job directly. Repository
        # variables are not passed to PRs from forks, so a vars-gated
        # aggregate cannot be switched off for PRs.
        source = (ROOT / ".github/workflows/Quick-Checks-CI.yml").read_text()
        self.assertNotIn("quick_status", source)
        self.assertNotIn("name: Build LFortran to WASM and Upload", source)
        self.assertNotIn("vars.", source)

    def test_smoke_flag_reaches_cmake_before_build_and_ctest(self):
        spec = importlib.util.spec_from_file_location(
            "integration_runner", INTEGRATION / "run_tests.py"
        )
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        for smoke in (False, True):
            with self.subTest(smoke=smoke), \
                    tempfile.TemporaryDirectory() as build_dir, \
                    patch.object(runner, "BUILD_DIR", Path(build_dir)), \
                    patch.object(runner, "run_cmd") as command:
                runner.run_test("llvm", "lf", smoke=smoke)
                commands = [call.args[0] for call in command.call_args_list]
                configure = next(cmd for cmd in commands if " cmake " in cmd)
                self.assertEqual("-DLFORTRAN_SMOKE=ON" in configure, smoke)
                self.assertEqual("--no-tests=error" in commands[-1], smoke)
                self.assertLess(commands.index(configure), commands.index("make -j8"))

    def test_exclude_option_reaches_cmake_configure(self):
        spec = importlib.util.spec_from_file_location(
            "integration_runner", INTEGRATION / "run_tests.py"
        )
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        with patch.object(sys, "argv", ["run_tests.py", "--exclude", "a_01", "-f",
                                        "--exclude", "b_02"]):
            exclude = runner.get_args().exclude
        self.assertEqual(exclude, ["a_01", "b_02"])
        for exclude in ([], ["a_01", "b_02"]):
            with self.subTest(exclude=exclude), \
                    tempfile.TemporaryDirectory() as build_dir, \
                    patch.object(runner, "BUILD_DIR", Path(build_dir)), \
                    patch.object(runner, "run_cmd") as command:
                runner.run_test("llvm", "lf", exclude=exclude)
                commands = [call.args[0] for call in command.call_args_list]
                configure = next(cmd for cmd in commands if " cmake " in cmd)
                if exclude:
                    self.assertIn(shlex.quote("-DLFORTRAN_EXCLUDE_TESTS=a_01;b_02"), configure)
                else:
                    self.assertNotIn("LFORTRAN_EXCLUDE_TESTS", configure)

    def test_select_label_reaches_cmake_configure(self):
        spec = importlib.util.spec_from_file_location(
            "integration_runner", INTEGRATION / "run_tests.py"
        )
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        with patch.object(sys, "argv", ["run_tests.py", "-b", "lean",
                                        "--select-label", "llvm"]):
            self.assertEqual(runner.get_args().select_label, "llvm")
        for select_label in (None, "llvm"):
            with self.subTest(select_label=select_label), \
                    tempfile.TemporaryDirectory() as build_dir, \
                    patch.object(runner, "BUILD_DIR", Path(build_dir)), \
                    patch.object(runner, "run_cmd") as command:
                runner.run_test("lean", "lf", select_label=select_label)
                configure = next(call.args[0] for call in command.call_args_list
                                 if " cmake " in call.args[0])
                self.assertEqual("-DLFORTRAN_SELECT_LABEL=llvm" in configure,
                                 select_label == "llvm")

    def test_keep_going_builds_the_rest_and_runs_every_test(self):
        spec = importlib.util.spec_from_file_location(
            "integration_runner", INTEGRATION / "run_tests.py"
        )
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        for keep_going in (False, True):
            with self.subTest(keep_going=keep_going), \
                    tempfile.TemporaryDirectory() as build_dir, \
                    patch.object(runner, "BUILD_DIR", Path(build_dir)), \
                    patch.object(runner, "run_cmd") as command:
                runner.run_test("lean", "lf", keep_going=keep_going)
                commands = [call.args[0] for call in command.call_args_list]
                # Only the build may fail: configure and ctest are checked.
                checks = [call.kwargs.get("check", True)
                          for call in command.call_args_list]
                self.assertEqual(commands[1], "make -j8 -k" if keep_going else "make -j8")
                self.assertEqual(checks, [True, not keep_going, True])
                self.assertTrue(commands[-1].startswith("ctest -j8"))

    def test_reference_build_dir_keeps_writes_out_of_source(self):
        sys.path.insert(0, str(ROOT / "src/libasr"))
        try:
            from compiler_tester import tester
        finally:
            sys.path.pop(0)
        cwd = os.getcwd()
        with tempfile.TemporaryDirectory() as build_dir, \
                patch.object(tester, "OUTPUT_DIR", tester.OUTPUT_DIR):
            try:
                tester.use_build_dir(build_dir)
                build = Path(build_dir).resolve()
                self.assertEqual(Path(os.getcwd()).resolve(), build)
                # The x86 tests write an executable named `output`.
                self.assertEqual(tester.OUTPUT_DIR, "test_output")
                for name in ("tests", "integration_tests"):
                    self.assertEqual((build / name).resolve(), ROOT / name)
                self.assertTrue((build / "tests/../integration_tests").is_dir())
                out = tester.fixdir(f"{os.getcwd()}/a {ROOT}/tests/b".encode())
                self.assertEqual(out, b"$DIR/a $DIR/tests/b")
                # A rerun starts empty: an earlier run's module files must not
                # be read by a different compiler.
                (build / "stale.mod").write_text("")
                tester.use_build_dir(build_dir)
                self.assertFalse((build / "stale.mod").exists())
                self.assertEqual((build / "tests").resolve(), ROOT / "tests")
                # Any other non-empty directory is left alone.
                other = build / "other"
                other.mkdir()
                (other / "keep").write_text("")
                with self.assertRaises(SystemExit):
                    tester.use_build_dir(other)
                self.assertTrue((other / "keep").exists())
            finally:
                os.chdir(cwd)

    def test_require_llvm_checks_the_selected_compiler(self):
        sys.path.insert(0, str(ROOT / "src/libasr"))
        try:
            from compiler_tester import tester
        finally:
            sys.path.pop(0)
        with tempfile.TemporaryDirectory() as bin_dir:
            compiler = Path(bin_dir) / "lfortran"
            for version, ok in (("11.1.0", True), ("22.1.0", False),
                                ("none", False)):
                with self.subTest(version=version):
                    compiler.write_text(f"#!/bin/sh\necho 'LLVM: {version}'\n")
                    compiler.chmod(0o755)
                    with patch.dict(os.environ, {"PATH": bin_dir}):
                        if ok:
                            tester.check_llvm_version("lfortran", 11)
                        else:
                            with self.assertRaises(SystemExit):
                                tester.check_llvm_version("lfortran", 11)

    def test_reference_update_removes_only_unwritten_references(self):
        sys.path.insert(0, str(ROOT / "src/libasr"))
        try:
            from compiler_tester import tester
        finally:
            sys.path.pop(0)
        backends = ("asr", "tokens")
        written = {f"{b}-{t}.{ext}" for b in backends for t in ("a", "b")
                   for ext in ("json", "stdout")}
        fail = []

        def single_test(test, update_reference, specific_backends,
                        excluded_backends, **kwargs):
            self.assertTrue(update_reference)
            if fail:
                raise tester.RunException("failed")
            for b in backends:
                if (specific_backends and b not in specific_backends) or \
                        (excluded_backends and b in excluded_backends):
                    continue
                name = f"{b}-{test['filename']}"
                jo = output / f"{name}.json"
                jo.write_text("{}")
                (output / f"{name}.stdout").write_text("")
                tester.do_update_reference(
                    str(jo), str(reference / jo.name),
                    {"outfile": None, "stdout": f"{name}.stdout",
                     "stderr": None})

        cases = (([], written, False),
                 (["-s"], written, False),
                 ([], written | {"orphan.json"}, True),
                 (["-t", "a"], written | {"orphan.json"}, False),
                 (["-b", "tokens"], written | {"orphan.json"}, False),
                 (["--exclude-test", "b"], written | {"orphan.json"}, False),
                 (["--exclude-backend", "asr"], written | {"orphan.json"},
                  False),
                 (["--no-llvm"], written | {"orphan.json"}, False),
                 (["--skip-run-with-dbg"], written | {"orphan.json"}, False))
        for args, expected, failing in cases:
            with self.subTest(args=args, failing=failing), \
                    tempfile.TemporaryDirectory() as root:
                root = Path(root)
                reference = root / "tests/reference"
                output = root / "output"
                reference.mkdir(parents=True)
                output.mkdir()
                (root / "tests/tests.toml").write_text(
                    '[[test]]\nfilename = "a"\nasr = true\ntokens = true\n\n'
                    '[[test]]\nfilename = "b"\nasr = true\ntokens = true\n')
                for name in written | {"orphan.json"}:
                    (reference / name).write_text("old")
                fail[:] = [True] if failing else []
                with patch.object(tester, "ROOT_DIR", str(root)), \
                        patch.object(tester, "REFERENCE_DIR", str(reference)), \
                        patch.object(sys, "argv", ["run_tests.py", "-u"] + args):
                    if failing:
                        with self.assertRaises(tester.RunException):
                            tester.tester_main("LFortran", single_test, True)
                    else:
                        tester.tester_main("LFortran", single_test, True)
                self.assertEqual({p.name for p in reference.iterdir()},
                                 expected)

    def test_application_catalog_has_no_quick_subset(self):
        source = (ROOT / "ci/test_third_party_codes.sh").read_text()
        self.assertNotIn("--quick", source)
        definitions = source.split("while [[ $# -gt 0 ]]; do", 1)[0]
        sections = re.findall(r'^time_section "([^"]+)"', source, re.MULTILINE)
        script = definitions + "\nset +x\n"
        for section in sections:
            script += f'time_section "{section}" ":"\n'
        result = subprocess.run(["bash"], input=script, capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        selected = [
            line[len("##[group] "):] for line in result.stdout.splitlines()
            if line.startswith("##[group] ") and line != "##[group] Setup"
        ]
        self.assertEqual(selected, sections)


class MPITransportTests(unittest.TestCase):
    def test_linux_transports_are_shared_by_coarrays_and_applications(self):
        workflows = ROOT / ".github/workflows"
        marker = "      - name: Configure Linux MPI transports\n"
        for wf_name, commands in (
                ("Quick-Checks-CI.yml", ("ci/test_caffeine.sh",)),
                ("Compiler-Compatibility-CI.yml", ("ci/test_caffeine.sh", "ci/test_third_party_codes.sh"))):
            with self.subTest(workflow=wf_name):
                source = (workflows / wf_name).read_text()
                self.assertTrue(marker in source, f"Linux MPI transport setup is missing in {wf_name}")
                setup = source.split(marker, 1)[1].split("\n      - ", 1)[0]
                self.assertEqual(source.count("UCX_TLS="), 1)
                for command in commands:
                    self.assertLess(source.index(marker), source.index(command))
                with tempfile.TemporaryDirectory() as workspace:
                    github_env = Path(workspace) / "github-env"
                    script = setup.split("        run: ", 1)[1]
                    if script.startswith("|\n"):
                        script = script[2:]
                    result = subprocess.run(
                        ["bash", "-e", "-o", "pipefail"],
                        input=script,
                        env=dict(os.environ, GITHUB_ENV=str(github_env),
                                 UCX_TLS="all", OMPI_MCA_pml="cm", OMPI_MCA_btl="ofi,uct"),
                        capture_output=True, text=True,
                    )
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    configured = dict(
                        line.split("=", 1) for line in github_env.read_text().splitlines()
                    )
                    self.assertEqual(configured.get("UCX_TLS"), "tcp,sm,self")
                    for parameter, value in (("OMPI_MCA_pml", "ob1"),
                                             ("OMPI_MCA_btl", "tcp,sm,self")):
                        with self.subTest(parameter=parameter):
                            self.assertEqual(configured.get(parameter), value)
        exhaustive = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        call = exhaustive.split(
            "uses: ./.github/workflows/Compiler-Compatibility-CI.yml", 1
        )[1].split("\n\n", 1)[0]
        self.assertIn("scope: exhaustive", call)

    def test_fortran_mpi_uses_linux_loopback(self):
        source = (ROOT / "ci/test_third_party_codes.sh").read_text()
        linux = source.split('if [[ "$(uname)" != "Darwin" ]]; then', 1)[1]
        mpi = linux.split("git clone https://github.com/lfortran/fortran_mpi.git", 1)[1]
        mpi = mpi.split("FC=\"$FC --cpp\" ./run_tests.sh", 1)[0]
        self.assertEqual(re.findall(
            r"(?m)^\s*export OMPI_MCA_btl_tcp_if_include=(\S+)$", mpi
        ), ["lo"])


class WorkflowPolicyTests(unittest.TestCase):
    def test_application_catalog_runs_in_every_exhaustive_run_except_tags(self):
        workflows = ROOT / ".github/workflows"
        callers = [path.name for path in workflows.glob("*.yml")
                   if "ci/test_third_party_codes.sh" in path.read_text()]
        self.assertEqual(callers, ["Compiler-Compatibility-CI.yml"])
        source = (workflows / callers[0]).read_text()
        step = source.split("      - name: Test third party codes\n", 1)[1].split("\n      - ", 1)[0]
        condition = re.search(r"^\s*if: (.+)$", step, re.MULTILINE).group(1)
        self.assertEqual(condition,
            "${{ inputs.scope == 'exhaustive' && !startsWith(github.ref, 'refs/tags/') "
            "&& (matrix.llvm-version == '11' || matrix.llvm-version == '19' "
            "|| contains(matrix.os, 'macos')) }}")
        self.assertNotIn("--quick", step)
        self.assertIn('LAPACK_MODE="full"', step)

    def test_capability_checks_are_wired_in_quick_and_exhaustive(self):
        workflows = ROOT / ".github/workflows"
        quick = (workflows / "Quick-Checks-CI.yml").read_text()
        shared = (workflows / "Compiler-Compatibility-CI.yml").read_text()
        exhaustive = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        full_metal = exhaustive.split("      - name: Test full Metal GPU backend (macOS)\n", 1)[1]
        full_metal = full_metal.split("\n      - ", 1)[0]
        self.assertIn("if: contains(matrix.os, 'macos')", full_metal)
        self.assertIn("integration_tests -b metal -j3", full_metal)
        self.assertNotIn("--smoke", full_metal)
        full_cuda = exhaustive.split("      - name: Test full CUDA GPU backend on the CPU (Linux)\n", 1)[1]
        full_cuda = full_cuda.split("\n      - ", 1)[0]
        self.assertIn("if: matrix.os == 'ubuntu-latest' && matrix.llvm-version == '21'", full_cuda)
        self.assertIn("integration_tests -b cuda_cpu -j3", full_cuda)
        self.assertNotIn("--smoke", full_cuda)
        self.assertIn("LFORTRAN_CI_SCOPE: quick", quick)
        for wf_name, wf_source in (("Quick-Checks-CI.yml", quick),
                                   ("Compiler-Compatibility-CI.yml", shared)):
            with self.subTest(workflow=wf_name):
                caffeine = wf_source.split("      - name: Test coarray runtime with Caffeine\n", 1)[1]
                caffeine = caffeine.split("\n      - ", 1)[0]
                self.assertIn("run: ci/test_caffeine.sh --verify-all-passes", caffeine)
                self.assertNotIn("github.event_name", caffeine)
                self.assertIn("LFORTRAN_COARRAY_BASE: ${{ github.event.pull_request.base.sha || github.event.before }}", caffeine)
                self.assertIn("LFORTRAN_COARRAY_HEAD: ${{ github.sha }}", caffeine)
                self.assertIn("fetch-depth: 0", wf_source)

    def test_quick_compatibility_setup_does_not_preinstall_reference_only_mpi(self):
        # OpenMPI belongs to the coarray reference and the MPI applications,
        # not to the environments that build and test the compiler.
        try:
            import tomllib
        except ImportError:
            import toml as tomllib
        manifest = tomllib.loads((ROOT / "pixi.toml").read_text())
        features = manifest["feature"]
        def packages(feature):
            spec = features.get(feature, {})
            names = set(spec.get("dependencies", {}))
            for target in spec.get("target", {}).values():
                names |= set(target.get("dependencies", {}))
            return names
        for name, environment in manifest["environments"].items():
            if not re.fullmatch(r"llvm\d+", name):
                continue
            with self.subTest(environment=name):
                for feature in environment["features"]:
                    self.assertNotIn("openmpi", packages(feature))
        self.assertIn("openmpi", packages("coarray-reference"))

    def test_coarray_reference_environment_is_installed_lazily(self):
        # Only ci/test_caffeine.sh installs coarray-reference, with `pixi run`,
        # when it selects reference validation; Caffeine itself runs in the
        # activated LLVM environment.
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        setup = source.split("      - uses: prefix-dev/setup-pixi@", 1)[1].split("\n\n", 1)[0]
        self.assertNotIn("coarray-reference", setup)
        self.assertIn("cache: false", setup)
        self.assertLess(source.index("prefix-dev/setup-pixi@"),
                        source.index("      - name: Test coarray runtime with Caffeine"))

    def test_quick_coverage_is_event_independent_and_never_replayed(self):
        workflows = ROOT / ".github/workflows"
        quick = (workflows / "Quick-Checks-CI.yml").read_text()
        extra = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        self.assertIn("cancel-in-progress: ${{ github.event_name == 'pull_request' }}", quick)
        self.assertIn("  workflow_dispatch:\n", quick)
        self.assertNotIn("inputs.full", quick)
        self.assertNotIn("LFORTRAN_CI_RELEASE", quick)
        expression = re.search(r"^\s*LFORTRAN_TEST_SUITE: (.+)$", quick, re.MULTILINE).group(1)
        self.assertEqual(expression, "smoke")
        event_conditions = re.findall(r"^\s*if: (.*github\.event_name.*)$", quick, re.MULTILINE)
        self.assertEqual(event_conditions, [])
        self.assertNotIn("Compiler-Compatibility-CI.yml", quick)
        self.assertNotIn("full_quick:", extra)
        self.assertNotIn("\n  quick:\n", extra)
        self.assertNotIn("Quick-Checks-CI.yml", extra)
        self.assertIn("name: Extended compiler checks", extra)
        self.assertNotIn("name: Compiler compatibility\n", extra)

    def test_coverage_matrix_has_exhaustive_role(self):
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        matrix = re.search(r"llvm-version: \$\{\{ fromJSON\('([^']+)'\)\[inputs.scope\]", source)
        self.assertIsNotNone(matrix)
        roles = json.loads(matrix.group(1))
        self.assertEqual(roles, {
            "exhaustive": ["7", "8", "10", "11", "15", "17", "18", "19", "21", "22", "23"],
        })
        self.assertIn('"os":"macos-latest","llvm-version":"22"', source)
        self.assertIn("inputs.scope == 'exhaustive'", source)

    def test_backend_jobs_belong_to_exhaustive_with_stable_names(self):
        workflows = ROOT / ".github/workflows"
        quick = (workflows / "Quick-Checks-CI.yml").read_text()
        extra = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        shared = (workflows / "Compiler-Compatibility-CI.yml").read_text()
        jobs = (
            ("test_llvm_wasm", "Test LLVM 19 WASM${{ matrix.suffix }} (ubuntu-latest)"),
            ("test_without_llvm", "Test without LLVM Backend"),
            ("test_mlir", "Test MLIR backend"),
        )
        for job, name in jobs:
            self.assertNotIn(f"\n  {job}:\n", shared)
            self.assertNotIn(f"\n  {job}:\n", quick)
            body = extra.split(f"\n  {job}:\n", 1)[1]
            body = re.split(r"\n  [\w-]+:\n", body, maxsplit=1)[0]
            self.assertIn(f"name: Extended compiler checks / {name}\n", body)
            self.assertNotIn("\n    if:", body)
        wasm = extra.split("\n  test_llvm_wasm:\n", 1)[1].split("\n  test_without_llvm:", 1)[0]
        self.assertIn("pixi run -e llvm19-wasm integration_tests -b ${{ matrix.backend }}\n", wasm)
        self.assertNotIn("--smoke", wasm)

    def test_llvm_wasm_backends_run_in_parallel_jobs(self):
        extra = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        wasm = extra.split("\n  test_llvm_wasm:\n", 1)[1].split("\n  test_without_llvm:", 1)[0]
        matrix = re.findall(r'- backend: (\w+)\n\s+suffix: "([^"]*)"', wasm)
        self.assertEqual(matrix, [("llvm_wasm", ""), ("llvm_wasm_emcc", " Emscripten")])
        self.assertIn("fail-fast: false", wasm)
        # Both jobs build the same compiler, so only one saves the cache.
        self.assertIn("save: ${{ github.ref == 'refs/heads/main' && matrix.backend == 'llvm_wasm' }}", wasm)
        unit = wasm.split("      - name: Test unit tests\n", 1)[1].split("\n      - ", 1)[0]
        self.assertIn("if: matrix.backend == 'llvm_wasm'", unit)

    def test_llvm_wasm_compiler_is_an_optimized_debug_build(self):
        extra = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        wasm = extra.split("\n  test_llvm_wasm:\n", 1)[1].split("\n  test_without_llvm:", 1)[0]
        build = wasm.split("      - name: Build Linux ( WASM )\n", 1)[1].split("\n      - ", 1)[0]
        self.assertIn('export CXXFLAGS="-Werror -D_GLIBCXX_ASSERTIONS"', build)
        self.assertIn("-DCMAKE_BUILD_TYPE=Debug", build)
        self.assertIn('"-DCMAKE_CXX_FLAGS_DEBUG=-Wall -Wextra -O2 -Wno-mismatched-new-delete"', build)
        self.assertIn('"-DCMAKE_C_FLAGS_DEBUG=-O2"', build)
        commands = "\n".join(l for l in build.splitlines() if not l.lstrip().startswith("#"))
        self.assertNotIn("NDEBUG", commands)
        # -O2 objects must not be mixed with the old -O0 cache.
        self.assertIn("key: ${{ github.job }}-pixi-ubuntu-latest-19-o2\n", wasm)

    def test_full_platform_coverage_moves_to_exhaustive_without_changing_builds(self):
        workflows = ROOT / ".github/workflows"
        quick = (workflows / "Quick-Checks-CI.yml").read_text()
        extra = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        quick_build = quick.split("\n  Build:\n", 1)[1]
        platform = extra.split("\n  platform:\n", 1)[1].split("\n  test_llvm_wasm:\n", 1)[0]
        self.assertEqual(
            re.findall(r'- os: ([\w-]+)\n\s+llvm-version: "(\d+)"', platform),
            [("macos-latest", "11"), ("ubuntu-latest", "11"),
             ("ubuntu-latest", "21"), ("windows-2025", "11")],
        )
        self.assertIn("MACOSX_DEPLOYMENT_TARGET: 26.0", platform)
        for job in (quick_build, platform):
            self.assertIn("uses: ./.github/actions/build-platform", job)
            self.assertIn("os: ${{ matrix.os }}", job)
            self.assertIn("llvm-version: ${{ matrix.llvm-version }}", job)
        action = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        self.assertIn("uses: prefix-dev/setup-pixi@", action)
        self.assertIn("CXXFLAGS=\"-Werror -D_GLIBCXX_ASSERTIONS", action)
        self.assertIn("shell ci/source_tarball.sh", action)
        self.assertEqual(action.count("pixi run -e llvm${{ inputs.llvm-version }} build"), 2)
        self.assertEqual(action.count("shell ci/check_build.sh"), 2)
        self.assertIn("bash ci/test_llvm_integration.sh --platform", platform)
        self.assertIn("      - name: Test CMake Fortran compiler detection (macOS)\n", platform)
        self.assertIn("      - name: Test LFortran's Command Line Interface (macOS)\n", platform)
        self.assertIn("      - name: LSP Test (macOS)\n", platform)
        self.assertIn("      - name: Test Fortran Backend (Linux)\n", platform)
        self.assertIn("pixi run -e llvm11 integration_tests -b fortran -j1", platform)
        self.assertIn("pixi run -e llvm11 integration_tests -b fortran -f -j1", platform)
        self.assertIn("      - name: Test (Windows)\n", platform)
        self.assertIn("shell ci\\test.sh", platform)
        self.assertNotIn("github.event_name", platform)

    def test_quick_owns_full_cpu_regressions(self):
        quick = (ROOT / ".github/workflows/Quick-Checks-CI.yml").read_text()
        reference = quick.split("      - name: Test Debug reference coverage\n", 1)[1]
        reference = reference.split("\n      - ", 1)[0]
        self.assertIn("contains(matrix.os, 'ubuntu') && contains(matrix.llvm-version, '11')", reference)
        self.assertIn("./run_tests.py\n", reference)
        integration = quick.split("      - name: Test LLVM integration tests\n", 1)[1]
        integration = integration.split("\n      - ", 1)[0]
        self.assertIn("contains(matrix.os, 'ubuntu') && contains(matrix.llvm-version, '11')", integration)
        self.assertIn("bash ci/test_llvm_integration.sh --core", integration)
        options = quick.split("      - name: Test full descriptor modes\n", 1)[1]
        options = options.split("\n      - ", 1)[0]
        self.assertIn("if: matrix.os == 'ubuntu-latest' && matrix.llvm-version == '21'", options)
        self.assertIn("bash ci/test_llvm_integration.sh --options", options)

    def test_required_checks_have_stable_names(self):
        source = (ROOT / ".github/workflows/Quick-Checks-CI.yml").read_text()
        platform = source.split("\n  Build:\n", 1)[1]
        self.assertIn("name: LFortran CI (OS=${{ matrix.os }}, LLVM=${{ matrix.llvm-version }})", platform)
        platforms = re.findall(r'- os: ([\w-]+)\n\s+llvm-version: "(\d+)"', platform)
        self.assertEqual(platforms, [
            ("ubuntu-latest", "11"), ("ubuntu-latest", "21"),
        ])
        documentation = (ROOT / "doc/src/installation.md").read_text()
        required = documentation.split("```text\n", 1)[1].split("```", 1)[0].splitlines()
        self.assertEqual(required, [
            f"LFortran CI (OS={platform}, LLVM={llvm})" for platform, llvm in platforms
        ])

    def test_exhaustive_never_runs_on_prs(self):
        workflows = ROOT / ".github/workflows"
        source = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        triggers = source.split("\non:\n", 1)[1].split("\nconcurrency:\n", 1)[0]
        triggers = "\n".join(l for l in triggers.splitlines() if not l.lstrip().startswith("#"))
        self.assertEqual(triggers.strip(),
                         "push:\n    branches:\n      - main\n    tags:\n"
                         "      - 'v*'\n  workflow_dispatch:")
        self.assertNotIn("gate", source)
        self.assertFalse((workflows / "Exhaustive-Checks-Label-CI.yml").exists())
        for path in [*workflows.glob("*.yml"), ROOT / "AGENTS.md",
                     *(ROOT / "doc/src").glob("*.md"),
                     *(ROOT / ".agents/skills").glob("*/SKILL.md")]:
            self.assertNotIn("Run-Exhaustive", path.read_text(), path)

    def test_main_runs_are_coalesced_but_never_cancelled(self):
        workflows = ROOT / ".github/workflows"
        # Quick cancels superseded PR runs; Exhaustive never runs on PRs.
        for name, prefix, cancel_expected in (
                ("Quick-Checks-CI.yml", "quick-", "${{ github.event_name == 'pull_request' }}"),
                ("Exhaustive-Checks-CI.yml", "${{ github.workflow }}-", "false")):
            with self.subTest(workflow=name):
                source = (workflows / name).read_text()
                block = source.split("\nconcurrency:\n", 1)[1].split("\n\n", 1)[0]
                group = re.search(r"^\s*group: (.+)$", block, re.MULTILINE).group(1)
                cancel = re.search(r"^\s*cancel-in-progress: (.+)$", block, re.MULTILINE).group(1)
                self.assertTrue(group.startswith(prefix + "${{ "), group)
                self.assertTrue(group.endswith(" }}"), group)
                group = group[len(prefix) + 4:-3]
                self.assertEqual(cancel, cancel_expected)
                if cancel.startswith("${{ "):
                    cancel = cancel[4:-3]
                else:
                    cancel = "True" if cancel == "true" else "False"

                def evaluate(expression, event, ref, number=None):
                    context = {"github.event_name": event, "github.ref": ref,
                               "github.event.number": number, "github.sha": "sha-" + ref}
                    python = re.sub(r"github(\.\w+)+",
                                    lambda m: repr(context[m.group(0)]), expression)
                    return eval(python.replace("&&", " and ").replace("||", " or "))

                def key(event, ref, number=None):
                    return (evaluate(group, event, ref, number),
                            evaluate(cancel, event, ref, number))

                # Main pushes share one group and never cancel a running run.
                self.assertEqual(key("push", "refs/heads/main"), ("main", False))
                if name == "Quick-Checks-CI.yml":
                    self.assertEqual(key("pull_request", "refs/pull/7/merge", 7), (7, True))
                self.assertEqual(key("push", "refs/tags/v1.0.0"),
                                 ("sha-refs/tags/v1.0.0", False))
                self.assertEqual(key("workflow_dispatch", "refs/heads/main"),
                                 ("sha-refs/heads/main", False))

    def test_compiler_caches_are_saved_only_on_main(self):
        # PR and tag caches can only be restored by the same ref; saving them
        # evicts the main caches that every run restores from.
        # A job may narrow this further (e.g. one matrix entry saves).
        save = re.compile(r"save: \$\{\{ github\.ref == 'refs/heads/main'( && [^}\n]+)? \}\}\n")
        paths = [*(ROOT / ".github/workflows").glob("*.yml"),
                 *(ROOT / ".github/actions").glob("*/action.yml")]
        steps = 0
        for path in paths:
            for step in path.read_text().split(CCACHE_ACTION)[1:]:
                steps += 1
                self.assertRegex(step.split("\n\n", 1)[0] + "\n", save, path)
        self.assertGreaterEqual(steps, 8)

    def test_ci_installs_nothing_outside_pixi(self):
        # Pixi (pixi.toml) provides every CI dependency, so CI reproduces with
        # the same `pixi run` commands locally. The Dockerfile's base system
        # packages are the only exception.
        installer = re.compile(
            r"\b(?:micromamba|mamba|conda)\s+(?:install|create|update|env|activate)\b"
            r"|setup-micromamba|setup-miniconda|\bpip3?\s+install\b|-m\s+pip\b"
            r"|\bbrew\s+(?:install|update|upgrade|bundle)\b"
            r"|\bapt(?:-get)?\s+(?:install|update|upgrade)\b|\bchoco\s+install\b")
        paths = [*(ROOT / ".github/workflows").glob("*.yml"),
                 *(ROOT / ".github/actions").glob("*/action.yml"),
                 *(path for path in (ROOT / "ci").iterdir()
                   if path.is_file() and path.name != "test_ci.py"),
                 *ROOT.glob("build*.sh")]
        self.assertGreater(len(paths), 20)
        for path in paths:
            for number, line in enumerate(path.read_text(errors="replace").splitlines(), 1):
                if line.lstrip().startswith("#"):
                    continue
                self.assertIsNone(installer.search(line), f"{path}:{number}: {line.strip()}")

    def test_ccache_action_uses_the_pixi_compiler_cache(self):
        # Pixi provides ccache and sccache. With `install: "no"` the action
        # never downloads them (a plain curl without retries, which failed
        # jobs on transient GitHub errors) and fails if they are missing, so
        # a Pixi step must put them on PATH first.
        paths = [*(ROOT / ".github/workflows").glob("*.yml"),
                 *(ROOT / ".github/actions").glob("*/action.yml")]
        steps = 0
        for path in paths:
            source = path.read_text()
            self.assertEqual(source.count("hendrikmuhs/ccache-action@"),
                             source.count(CCACHE_ACTION), path)
            jobs = ([source] if path.name == "action.yml"
                    else re.split(r"\n  [A-Za-z0-9_-]+:\n", source))
            for job in jobs:
                for use in re.finditer(re.escape(CCACHE_ACTION), job):
                    steps += 1
                    step = job[use.end():].split("\n\n", 1)[0]
                    self.assertIn('install: "no"\n', step, path)
                    before = job[:use.start()]
                    activations = [
                        setup.start() for setup in
                        re.finditer(r"uses: prefix-dev/setup-pixi@", before)
                        if "activate-environment:"
                        in before[setup.start():].split("\n\n", 1)[0]]
                    self.assertTrue(activations
                                    or "- name: Put the Pixi ccache on PATH\n" in before,
                                    path)
        self.assertGreaterEqual(steps, 8)

    def test_pixi_provides_the_compiler_caches(self):
        manifest = (ROOT / "pixi.toml").read_text()

        def table(name):
            return manifest.split(f"\n[{name}]\n", 1)[1].split("\n[", 1)[0]

        self.assertRegex(table("feature.build.dependencies"), r'(?m)^sccache = "==')
        ccache = re.search(r'(?m)^ccache = "==[^"]+"$', table("feature.ccache.dependencies"))
        self.assertTrue(ccache)
        # The WASM build shares one cache between both environments.
        self.assertIn(ccache.group(0), table("feature.wasm-build.dependencies"))
        environments = table("environments")
        for name in ("llvm11", "llvm21"):
            line = re.search(rf"^{name} = .*$", environments, re.M).group(0)
            self.assertIn('"ccache"', line, name)

    def test_platform_ccache_fits_a_debug_build(self):
        action = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        step = action.split(CCACHE_ACTION, 1)[1].split("\n\n", 1)[0]
        self.assertIn("max-size: 1500M", step)

    def test_only_one_workflow_saves_each_platform_cache(self):
        # Quick and Exhaustive build the same Linux platform compilers with the
        # same keys, so only Quick saves Linux caches. Exhaustive is the only
        # workflow that builds macOS and Windows, so it saves those caches.
        workflows = ROOT / ".github/workflows"
        action = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        step = action.split(CCACHE_ACTION, 1)[1].split("\n\n", 1)[0]
        self.assertIn("save: ${{ github.ref == 'refs/heads/main' && inputs.save-cache == 'true' }}", step)
        self.assertIn("    default: 'true'\n", action.split("  save-cache:\n", 1)[1].split("\nruns:", 1)[0])
        quick = (workflows / "Quick-Checks-CI.yml").read_text()
        quick_uses = quick.split("uses: ./.github/actions/build-platform\n")[1:]
        self.assertTrue(quick_uses)
        for use in quick_uses:
            self.assertNotIn("save-cache:", use.split("\n\n", 1)[0])
        extra = (workflows / "Exhaustive-Checks-CI.yml").read_text()
        extra_uses = extra.split("uses: ./.github/actions/build-platform\n")[1:]
        self.assertTrue(extra_uses)
        for use in extra_uses:
            self.assertIn(
                "save-cache: ${{ !contains(matrix.os, 'ubuntu') && 'true' || 'false' }}",
                use.split("\n\n", 1)[0],
            )

    def test_superseded_main_caches_are_pruned(self):
        spec = importlib.util.spec_from_file_location(
            "prune_main_caches", ROOT / "ci/prune_main_caches.py")
        prune = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(prune)

        def cache(id, key, created):
            return {"id": id, "key": key, "created_at": created, "size_in_bytes": 1}

        caches = [
            cache(1, "ccache-Build-ubuntu-latest-11-2026-10-10T02:50:51.192Z", "2026-10-10T02:50:51Z"),
            cache(2, "ccache-Build-ubuntu-latest-11-2026-10-10T04:02:23.463Z", "2026-10-10T04:02:23Z"),
            cache(3, "ccache-Build-ubuntu-latest-21-2026-10-10T02:53:39.706Z", "2026-10-10T02:53:39Z"),
            cache(4, "sccache-test_llvm-ubuntu-latest-7-2026-10-10T03:43:56.480Z", "2026-10-10T03:43:56Z"),
            cache(5, "sccache-test_llvm-ubuntu-latest-7-2026-10-10T04:24:39.131Z", "2026-10-10T04:24:39Z"),
            cache(6, "sccache-test_llvm-ubuntu-latest-7-2026-10-10T03:56:07.464Z", "2026-10-10T03:56:07Z"),
            # A different base key whose prefix matches another key must be kept.
            cache(7, "sccache-test_llvm-ubuntu-latest-2026-10-10T01:00:00.000Z", "2026-10-10T01:00:00Z"),
            # Keys without an action timestamp are not managed here.
            cache(8, "pip-cache", "2026-10-09T00:00:00Z"),
        ]
        self.assertEqual(sorted(c["id"] for c in prune.superseded(caches)), [1, 4, 6])
        self.assertEqual(prune.superseded([]), [])

        workflow = (ROOT / ".github/workflows/Prune-Main-Caches-CI.yml").read_text()
        triggers = workflow.split("\non:\n", 1)[1].split("\npermissions:\n", 1)[0]
        self.assertIn("workflow_run:", triggers)
        self.assertIn('workflows: ["Quick checks", "Exhaustive checks"]', triggers)
        self.assertIn("branches: [main]", triggers)
        self.assertNotIn("pull_request", triggers)
        self.assertIn("  actions: write\n", workflow)
        self.assertIn("run: python3 ci/prune_main_caches.py", workflow)

    def test_wasm_build_uses_the_compiler_cache(self):
        extra = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        wasm = extra.split("\n  build_to_wasm_and_upload:\n", 1)[1].split("\n  debug_outOfSource:\n", 1)[0]
        self.assertIn("name: Build LFortran to WASM\n", wasm)
        upload = wasm.split("      - name: Upload to wasm_builds\n", 1)[1]
        self.assertIn("if: github.event_name == 'push'", upload)
        cache = wasm.split(CCACHE_ACTION, 1)[1].split("\n\n", 1)[0]
        self.assertNotIn("variant: sccache", cache)
        self.assertIn("key: ${{ github.job }}-pixi-ubuntu-latest\n", cache)
        self.assertIn("max-size: 1500M", cache)
        for name in ("Build native LFortran", "Build to WASM"):
            step = wasm.split(f"      - name: {name}\n", 1)[1].split("\n      - name:", 1)[0]
            self.assertIn("-DCMAKE_C_COMPILER_LAUNCHER=ccache", step, name)
            self.assertIn("-DCMAKE_CXX_COMPILER_LAUNCHER=ccache", step, name)
        self.assertNotIn("EM_COMPILER_WRAPPER", wasm)
        # The action keeps the cache in the workspace; git clean must not delete it.
        cleans = re.findall(r"git clean [^\n]*", wasm)
        self.assertTrue(cleans)
        for clean in cleans:
            self.assertIn("-e .ccache", clean)
            # Nor the Pixi environments.
            self.assertIn("-e .pixi", clean)

    def test_every_job_has_a_timeout(self):
        # Without timeout-minutes, a hung job holds a runner for GitHub's
        # 6-hour default. Jobs calling a reusable workflow cannot set it;
        # the called workflow's jobs do.
        for path in (ROOT / ".github/workflows").glob("*.yml"):
            jobs = path.read_text().split("\njobs:\n", 1)[1]
            blocks = re.split(r"(?m)^  ([\w-]+):\n", jobs)
            for index in range(1, len(blocks), 2):
                name, body = blocks[index:index + 2]
                with self.subTest(workflow=path.name, job=name):
                    if re.search(r"(?m)^    uses: ", body):
                        self.assertNotIn("\n    timeout-minutes:", body)
                    else:
                        self.assertRegex(body, r"(?m)^    timeout-minutes: \S")

    def test_headers_do_not_expand_the_version(self):
        # LFORTRAN_VERSION changes with every commit. Expanding it in a header
        # changes the preprocessed output of every including file, so compiler
        # caches miss on every commit. Use it only in .cpp files.
        headers = [path for path in (ROOT / "src").rglob("*")
                   if path.suffix in (".h", ".hpp") and path.name != "config.h"]
        uses = [str(path.relative_to(ROOT)) for path in headers
                if "LFORTRAN_VERSION" in path.read_text(errors="ignore")]
        self.assertEqual(uses, [])

    def test_platform_build_path_does_not_depend_on_the_version(self):
        # The version comes from git describe and changes with every commit;
        # building under a versioned path makes every compiler cache entry miss.
        source = (ROOT / "ci/source_tarball.sh").read_text()
        self.assertIn("source_dir=lfortran-src\n", source)
        self.assertIn('mv "lfortran-$lfortran_version" "$source_dir"\n', source)
        uses = [line for line in source.splitlines()
                if "lfortran-$lfortran_version" in line and not line.lstrip().startswith("#")]
        self.assertEqual(uses, [
            "tar xzf dist/lfortran-$lfortran_version.tar.gz",
            'mv "lfortran-$lfortran_version" "$source_dir"',
        ])
        # Both platform builds compile the unpacked tarball, in the fixed
        # build/<environment> directory of `pixi run build`.
        action = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        self.assertEqual(action.count("LFORTRAN_SOURCE_DIR: lfortran-src\n"), 2)
        self.assertIn('source_dir="${LFORTRAN_SOURCE_DIR:-.}"\n', (ROOT / "build1.sh").read_text())

    def test_macos_lfortran_does_not_export_cxx_symbols(self):
        # dyld coalesces every exported weak symbol at launch; exporting the
        # ~66,000 weak C++ symbols of a Debug build made each lfortran
        # invocation spend ~150 ms in dyld. The JIT needs only C symbols.
        cmake = (ROOT / "src/bin/CMakeLists.txt").read_text()
        block = cmake.split("if (APPLE)\n    # At every launch dyld", 1)[1].split("\nendif()", 1)[0]
        self.assertIn('"LINKER:-unexported_symbols_list,${CMAKE_CURRENT_SOURCE_DIR}/unexported_symbols.txt"', block)
        symbols = (ROOT / "src/bin/unexported_symbols.txt").read_text().splitlines()
        self.assertEqual([line for line in symbols if line and not line.startswith("#")], ["__Z*"])
        
    def test_compatibility_cache_is_sized_for_release_builds(self):
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        cache = source.split(CCACHE_ACTION, 1)[1].split("\n\n", 1)[0]
        self.assertIn("key: ${{ github.job }}-${{ matrix.os }}-${{ matrix.llvm-version }}\n", cache)
        self.assertIn("max-size: 1500M", cache)

    def test_exhaustive_coverage_is_event_independent(self):
        source = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        jobs = source.split("\njobs:\n", 1)[1]
        self.assertNotIn("--smoke", jobs)
        self.assertNotIn("GITHUB_EVENT_NAME", jobs)
        publishing = {
            "if: ${{ github.event_name == 'push' && startsWith(github.ref, 'refs/tags/v') }}",
            "if: github.event_name == 'push'",
            "if: ${{ github.event_name == 'push' }}",
            "if: github.event_name == 'push' && github.ref == 'refs/heads/main'",
        }
        conditions = re.findall(r"^\s*(if: .*github\.event_name.*)$", jobs, re.MULTILINE)
        self.assertEqual(set(conditions), publishing)


    def test_cache_cleanup_deletes_fork_pr_caches_without_running_pr_code(self):
        source = (ROOT / ".github/workflows/Clean-Cache-CI.yml").read_text()
        triggers = source.split("\non:\n", 1)[1].split("\npermissions:\n", 1)[0]
        self.assertIn("pull_request_target:", triggers)
        self.assertNotIn("  pull_request:", triggers)
        self.assertIn("permissions:\n  actions: write\n", source)
        self.assertNotIn("actions/checkout", source)
        self.assertNotIn("gh extension", source)
        self.assertIn("REF: refs/pull/${{ github.event.pull_request.number }}/merge", source)
        self.assertIn('gh cache delete --all --ref "$REF" --succeed-on-no-caches', source)

class QuickScriptTests(unittest.TestCase):
    def setUp(self):
        workspace = tempfile.TemporaryDirectory(prefix="lfortran-ci-routing-")
        self.addCleanup(workspace.cleanup)
        self.directory = Path(workspace.name).resolve()
        self.calls = self.directory / "calls.jsonl"
        self.bin = self.directory / "bin"
        self.bin.mkdir()
        self.env = dict(os.environ, PATH=str(self.bin) + os.pathsep + os.environ["PATH"],
                        CI_CALLS=str(self.calls))
        for name in (
            "build0.sh", "src/bin/lfortran", "run_tests.py", "integration_tests/run_tests.py",
            "expr2", "expr2-debug", "modules_15", "bindc_optional_array_01",
            "intrinsics_04", "intrinsics_04s", "system_clock_02",
            "bin/gcc", "bin/clang", "bin/cl", "bin/nproc", "bin/cmake",
            "bin/make", "bin/ctest", "bin/pip", "bin/llvm-dwarfdump", "bin/dsymutil",
            "bin/pixi",
        ):
            target = self.directory / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text(
                f"#!{sys.executable}\n"
                "import json, os, sys\n"
                "from pathlib import Path\n"
                "with open(os.environ['CI_CALLS'], 'a') as log:\n"
                "    log.write(json.dumps([str(Path(sys.argv[0]).resolve()), sys.argv[1:]]) + '\\n')\n"
                "if (os.environ.get('CI_FAIL_TOOL') == Path(sys.argv[0]).name or\n"
                "    (os.environ.get('CI_FAIL_TOOL') == 'debug-link' and '-g' in sys.argv)):\n"
                "    sys.exit(int(os.environ.get('CI_FAIL_STATUS', '42')))\n"
                "if Path(sys.argv[0]).name in ('expr2', 'expr2-debug'):\n"
                "    print(os.environ.get('CI_EXPR_RESULT', '25'))\n"
                "if (Path(sys.argv[0]).name in ('cmake', 'pixi') and\n"
                "        'CI_BUILD_ENV_LOG' in os.environ):\n"
                "    with open(os.environ['CI_BUILD_ENV_LOG'], 'a') as log:\n"
                "        log.write(json.dumps({key: os.environ.get(key, '') "
                "for key in ('CFLAGS', 'CXXFLAGS')}) + '\\n')\n"
                "if Path(sys.argv[0]).name == 'nproc': print(3)\n"
            )
            target.chmod(0o755)

    def run_shell(self, script):
        result = subprocess.run(
            ["shell", "--norc", str(script)], cwd=self.directory, env=self.env,
            capture_output=True, text=True,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        return result

    def test_platform_profiles(self):
        cases = (
            ("linux-default", "0", "0", "11", None, True, 4),
            ("linux-full", "0", "0", "11", "full", True, 4),
            ("linux-smoke", "0", "0", "11", "smoke", False, 4),
            ("mac-full", "0", "1", "11", "full", True, 2),
            ("mac-smoke", "0", "1", "11", "smoke", False, 2),
            ("recent-llvm", "0", "0", "21", "smoke", False, 4),
            ("windows", "1", "0", "11", "smoke", False, 0),
        )
        for name, win, mac, llvm, suite, reference, count in cases:
            with self.subTest(profile=name):
                work = self.directory / name
                work.mkdir()
                # ci/test.sh uses fixed relative paths and creates one build dir.
                for entry in ("src", "integration_tests", "run_tests.py", "expr2",
                              "modules_15", "bindc_optional_array_01",
                              "intrinsics_04", "intrinsics_04s", "system_clock_02"):
                    if entry == "integration_tests":
                        (work / entry).mkdir()
                        (work / entry / "run_tests.py").symlink_to(
                            self.directory / entry / "run_tests.py"
                        )
                    else:
                        (work / entry).symlink_to(self.directory / entry)
                self.env.update(WIN=win, MACOS=mac, LFORTRAN_LLVM_VERSION=llvm)
                # macOS compiles C with $CC (Xcode's clang in the Pixi environment).
                self.env["CC"] = str(self.directory / "bin/gcc")
                self.env.pop("LFORTRAN_TEST_SUITE", None)
                if suite is not None:
                    self.env["LFORTRAN_TEST_SUITE"] = suite
                self.calls.write_text("")
                result = subprocess.run(
                    ["shell", "--norc", str(ROOT / "ci/test.sh")], cwd=work, env=self.env,
                    capture_output=True, text=True,
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                calls = [json.loads(line) for line in self.calls.read_text().splitlines()]
                # Windows skips the integration runner but must compile and run the clock check.
                compiler = str(self.directory / "src/bin/lfortran")
                clock = str(self.directory / "system_clock_02")
                clock_calls = [(path, args) for path, args in calls
                               if path == clock or (path == compiler and
                                   "integration_tests/system_clock_02.f90" in args)]
                self.assertEqual(clock_calls, [
                    (compiler, ["integration_tests/system_clock_02.f90", "-o", "system_clock_02"]),
                    (clock, []),
                ])
                optional_probe = str(self.directory / "bindc_optional_array_01")
                optional_probe_calls = [(path, args) for path, args in calls if
                    path == optional_probe or
                    (path == compiler and "integration_tests/bindc_optional_array_01.f90" in args) or
                    (Path(path).name == "cl" and
                     "integration_tests/bindc_optional_array_01c.c" in args)]
                expected_probe_calls = [
                    (str(self.directory / "bin/cl"),
                     ["/MD", "/c", "integration_tests/bindc_optional_array_01c.c",
                      "/Fobindc_optional_array_01c.o"]),
                    (compiler, ["integration_tests/bindc_optional_array_01.f90",
                                "bindc_optional_array_01c.o", "-o", "bindc_optional_array_01"]),
                    (optional_probe, []),
                ] if win == "1" else []
                self.assertEqual(optional_probe_calls, expected_probe_calls)
                reference_calls = [args for path, args in calls
                                   if path == str(self.directory / "run_tests.py")]
                integration_calls = [args for path, args in calls
                                     if path == str(self.directory / "integration_tests/run_tests.py")]
                self.assertEqual(bool(reference_calls), reference)
                self.assertEqual(len(integration_calls), count)
                c_compiles = [Path(path).name for path, args in calls
                              if "integration_tests/modules_15c.c" in args]
                self.assertEqual(c_compiles, ["cl"] if win == "1" else ["gcc"])
                for args in integration_calls:
                    self.assertNotIn("", args)
                    self.assertEqual("--smoke" in args, suite == "smoke")

    def test_balanced_quick_jobs_run_every_cpu_mode_without_smoke(self):
        quick_calls = []
        for suite, mode in (("full", ""), ("smoke", ""), ("smoke", "--core"), ("smoke", "--options")):
            with self.subTest(suite=suite, mode=mode):
                self.calls.write_text("")
                self.env.update(LFORTRAN_TEST_SUITE=suite, LFORTRAN_LLVM_VERSION="11", NPROC="3")
                command = ["bash", str(ROOT / "ci/test_llvm_integration.sh")]
                if mode:
                    command.append(mode)
                result = subprocess.run(command, cwd=self.directory, env=self.env,
                                        capture_output=True, text=True)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                calls = [json.loads(line)[1] for line in self.calls.read_text().splitlines()]
                self.assertEqual(len(calls), 3 if mode == "--options" else 7)
                for args in calls:
                    self.assertEqual("--smoke" in args, suite == "smoke" and not mode)
                if mode:
                    quick_calls.extend(calls)
        expected = (
            ["-b", "llvm", "-sc", "-j3"],
            ["-b", "llvm_submodule", "-sc", "-j3"],
            ["-b", "llvm", "--detect-leaks", "-j3"],
            ["-b", "llvm", "--std=f23", "-j3"],
            ["-b", "llvm", "-f", "--std=f23", "-j3"],
            ["-b", "llvm_single_invocation", "-j3"],
            ["-b", "llvm", "llvm2", "llvm_rtlib", "llvm_nopragma",
             "llvm_integer_8", "llvmImplicit", "-j3"],
            ["-b", "llvm", "llvmImplicit", "-f", "-j3"],
        )
        for args in expected:
            self.assertEqual(quick_calls.count(args), 1)
        self.assertEqual(len(quick_calls), 10)

    def test_invalid_core_arguments_fail_before_running_tests(self):
        self.env.update(NPROC="3", LFORTRAN_LLVM_VERSION="11")
        for arguments in (["--unknown"], ["--core", "--unknown"], ["--core", "--options"],
                          ["--platform", "--core"]):
            with self.subTest(arguments=arguments):
                result = subprocess.run(
                    ["bash", str(ROOT / "ci/test_llvm_integration.sh"), *arguments],
                    cwd=self.directory, env=self.env, capture_output=True, text=True,
                )
                self.assertEqual(result.returncode, 2)
                self.assertIn("usage:", result.stderr)
                self.assertFalse(self.calls.exists())

    def test_supplemental_platform_suites_keep_full_coverage(self):
        source = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        platform = source.split("\n  platform:\n", 1)[1].split("\n  test_llvm_wasm:\n", 1)[0]
        step = platform.split("      - name: Test full platform coverage\n", 1)[1]
        script = step.split("        run: |\n", 1)[1].split("\n      - ", 1)[0]
        (self.directory / "ci").mkdir()
        (self.directory / "ci/test_llvm_integration.sh").symlink_to(
            ROOT / "ci/test_llvm_integration.sh"
        )
        normal = ["-b", "llvm", "llvm2", "llvm_rtlib", "llvm_nopragma",
                  "llvm_integer_8", "llvmImplicit", "-j3"]
        submodule = ["-b", "llvm_submodule", "-j3"]
        fast_variants = ["-b", "llvm2", "llvm_rtlib", "llvm_nopragma", "llvm_integer_8", "-f", "-j3"]
        fast = ["-b", "llvm", "llvmImplicit", "-f", "-j3"]
        for event in ("push", "pull_request", "workflow_dispatch"):
            for os_name, llvm in (("macos-latest", "11"), ("ubuntu-latest", "11"),
                                  ("ubuntu-latest", "21")):
                with self.subTest(event=event, platform=os_name, llvm=llvm):
                    self.calls.write_text("")
                    rendered = script.replace("${{ matrix.os }}", os_name)
                    rendered = rendered.replace("${{ matrix.llvm-version }}", llvm)
                    env = dict(self.env, GITHUB_EVENT_NAME=event, NPROC="3", LFORTRAN_TEST_SUITE="smoke")
                    result = subprocess.run(
                        ["bash", "-e", "-o", "pipefail"], input=rendered,
                        cwd=self.directory, env=env, capture_output=True, text=True,
                    )
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    calls = [json.loads(line) for line in self.calls.read_text().splitlines()]
                    reference = [args for path, args in calls
                                 if path == str(self.directory / "run_tests.py")]
                    integration = [args for path, args in calls
                                   if path == str(self.directory / "integration_tests/run_tests.py")]
                    macos = os_name == "macos-latest"
                    self.assertEqual(reference, [[]] if macos else [])
                    self.assertEqual(integration,
                                     [normal, submodule] if macos else
                                     [normal, fast_variants, fast, submodule])

    def test_installation_variants_run_full_suites_on_every_event(self):
        source = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        blocks = re.split(r"(?m)^  ([\w-]+):\n", source.split("\njobs:\n", 1)[1])
        jobs = dict(zip(blocks[1::2], blocks[2::2]))
        (self.directory / "src").mkdir(exist_ok=True)
        (self.directory / "src/integration_tests").symlink_to(self.directory / "integration_tests")
        steps = (
            ("debug_outOfSource", "Test option combinations", 3),
            ("release", "Test Linux", 6),
        )
        for job, step, count in steps:
            body = jobs[job].split(f"      - name: {step}\n", 1)[1]
            body = body.split("\n      - ", 1)[0]
            script = body.split("        run: |\n", 1)[1]
            for event in ("push", "pull_request", "workflow_dispatch"):
                with self.subTest(job=job, event=event):
                    self.calls.write_text("")
                    env = dict(self.env, GITHUB_EVENT_NAME=event)
                    result = subprocess.run(["bash", "-e", "-o", "pipefail"],
                        input=script, cwd=self.directory, env=env,
                        capture_output=True, text=True)
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    calls = [json.loads(line) for line in self.calls.read_text().splitlines()]
                    integration = [args for path, args in calls
                                   if path == str(self.directory / "integration_tests/run_tests.py")]
                    reference = [args for path, args in calls
                                 if path == str(self.directory / "run_tests.py")]
                    # The Release job runs the suites with the Pixi tasks.
                    pixi = [args[3:] for path, args in calls if path == str(self.bin / "pixi")]
                    integration += [args for args in pixi if args[0] == "integration_tests"]
                    reference += [args for args in pixi if args[0] == "tests"]
                    self.assertEqual(len(integration), count)
                    self.assertEqual(len(reference), 2 if job == "release" else 0)
                    for args in integration:
                        self.assertNotIn("--smoke", args)

    def test_compatibility_build_configuration(self):
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        build = source.split("      - name: Build\n", 1)[1].split("\n      - ", 1)[0]
        script = build.split("        run: |\n", 1)[1]
        environment_log = self.directory / "build-environment.jsonl"
        self.env.update(CI_BUILD_ENV_LOG=str(environment_log), CFLAGS="", CXXFLAGS="")
        cases = (
            ("exhaustive", "ubuntu-latest", "7", True),
            ("exhaustive", "ubuntu-latest", "11", True),
            ("exhaustive", "ubuntu-latest", "19", True),
            ("exhaustive", "ubuntu-latest", "21", True),
            ("exhaustive", "ubuntu-latest", "22", True),
            ("exhaustive", "ubuntu-latest", "23", True),
            ("exhaustive", "macos-latest", "22", True),
        )
        for scope, platform, llvm, enabled in cases:
            with self.subTest(scope=scope, platform=platform, llvm=llvm):
                self.calls.write_text("")
                environment_log.write_text("")
                rendered = script.replace("${{ matrix.os }}", platform)
                rendered = rendered.replace("${{ matrix.llvm-version }}", llvm)
                env = dict(self.env, LFORTRAN_CI_SCOPE=scope, CONDA_PREFIX=str(self.directory))
                result = subprocess.run(
                    ["bash", "-e", "-o", "pipefail"], input=rendered,
                    cwd=self.directory, env=env, capture_output=True, text=True,
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                calls = [json.loads(line) for line in self.calls.read_text().splitlines()]
                pixi = [args for path, args in calls if path == str(self.bin / "pixi")]
                build_dir = f"build/llvm{llvm}"
                self.assertEqual(len(pixi), 2)
                self.assertEqual(pixi[0][:4], ["run", "-e", f"llvm{llvm}", "build"])
                self.assertEqual(pixi[1], ["run", "-e", f"llvm{llvm}", "shell",
                                           "ci/stage_build.sh", build_dir])
                cmake = [args for path, args in calls if path == str(self.bin / "cmake")]
                self.assertEqual(cmake, [["--build", build_dir, "--target", "install"]])
                configure = pixi[0][4:]
                self.assertEqual("-DWITH_RUNTIME_STACKTRACE=yes" in configure, enabled)
                self.assertEqual([arg for arg in configure if arg.startswith("-DWITH_RUNTIME_STACKTRACE=")],
                                 ["-DWITH_RUNTIME_STACKTRACE=yes"])
                self.assertIn("-DCMAKE_BUILD_TYPE=Release", configure)
                self.assertIn("-DWITH_INTERNAL_ALLOC_CHECK=no", configure)
                flags = json.loads(environment_log.read_text().splitlines()[0])
                self.assertEqual(flags, {"CFLAGS": "", "CXXFLAGS": ""})

    def test_application_runtime_stacktrace_probes_and_failures(self):
        source = (ROOT / ".github/workflows/Compiler-Compatibility-CI.yml").read_text()
        step = source.split("      - name: Test application runtime stacktraces\n", 1)[1]
        step = step.split("\n      - ", 1)[0]
        self.assertIn("inputs.scope == 'exhaustive'", step)
        self.assertIn("matrix.llvm-version == '11'", step)
        self.assertIn("matrix.llvm-version == '19'", step)
        self.assertIn("contains(matrix.os, 'macos')", step)
        self.assertNotIn("github.event_name", step)
        config = self.directory / "build/llvm11/src/libasr/config.h"
        config.parent.mkdir(parents=True)
        config.write_text("#define HAVE_RUNTIME_STACKTRACE\n")
        script = step.split("        run: |\n", 1)[1]
        script = script.replace("${{ matrix.llvm-version }}", "11")
        for platform in ("ubuntu-latest", "macos-latest"):
            with self.subTest(platform=platform):
                self.calls.write_text("")
                rendered = script.replace("${{ matrix.os }}", platform)
                result = subprocess.run(["bash", "-e", "-o", "pipefail"], input=rendered,
                                        cwd=self.directory, env=self.env, capture_output=True, text=True)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                calls = [(Path(path).name, args)
                         for path, args in map(json.loads, self.calls.read_text().splitlines())]
                expected = [("llvm-dwarfdump", ["--version"])]
                if platform == "macos-latest":
                    expected.append(("dsymutil", ["--version"]))
                expected += [
                    ("lfortran", ["-v", "examples/expr2.f90", "-o", "expr2"]),
                    ("expr2", []),
                    ("lfortran", ["-v", "-g", "examples/expr2.f90", "-o", "expr2-debug"]),
                    ("expr2-debug", []),
                ]
                self.assertEqual(calls, expected)
        for failure in ("llvm-dwarfdump", "dsymutil", "lfortran", "debug-link", "expr2", "expr2-debug"):
            with self.subTest(failure=failure):
                result = subprocess.run(
                    ["bash", "-e", "-o", "pipefail"], input=rendered, cwd=self.directory,
                    env=dict(self.env, CI_FAIL_TOOL=failure), capture_output=True, text=True,
                )
                self.assertEqual(result.returncode, 42, result.stdout + result.stderr)
        for tool in ("llvm-dwarfdump", "dsymutil"):
            with self.subTest(missing=tool):
                result = subprocess.run(
                    ["bash", "-e", "-o", "pipefail"], input=rendered, cwd=self.directory,
                    env=dict(self.env, CI_FAIL_TOOL=tool, CI_FAIL_STATUS="127"),
                    capture_output=True, text=True,
                )
                self.assertEqual(result.returncode, 127, result.stdout + result.stderr)
        result = subprocess.run(
            ["bash", "-e", "-o", "pipefail"], input=rendered, cwd=self.directory,
            env=dict(self.env, CI_EXPR_RESULT="24"), capture_output=True, text=True,
        )
        self.assertNotEqual(result.returncode, 0)
        config.write_text("/* runtime support is disabled */\n")
        self.calls.write_text("")
        result = subprocess.run(["bash", "-e", "-o", "pipefail"], input=rendered,
                                cwd=self.directory, env=self.env, capture_output=True, text=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(self.calls.read_text(), "")

    def test_full_descriptor_owner_keeps_platform_checks(self):
        action = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        step = action.split("    - name: Build (Linux / macOS)\n", 1)[1].split("\n    - name:", 1)[0]
        script = step.split("      run: |\n", 1)[1]
        rendered = script.replace("${{ inputs.llvm-version }}", "21")
        expected = ("-Werror -D_GLIBCXX_ASSERTIONS "
                    "-D_LIBCPP_HARDENING_MODE=_LIBCPP_HARDENING_MODE_DEBUG")
        for optimize, cflags, cxxflags in (
                (None, expected, expected),
                ("yes", expected + " -O2", expected + " -O2 -Wno-mismatched-new-delete")):
            with self.subTest(optimize=optimize):
                self.calls.write_text("")
                environment_log = self.directory / "build-environment.jsonl"
                environment_log.unlink(missing_ok=True)
                env = dict(self.env, CI_BUILD_ENV_LOG=str(environment_log))
                # The CI job that runs these tests may itself be optimized.
                env.pop("LFORTRAN_CI_OPTIMIZE", None)
                if optimize:
                    env["LFORTRAN_CI_OPTIMIZE"] = optimize
                result = subprocess.run(
                    ["bash", "-e"], input=rendered,
                    cwd=self.directory, env=env, capture_output=True, text=True,
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                calls = [json.loads(line)[1] for line in self.calls.read_text().splitlines()]
                # The same `pixi run build` task as local builds, from the tarball.
                self.assertEqual(calls, [
                    ["run", "-e", "llvm21", "build",
                     "-DLFORTRAN_BUILD_ALL=no", "-DWITH_LSP=yes", "-DWITH_XEUS=yes"],
                    ["run", "-e", "llvm21", "shell", "ci/check_build.sh", "build/llvm21"],
                ])
                flags = json.loads(environment_log.read_text().splitlines()[0])
                self.assertEqual(flags, {"CFLAGS": cflags, "CXXFLAGS": cxxflags})
                self.assertNotIn("NDEBUG", cflags + cxxflags)
        # Still a Debug build with internal allocation checks: assertions and
        # ASR verification stay on.
        build1 = (ROOT / "build1.sh").read_text()
        self.assertIn("-DCMAKE_BUILD_TYPE=Debug", build1)
        self.assertIn("-DWITH_INTERNAL_ALLOC_CHECK=yes", build1)

    def test_linux_platform_compilers_are_optimized(self):
        action = (ROOT / ".github/actions/build-platform/action.yml").read_text()
        step = action.split("    - name: Select compiler optimization\n", 1)[1].split("\n\n", 1)[0]
        self.assertIn("id: optimize\n", step)
        script = step.split("      run: |\n", 1)[1]
        cache = action.split(CCACHE_ACTION, 1)[1].split("\n\n", 1)[0]
        # -O2 objects get their own cache instead of mixing with -O0 ones.
        self.assertIn("key: Build-pixi-${{ inputs.os }}-${{ inputs.llvm-version }}"
                      "${{ steps.optimize.outputs.key-suffix }}\n", cache)
        self.assertLess(action.index("name: Select compiler optimization"),
                        action.index(CCACHE_ACTION))
        for platform, llvm, optimized in (
                ("ubuntu-latest", "21", True), ("ubuntu-latest", "11", True),
                ("macos-latest", "11", False), ("windows-2025", "11", False),
                ("macos-latest", "21", False)):
            with self.subTest(platform=platform, llvm=llvm):
                rendered = script.replace("${{ inputs.os }}", platform)
                rendered = rendered.replace("${{ inputs.llvm-version }}", llvm)
                env_file = self.directory / "github_env"
                output_file = self.directory / "github_output"
                env_file.write_text("")
                output_file.write_text("")
                result = subprocess.run(
                    ["bash", "-e"], input=rendered, cwd=self.directory,
                    env=dict(self.env, GITHUB_ENV=str(env_file), GITHUB_OUTPUT=str(output_file)),
                    capture_output=True, text=True)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(env_file.read_text(), "LFORTRAN_CI_OPTIMIZE=yes\n" if optimized else "")
                self.assertEqual(output_file.read_text(), "key-suffix=-o2\n" if optimized else "")

    def test_cuda_cpu_full_suite_runs_in_exhaustive_linux_llvm_21(self):
        quick = (ROOT / ".github/workflows/Quick-Checks-CI.yml").read_text()
        self.assertNotIn("cuda_cpu", quick)
        extra = (ROOT / ".github/workflows/Exhaustive-Checks-CI.yml").read_text()
        platform = extra.split("\n  platform:\n", 1)[1].split("\n  test_llvm_wasm:\n", 1)[0]
        step = platform.split(
            "      - name: Test full CUDA GPU backend on the CPU (Linux)\n", 1)[1]
        step = step.split("\n      - ", 1)[0]
        self.assertIn("if: matrix.os == 'ubuntu-latest' && matrix.llvm-version == '21'", step)
        self.assertIn("integration_tests -b cuda_cpu -j3", step)
        self.assertNotIn("--smoke", step)

    def test_build_types_preserve_existing_platform_configuration(self):
        # LLVM is a Release build on Windows: mixing build modes fails to link.
        manifest = (ROOT / "pixi.toml").read_text()
        build = re.search(r"(?m)^build = (.+)$", manifest.split("[feature.build.tasks]\n", 1)[1]).group(1)
        self.assertNotIn("CMAKE_BUILD_TYPE", build)
        windows = manifest.split("[feature.build.target.win.tasks]\n", 1)[1].split("\n", 1)[0]
        self.assertIn("-DCMAKE_BUILD_TYPE=Release", windows)
        self.assertIn("-DWITH_RUNTIME_STACKTRACE=no", windows)
        self.assertIn("-DCMAKE_BUILD_TYPE=Debug", (ROOT / "build1.sh").read_text())


class CaffeineTests(unittest.TestCase):
    def setUp(self):
        workspace = tempfile.TemporaryDirectory(prefix="lfortran-ci-caffeine-")
        self.addCleanup(workspace.cleanup)
        self.directory = Path(workspace.name).resolve()
        self.bin = self.directory / "bin"
        self.bin.mkdir()
        self.calls = self.directory / "calls.jsonl"
        self.git = shutil.which("git")
        self.env = dict(os.environ, PATH=str(self.bin) + os.pathsep + os.environ["PATH"],
                        HOME=str(self.directory), CONDA_PREFIX=str(self.directory),
                        CI_CALLS=str(self.calls), CI_REAL_GIT=self.git, CI_OS="Linux",
                        CI_FPM_PRESENT="true", CI_MPI_PRESENT="false", CAF_IMAGES="2",
                        CXX="clang++")
        for key in ("LFORTRAN_CI_SCOPE", "LFORTRAN_COARRAY_BASE", "LFORTRAN_COARRAY_HEAD"):
            self.env.pop(key, None)
        (self.directory / "integration_tests").mkdir()
        self.manifest = self.directory / "integration_tests/CMakeLists.txt"
        self.manifest.write_text(
            "RUN(NAME coarrays_03 EXTRA_ARGS --coarray=true)\n"
            "RUN(NAME coarrays_51 EXTRA_ARGS --coarray=true --separate-compilation "
            "EXTRAFILES coarrays_51_m.f90 NUM_IMAGES=4)\n"
            "RUN(NAME coarrays_11 EXTRA_ARGS --coarray=true NUM_IMAGES=6)\n"
            "RUN(NAME unrelated LABELS llvm)\n"
        )
        for name in ("coarrays_03", "coarrays_51", "coarrays_51_m", "coarrays_11", "unrelated"):
            (self.directory / f"integration_tests/{name}.f90").write_text(
                f"program {name}\nend program\n"
            )
        (self.directory / "ci").mkdir()
        helper = ROOT / "ci/coarray_tests.py"
        if helper.exists():
            shutil.copyfile(helper, self.directory / "ci/coarray_tests.py")
        (self.directory / "ci/test_caffeine.sh").write_text("# harness input\n")
        shutil.copyfile(ROOT / "pixi.toml", self.directory / "pixi.toml")
        self.git_run("init", "-q")
        self.git_run("config", "user.email", "ci-tests@example.invalid")
        self.git_run("config", "user.name", "CI Tests")
        self.base = self.commit("integration_tests", "ci")
        mock = (
            f"#!{sys.executable}\n"
            "import json, os, subprocess, sys\n"
            "from pathlib import Path\n"
            "name = Path(sys.argv[0]).name\n"
            "args = sys.argv[1:]\n"
            "key = name\n"
            "if name == 'run-fpm.sh': key = 'unit' if args[0] == 'test' else 'info'\n"
            "if name == 'lfortran' and args == ['--version']: key = 'version'\n"
            "if name == 'caf' and not os.environ.get('CI_REFERENCE_ENV'): key = 'lfortran'\n"
            "if name == 'pixi': key = args[3]\n"
            "with open(os.environ['CI_CALLS'], 'a') as log:\n"
            "    log.write(json.dumps({'command': name, 'args': args, 'key': key,\n"
            "        'reference': os.environ.get('CI_REFERENCE_ENV'),\n"
            "        'env': {k: os.environ.get(k) for k in ('FC', 'CC', 'CXX', 'CAF_IMAGES')}}) + '\\n')\n"
            "if os.environ.get('CI_FAIL') == key: sys.exit(42)\n"
            "if name == 'pixi':\n"
            "    if os.environ.get('CI_PIXI_MISSING') == 'true': sys.exit(127)\n"
            "    assert args[:3] == ['run', '-e', 'coarray-reference'], args\n"
            "    try: import tomllib\n"
            "    except ImportError: import toml as tomllib\n"
            "    manifest = tomllib.loads(Path('pixi.toml').read_text())\n"
            "    feature = manifest['feature']['coarray-reference']\n"
            "    env = dict(os.environ, CI_REFERENCE_ENV='coarray-reference',\n"
            "               PIXI_PROJECT_ROOT=str(Path.cwd()), CONDA_PREFIX=str(Path.cwd() / 'reference'))\n"
            "    env.update(feature['activation']['env'])\n"
            "    task = feature['tasks'].get(args[3])\n"
            "    command = ['bash', '-c', task['cmd'] + ' \"$@\"', 'task', *args[4:]] if task else args[3:]\n"
            "    sys.exit(subprocess.call(command, env=env))\n"
            "if name == 'git':\n"
            "    if os.environ.get('CI_GIT_FAIL') == args[0]: sys.exit(42)\n"
            "    if args[0] == 'clone':\n"
            "        dest = Path('caffeine' if 'caffeine' in args[-1] else 'OpenCoarrays')\n"
            "        dest.mkdir()\n"
            "        if dest.name == 'caffeine':\n"
            "            for tool in ('install.sh', 'run-fpm.sh'):\n"
            "                target = dest / tool\n"
            "                target.write_text(Path(__file__).read_text())\n"
            "                target.chmod(0o755)\n"
            "            (dest / 'inst/bin').mkdir(parents=True)\n"
            "            for tool in ('caf', 'cafrun'):\n"
            "                target = dest / 'inst/bin' / tool\n"
            "                target.write_text(Path(__file__).read_text())\n"
            "                target.chmod(0o755)\n"
            "        else:\n"
            "            (dest / 'inst/bin').mkdir(parents=True)\n"
            "            for tool in ('caf', 'cafrun'):\n"
            "                target = dest / 'inst/bin' / tool\n"
            "                target.write_text(Path(__file__).read_text())\n"
            "                target.chmod(0o755)\n"
            "    elif args[0] != 'checkout':\n"
            "        os.execv(os.environ['CI_REAL_GIT'], [os.environ['CI_REAL_GIT'], *args])\n"
            "elif name == 'uname': print(os.environ['CI_OS'])\n"
            "elif name in ('fpm', 'mpifort'):\n"
            "    present = os.environ['CI_FPM_PRESENT' if name == 'fpm' else 'CI_MPI_PRESENT']\n"
            "    if name == 'mpifort' and os.environ.get('CI_REFERENCE_ENV'): present = 'true'\n"
            "    marker = Path(os.environ['HOME']) / (name + '-installed')\n"
            "    if present != 'true' and not marker.exists(): sys.exit(127)\n"
            "    if (name == 'mpifort' and args == ['--version'] and\n"
            "            os.environ.get('CI_MPI_BUILD_COMPILER_MISSING') == 'true'):\n"
            "        print('The Open MPI wrapper compiler was unable to find the specified compiler')\n"
            "        print('x86_64-conda-linux-gnu-gfortran in your PATH.')\n"
            "        sys.exit(1)\n"
            "    print('Version: 0.12.0' if name == 'fpm' else 'mpifort: Open MPI 5.0.6')\n"
            "elif name == 'micromamba':\n"
            "    tool = 'fpm' if any(a.startswith('fpm=') for a in args) else 'mpifort'\n"
            "    (Path(os.environ['HOME']) / (tool + '-installed')).touch()\n"
            "elif name == 'cafrun': print('Error: OSC UCX component priority\\n')\n"
            "elif name == 'sed': sys.stdout.write(sys.stdin.read())\n"
        )
        for name in ("git", "uname", "micromamba", "mpifort", "fpm", "clang", "cmake",
                     "make", "gasnetrun_smp", "caf", "cafrun", "lfortran", "sed", "pixi"):
            target = self.bin / name
            target.write_text(mock)
            target.chmod(0o755)

    def git_run(self, *args):
        return subprocess.check_output(
            [self.git, *args], cwd=self.directory, text=True, stderr=subprocess.STDOUT,
        ).strip()

    def commit(self, *paths):
        self.git_run("add", "--", *paths)
        self.git_run("commit", "-qm", "CI fixture")
        return self.git_run("rev-parse", "HEAD")

    def run_caffeine(self, scope="quick", base=None, **env):
        self.calls.write_text("")
        environment = dict(self.env, LFORTRAN_COARRAY_BASE=self.base if base is None else base,
                           LFORTRAN_COARRAY_HEAD=self.git_run("rev-parse", "HEAD"), **env)
        if scope is not None:
            environment["LFORTRAN_CI_SCOPE"] = scope
        result = subprocess.run(
            ["bash", str(ROOT / "ci/test_caffeine.sh"), "--verify-all-passes"],
            cwd=self.directory, env=environment, capture_output=True, text=True,
        )
        calls = [json.loads(line) for line in self.calls.read_text().splitlines()]
        return result, calls

    def assert_capability_coverage(self, calls, default_images="2", cc="clang", cxx="clang++"):
        unit = [call for call in calls if call["key"] == "unit"]
        self.assertEqual(len(unit), 1)
        self.assertEqual(unit[0]["args"], ["test", "--verbose"])
        self.assertEqual(unit[0]["env"],
                         dict(FC="lfortran", CC=cc, CXX=cxx, CAF_IMAGES="4"))
        install = next(call for call in calls if call["key"] == "install.sh")
        self.assertNotIn("--disable-fpm", install["args"])
        smoke = next(call for call in calls if call["command"] == "make")
        self.assertEqual(smoke["args"], ["-C", "caffeine/app", "prif"])
        self.assertLess(calls.index(unit[0]), calls.index(smoke))
        compiles = [call for call in calls if call["key"] == "lfortran"]
        self.assertEqual(len(compiles), 3)
        for call, name in zip(compiles, ("coarrays_03", "coarrays_51", "coarrays_11")):
            self.assertIn(f"integration_tests/{name}.f90", call["args"])
            self.assertIn("--verify-all-passes", call["args"])
            self.assertIn("--coarray=true", call["args"])
            self.assertNotIn("--smoke", call["args"])
        self.assertIn("integration_tests/coarrays_51_m.f90", compiles[1]["args"])
        self.assertIn("--separate-compilation", compiles[1]["args"])
        runs = [call["args"] for call in calls if call["command"] == "gasnetrun_smp"]
        self.assertEqual(runs, [
            ["-n", default_images, "./coarrays_03_lf.out"],
            ["-n", "4", "./coarrays_51_lf.out"],
            ["-n", "6", "./coarrays_11_lf.out"],
        ])

    def test_quick_skips_only_reference_work_for_unchanged_inputs(self):
        sentinel = self.directory / "OpenCoarrays"
        sentinel.mkdir()
        (sentinel / "unowned").touch()
        (self.directory / "src").mkdir()
        (self.directory / "src/compiler.cpp").write_text("// compiler-only change\n")
        self.commit("src/compiler.cpp")
        result, calls = self.run_caffeine(CAF_IMAGES="3", LFORTRAN_TEST_SUITE="smoke")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assert_capability_coverage(calls, default_images="3")
        self.assertFalse(any(call["command"] in {"micromamba", "mpifort", "cmake", "cafrun", "pixi"}
                             for call in calls))
        self.assertFalse(any(call["command"] == "caf" and
                             call["reference"] == "coarray-reference"
                             for call in calls))
        self.assertTrue((sentinel / "unowned").exists())
        self.assertIn("unchanged", result.stdout + result.stderr)

    def test_full_or_changed_inputs_keep_reference_validation(self):
        source = self.directory / "integration_tests/coarrays_51_m.f90"
        source.write_text(source.read_text() + "! edited support file\n")
        self.commit("integration_tests/coarrays_51_m.f90")
        for scope, base in ((None, None), ("exhaustive", None), ("quick", None), ("quick", "")):
            with self.subTest(scope=scope, base=base):
                result, calls = self.run_caffeine(scope, base)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assert_capability_coverage(calls)
                references = [call for call in calls if call["command"] == "caf" and
                              call["args"] != ["--version"] and
                              call["reference"] == "coarray-reference"]
                self.assertEqual(len(references), 2)
                self.assertIn("integration_tests/coarrays_51_m.f90", references[1]["args"])
                self.assertEqual([call["args"] for call in calls if call["command"] == "cafrun" and
                                  call["args"] != ["--version"]],
                                 [["-np", "2", "./coarrays_03_gf.out"],
                                  ["-np", "4", "./coarrays_51_gf.out"]])
                self.assertTrue(any(call["command"] == "cmake" for call in calls))
                self.assertFalse((self.directory / "OpenCoarrays").exists())

    def test_macos_still_runs_unit_and_capability_tests_without_opencoarrays(self):
        # The environment's CC and CXX (Xcode's Clang in pixi.toml) are kept.
        cc, cxx = str(self.bin / "clang"), str(self.bin / "clang++")
        result, calls = self.run_caffeine("exhaustive", CI_OS="Darwin", CC=cc, CXX=cxx)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assert_capability_coverage(calls, cc=cc, cxx=cxx)
        self.assertFalse(any(call["command"] in {"mpifort", "cmake", "cafrun", "pixi"}
                             for call in calls))
        self.assertFalse(any(call["command"] == "caf" and
                             call["reference"] == "coarray-reference"
                             for call in calls))

    def test_default_image_count_is_four(self):
        # Tests that register no NUM_IMAGES run on 4 images unless CAF_IMAGES
        # says otherwise; the registered counts still apply.
        del self.env["CAF_IMAGES"]
        result, calls = self.run_caffeine("exhaustive", CI_OS="Darwin")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assert_capability_coverage(calls, default_images="4")

    def test_missing_fpm_fails_before_unit_tests(self):
        result, calls = self.run_caffeine(CI_FPM_PRESENT="false")
        self.assertEqual(result.returncode, 127, result.stdout + result.stderr)
        self.assertFalse({call["key"] for call in calls} & {"install.sh", "unit"})
        self.assertFalse(any(call["command"] == "micromamba" for call in calls))

    def test_reference_uses_owned_pixi_toolchain_not_runner_compilers(self):
        for scope in ("quick", "exhaustive"):
            with self.subTest(scope=scope):
                result, calls = self.run_caffeine(
                    scope, base="", CI_MPI_PRESENT="true", FC="/usr/bin/gfortran-15",
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assert_capability_coverage(calls)
                reference = [call for call in calls if call["command"] in
                             ("mpifort", "cmake", "caf", "cafrun") and
                             call["reference"] == "coarray-reference"]
                self.assertTrue(reference)
                for call in reference:
                    self.assertEqual(call["reference"], "coarray-reference", call)
                    self.assertEqual(call["env"]["FC"], "gfortran", call)
                configure = next(call for call in reference if call["command"] == "cmake")
                self.assertIn(f"-DCMAKE_Fortran_COMPILER={self.directory}/reference/bin/gfortran",
                              configure["args"])
                self.assertFalse(any(call["command"] == "micromamba" for call in calls))

    def test_missing_pixi_fails_without_runner_fallback(self):
        result, calls = self.run_caffeine("exhaustive", CI_PIXI_MISSING="true")
        self.assertEqual(result.returncode, 127, result.stdout + result.stderr)
        self.assertFalse({call["command"] for call in calls} &
                         {"mpifort", "cmake", "caf", "cafrun", "micromamba"})

    def test_unit_failure_stops_before_smoke_and_integration(self):
        result, calls = self.run_caffeine(CI_FAIL="unit")
        self.assertEqual(result.returncode, 42, result.stdout + result.stderr)
        self.assertFalse({call["key"] for call in calls} & {"make", "lfortran", "gasnetrun_smp"})

    def test_dependency_and_capability_failures_are_not_successes(self):
        cases = (
            ("fpm", "quick", "true"),
            ("install.sh", "quick", "true"), ("info", "quick", "true"),
            ("make", "quick", "true"), ("lfortran", "quick", "true"),
            ("gasnetrun_smp", "quick", "true"), ("mpifort", "exhaustive", "true"),
            ("opencoarrays-configure", "exhaustive", "true"),
            ("opencoarrays-build", "exhaustive", "true"),
            ("opencoarrays-install", "exhaustive", "true"),
            ("cmake", "exhaustive", "true"), ("caf", "exhaustive", "true"),
            ("cafrun", "exhaustive", "true"), ("sed", "exhaustive", "true"),
        )
        for failure, scope, present in cases:
            with self.subTest(failure=failure):
                for path in ("caffeine", "OpenCoarrays"):
                    shutil.rmtree(self.directory / path, ignore_errors=True)
                result, calls = self.run_caffeine(scope, CI_FAIL=failure, CI_FPM_PRESENT=present)
                self.assertEqual(result.returncode, 42, result.stdout + result.stderr)
                self.assertNotIn("All coarray runtime tests passed", result.stdout)
                if failure == "fpm":
                    self.assertFalse(any(call["command"] == "micromamba" for call in calls))

    def select_reference(self, base=None, head=None, **env):
        return subprocess.run(
            [sys.executable, str(ROOT / "ci/coarray_tests.py"), "reference",
             "--base", self.base if base is None else base,
             "--head", self.git_run("rev-parse", "HEAD") if head is None else head],
            cwd=self.directory, env=dict(self.env, **env), capture_output=True, text=True,
        )

    def test_reference_selection_tracks_edits_additions_renames_and_deletions(self):
        changes = (
            ("integration_tests/coarrays_03.f90", "! primary edit\n"),
            ("integration_tests/coarrays_51_m.f90", "! support edit\n"),
            ("ci/test_caffeine.sh", "# harness edit\n"),
            ("ci/coarray_tests.py", "# selector edit\n"),
            ("pixi.toml", "# reference toolchain edit\n"),
            (".github/workflows/Compiler-Compatibility-CI.yml", "# workflow edit\n"),
            (".github/workflows/Quick-Checks-CI.yml", "# caller edit\n"),
            ("integration_tests/unrelated.f90", "! unrelated integration edit\n"),
            ("src/compiler.cpp", "// compiler edit\n"),
        )
        for path, addition in changes:
            with self.subTest(path=path):
                target = self.directory / path
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_text((target.read_text() if target.exists() else "") + addition)
                head = self.commit(path)
                result = self.select_reference()
                self.assertEqual(result.returncode, 0, result.stderr)
                expected = path not in ("integration_tests/unrelated.f90", "src/compiler.cpp")
                self.assertEqual(result.stdout, f"{str(expected).lower()}\n", result.stderr)
                self.base = head
        for action in ("rename", "delete"):
            with self.subTest(action=action):
                path = "integration_tests/coarrays_03.f90"
                if action == "rename":
                    self.git_run("mv", path, "integration_tests/renamed.f90")
                else:
                    self.git_run("rm", "integration_tests/coarrays_51_m.f90")
                self.git_run("commit", "-qm", "Change coarray input")
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.base = self.git_run("rev-parse", "HEAD")

    def test_only_relevant_manifest_changes_request_reference_validation(self):
        original = self.manifest.read_text()
        changes = (
            (original + "RUN(NAME another LABELS llvm)\n", False),
            (original.replace("NUM_IMAGES=4", "NUM_IMAGES=8"), True),
            (original.replace("--separate-compilation", "--separate-compilation --fast"), True),
            (original.replace("coarrays_51_m.f90", "different_support.f90"), True),
            (original + "RUN(NAME new_coarray EXTRA_ARGS --coarray=true)\n", True),
            (original.replace("RUN(NAME coarrays_03 EXTRA_ARGS --coarray=true)\n", ""), True),
            (original.replace("coarrays_03", "renamed"), True),
            (original + "include(coarray_inputs.cmake)\n", True),
            (original + "macro(RUN)\nmessage(STATUS changed)\nendmacro(RUN)\n", True),
        )
        for manifest, expected in changes:
            with self.subTest(manifest=manifest):
                self.manifest.write_text(manifest)
                self.commit("integration_tests/CMakeLists.txt")
                result = self.select_reference()
                self.assertEqual(result.stdout, f"{str(expected).lower()}\n", result.stderr)
                self.manifest.write_text(original)
                self.base = self.commit("integration_tests/CMakeLists.txt")

    def test_missing_history_dirty_checkout_and_git_failures_are_conservative(self):
        for base, head in (("", None), ("0" * 40, None), ("f" * 40, None),
                           (None, ""), (None, "0" * 40), (None, "f" * 40)):
            with self.subTest(base=base, head=head):
                result = self.select_reference(base, head)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, "true\n")
                self.assertIn("conservative", result.stderr)
        result = self.select_reference(CI_FAIL="git")
        self.assertEqual(result.stdout, "true\n")
        self.assertIn("conservative", result.stderr)
        self.manifest.write_text(self.manifest.read_text() + "# uncommitted edit\n")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n")
        self.assertIn("conservative", result.stderr)
        self.commit("integration_tests/CMakeLists.txt")
        result = self.select_reference(head=self.base)
        self.assertEqual(result.stdout, "true\n")
        self.assertIn("checkout does not match", result.stderr)

    def test_quick_reference_selection_is_event_independent(self):
        for event in ("pull_request", "push", "workflow_dispatch"):
            with self.subTest(event=event):
                result = self.select_reference(GITHUB_EVENT_NAME=event)
                self.assertEqual(result.stdout, "false\n", result.stderr)
                self.assertIn("unchanged", result.stderr)
                result = self.select_reference(base="", GITHUB_EVENT_NAME=event)
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)

    def test_untracked_dependencies_never_silently_disable_reference_validation(self):
        source = self.directory / "integration_tests/coarrays_03.f90"
        for dependency in ("include 'shared.inc'", '#include "shared.h"',
                           "open(10, file='input.dat')", "use other_module",
                           "#define IMPORT use", "open &\n(10, file='input.dat')",
                           "inquire(file='input.dat', exist=exists)",
                           "write(10, *) value", "close(10, status='delete')",
                           "flush(10)", "rewind(10)", "backspace(10)",
                           "endfile(10)", "wait(10)",
                           "subroutine input() bind(c)",
                           "call get_environment_variable('DATA', data)"):
            with self.subTest(dependency=dependency):
                source.write_text("program coarrays_03\n" + dependency + "\nend program\n")
                self.base = self.commit("integration_tests/coarrays_03.f90")
                (self.directory / "input.dat").write_text("changed external input\n")
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("dependencies", result.stderr)

    def test_event_wait_is_not_a_file_dependency(self):
        source = self.directory / "integration_tests/coarrays_03.f90"
        for statements, dependency in (("event wait(ev)", False),
                                       ("event wait (ev, until_count=2)", False),
                                       ("EVENT WAIT(ev)", False),
                                       ("event wait(ev)\nwait(10)", True)):
            with self.subTest(statements=statements):
                source.write_text("program coarrays_03\n" + statements + "\nend program\n")
                self.base = self.commit("integration_tests/coarrays_03.f90")
                (self.directory / "input.dat").write_text("changed external input\n")
                result = self.select_reference()
                self.assertEqual(result.returncode, 0, result.stderr)
                if dependency:
                    self.assertEqual(result.stdout, "true\n", result.stderr)
                    self.assertIn("dependencies", result.stderr)
                else:
                    self.assertEqual(result.stdout, "false\n", result.stderr)
                    self.assertIn("unchanged", result.stderr)

    def test_changed_data_with_quoted_comments_or_continued_keywords_runs_reference(self):
        source = self.directory / "integration_tests/coarrays_03.f90"
        data = self.directory / "input.dat"
        cases = (
            ("ordinary", "open(unit=10, file='input.dat')\nread(10, *) value"),
            ("quoted-exclamation",
             "print *, '!'; open(unit=10, file='input.dat')\n"
             "print *, '!'; read(10, *) value"),
            ("continued-keywords", "op&\n&en(unit=10, file='input.dat')\nre&\n&ad(10, *) value"),
            ("continued-with-comments",
             "op& ! continued token\n! comment between lines\n"
             "&en(unit=10, file='input.dat')\nre&\n&ad(10, *) value"),
        )
        for name, statements in cases:
            with self.subTest(case=name):
                source.write_text(
                    "program coarrays_03\ninteger :: value[*]\n" + statements +
                    "\nclose(10)\nsync all\nif (value /= 42) error stop\nend program\n"
                )
                data.write_text("41\n")
                head = self.commit("integration_tests/coarrays_03.f90", "input.dat")
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("changed coarray sources", result.stderr)
                self.base = head
                data.write_text("42\n")
                self.commit("input.dat")
                self.assertEqual(self.git_run("diff", "--name-only", self.base, "HEAD"), "input.dat")
                result = self.select_reference()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)
                result, calls = self.run_caffeine()
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assert_capability_coverage(calls)
                self.assertIn("Run GFortran/OpenCoarrays reference validation: true", result.stdout)
                for command in ("mpifort", "caf", "cafrun"):
                    self.assertTrue(any(call["command"] == command for call in calls))
                self.base = self.git_run("rev-parse", "HEAD")

    def test_inquire_and_fixed_form_data_changes_run_reference(self):
        source = self.directory / "integration_tests/coarrays_03.f90"
        data = self.directory / "input.dat"
        original = self.manifest.read_text()
        support = self.directory / "integration_tests/input_support.f"
        support.write_text(
            "      subroutine load_value(value)\n"
            "      implicit none\n"
            "      integer :: value\n"
            "      o p e n(unit=10, file='input.dat')\n"
            "      r e a d(10, *) value\n"
            "      close(10)\n"
            "      end\n"
        )
        for name, statements, before, after in (
            ("inquire", "inquire(file='input.dat', size=value)", "42\n", "420\n"),
            ("computed-inquire",
             "character(9) :: path\npath = 'input' // '.dat'\n"
             "inquire(file=path, size=value)", "42\n", "420\n"),
            ("fixed-form-support", "call load_value(value)", "3\n", "4\n"),
        ):
            with self.subTest(case=name):
                self.manifest.write_text(original.replace(
                    "RUN(NAME coarrays_03 EXTRA_ARGS --coarray=true)",
                    "RUN(NAME coarrays_03 EXTRA_ARGS --coarray=true EXTRAFILES input_support.f)"
                    if name == "fixed-form-support" else
                    "RUN(NAME coarrays_03 EXTRA_ARGS --coarray=true)",
                ))
                source.write_text(
                    "program coarrays_03\nimplicit none\ninteger :: value[*]\n" + statements +
                    "\nprint *, value\nsync all\nif (value /= 3) error stop 1\nend program\n"
                )
                data.write_text(before)
                self.base = self.commit("integration_tests", "input.dat")
                data.write_text(after)
                self.commit("input.dat")
                self.assertEqual(self.git_run("diff", "--name-only", self.base, "HEAD"), "input.dat")
                result = self.select_reference()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)
                result, calls = self.run_caffeine()
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assert_capability_coverage(calls)
                for command in ("mpifort", "caf", "cafrun"):
                    self.assertTrue(any(call["command"] == command for call in calls))

    def test_file_queries_do_not_make_other_sources_unrelated(self):
        source = self.directory / "integration_tests/coarrays_03.f90"
        for path in ("src/compiler.cpp", "integration_tests/unrelated.f90"):
            with self.subTest(path=path):
                data = self.directory / path
                data.parent.mkdir(parents=True, exist_ok=True)
                if not data.exists():
                    data.write_text("// compiler source\n")
                source.write_text(
                    "program coarrays_03\ninteger :: value[*]\n"
                    f"inquire(file='{path}', size=value)\n"
                    "sync all\nend program\n"
                )
                self.base = self.commit("integration_tests/coarrays_03.f90", path)
                data.write_text(data.read_text() + "\n")
                self.commit(path)
                self.assertEqual(self.git_run("diff", "--name-only", self.base, "HEAD"), path)
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)

    def test_data_support_and_unknown_paths_are_conservative_without_source_hints(self):
        paths = (
            "input.dat", "input", "input with spaces.bin", "input.f90", "compiler.cpp",
            "integration_tests/input.dat", "integration_tests/data/input.csv",
            "integration_tests/shared.inc", "integration_tests/input_support.f",
            "integration_tests/preprocessed_support.F90", "integration_tests/input_support.c",
            "integration_tests/input_support.f90", "tests/input.txt", "src/input.dat",
            "settings.json",
        )
        for path in paths:
            with self.subTest(path=path):
                target = self.directory / path
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_text("unidentified input\n")
                head = self.commit(path)
                result = self.select_reference()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)
                self.base = head
        data = self.directory / "input.dat"
        for action in ("edit", "rename", "delete"):
            with self.subTest(action=action):
                if action == "edit":
                    data.write_text("changed input\n")
                    self.commit("input.dat")
                elif action == "rename":
                    self.git_run("mv", "input.dat", "renamed.dat")
                    self.git_run("commit", "-qm", "Rename data")
                else:
                    self.git_run("rm", "renamed.dat")
                    self.git_run("commit", "-qm", "Delete data")
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)
                self.base = self.git_run("rev-parse", "HEAD")

    def test_unknown_coarray_source_forms_and_options_are_conservative(self):
        original = self.manifest.read_text()
        for index, (suffix, option) in enumerate((
            (".f", ""), (".F", ""), (".for", ""), (".F90", ""), (".c", ""), (".inc", ""),
            (".f90", "--fixed-form"), (".f90", "--cpp"), (".f90", "-Iincludes"),
        )):
            with self.subTest(suffix=suffix, option=option):
                support = f"input_support_{index}{suffix}"
                (self.directory / "integration_tests" / support).write_text("! support source\n")
                self.manifest.write_text(original.replace(
                    "--coarray=true)", f"--coarray=true {option} EXTRAFILES {support})",
                ))
                self.base = self.commit("integration_tests")
                result = self.select_reference()
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)

    def test_only_simple_standalone_noncoarray_source_changes_can_skip_reference(self):
        source = self.directory / "integration_tests/unrelated.f90"
        original = source.read_text()
        for body, expected in (
            ("program unrelated\ninteger :: x\nx = 1\nend program\n", False),
            ("module support\nend module\n", True),
            ("subroutine support\nend subroutine\n", True),
            ("function support()\nend function\n", True),
            ("program unrelated\nend program\nmodule support\nend module\n", True),
            ("program unrelated\ninclude 'shared.inc'\nend program\n", True),
            ("#include \"shared.inc\"\nprogram unrelated\nend program\n", True),
            ("program unrelated\ncontains\nsubroutine sub()\nend subroutine\nend program\n", True),
            ("program unre&\n&lated\nend program\n", True),
        ):
            with self.subTest(body=body):
                source.write_text(body)
                self.commit("integration_tests/unrelated.f90")
                result = self.select_reference()
                self.assertEqual(result.stdout, f"{str(expected).lower()}\n", result.stderr)
                source.write_text(original)
                self.base = self.commit("integration_tests/unrelated.f90")
        source.write_text("module support\nend module\n")
        self.base = self.commit("integration_tests/unrelated.f90")
        source.write_text(original)
        self.commit("integration_tests/unrelated.f90")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n", result.stderr)

    def test_ambiguous_unrelated_source_files_and_read_failures_are_conservative(self):
        source = self.directory / "integration_tests/unrelated.f90"
        source.write_bytes(b"\xff\n")
        self.commit("integration_tests/unrelated.f90")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n", result.stderr)
        self.assertIn("decode", result.stderr)
        source.unlink()
        source.symlink_to("coarrays_03.f90")
        self.commit("integration_tests/unrelated.f90")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n", result.stderr)
        self.assertIn("non-regular", result.stderr)

    def test_simple_noncoarray_additions_renames_and_deletions_keep_the_fast_path(self):
        source = self.directory / "integration_tests/another.f90"
        registration = "RUN(NAME another LABELS gfortran llvm)\n"
        source.write_text("program another\nend program another\n")
        self.manifest.write_text(self.manifest.read_text() + registration)
        self.commit("integration_tests")
        result = self.select_reference()
        self.assertEqual(result.stdout, "false\n", result.stderr)
        self.base = self.git_run("rev-parse", "HEAD")
        self.git_run("mv", "integration_tests/another.f90", "integration_tests/renamed.f90")
        self.manifest.write_text(self.manifest.read_text().replace(registration, registration.replace(
            "another", "renamed",
        )))
        self.commit("integration_tests")
        result = self.select_reference()
        self.assertEqual(result.stdout, "false\n", result.stderr)
        self.base = self.git_run("rev-parse", "HEAD")
        self.git_run("rm", "integration_tests/renamed.f90")
        self.manifest.write_text(self.manifest.read_text().replace(
            registration.replace("another", "renamed"), "",
        ))
        self.commit("integration_tests")
        result = self.select_reference()
        self.assertEqual(result.stdout, "false\n", result.stderr)

    def test_ambiguous_module_dependencies_are_conservative(self):
        source = self.directory / "integration_tests/coarrays_03.f90"
        cases = (
            "print *, '!'; use other_module",
            "us&\n&e other_module",
            "use &\nother_module",
            "use other_module ! ; module other_module",
            "use other_module\nprint *, '; module other_module'",
            "100 use other_module",
            "submodule(other_module) child",
        )
        for statements in cases:
            with self.subTest(statements=statements):
                source.write_text(statements + "\n")
                self.base = self.commit("integration_tests/coarrays_03.f90")
                (self.directory / "other_module.f90").write_text(statements + "\n")
                self.commit("other_module.f90")
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n", result.stderr)
                self.assertIn("conservative", result.stderr)

    def test_actual_coarray_sources_keep_the_compiler_only_fast_path(self):
        spec = importlib.util.spec_from_file_location("coarray_tests", ROOT / "ci/coarray_tests.py")
        helper = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(helper)
        manifest = (INTEGRATION / "CMakeLists.txt").read_text()
        self.manifest.write_text(manifest)
        for test in helper.parse_tests(manifest):
            for source in (test[0], *test[3].split()):
                shutil.copyfile(ROOT / source, self.directory / source)
        unrelated = self.directory / "integration_tests/expr_02.f90"
        shutil.copyfile(INTEGRATION / "expr_02.f90", unrelated)
        self.base = self.commit("integration_tests")
        (self.directory / "src").mkdir()
        (self.directory / "src/compiler.cpp").write_text("// compiler-only change\n")
        self.commit("src/compiler.cpp")
        result = self.select_reference()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "false\n", result.stderr)
        self.assertIn("unchanged", result.stderr)
        self.base = self.git_run("rev-parse", "HEAD")
        unrelated.write_text(unrelated.read_text() + "! unrelated regression edit\n")
        self.commit("integration_tests/expr_02.f90")
        result = self.select_reference()
        self.assertEqual(result.stdout, "false\n", result.stderr)
        self.assertIn("unchanged", result.stderr)

    def test_diff_and_source_read_errors_never_report_unchanged(self):
        for command in ("diff", "show", "ls-tree"):
            with self.subTest(command=command):
                result = self.select_reference(CI_GIT_FAIL=command)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(result.stdout, "true\n")
                self.assertIn("conservative", result.stderr)
                self.assertIn("42", result.stderr)
        result, calls = self.run_caffeine(CI_GIT_FAIL="diff")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("conservative", result.stderr)
        self.assertTrue(any(call["command"] == "cafrun" for call in calls))
        self.assert_capability_coverage(calls)
        source = self.directory / "integration_tests/coarrays_03.f90"
        source.write_bytes(b"\xff\n")
        self.base = self.commit("integration_tests/coarrays_03.f90")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n", result.stderr)
        self.assertIn("decode", result.stderr)

    def test_invalid_registrations_surface_errors_before_setup(self):
        for manifest in ("RUN(NAME ${test} EXTRA_ARGS --coarray=true)\n",
                         'RUN(NAME coarrays_03 EXTRA_ARGS --coarray=true ")\n'):
            with self.subTest(manifest=manifest):
                self.manifest.write_text(manifest)
                self.base = self.commit("integration_tests/CMakeLists.txt")
                result = self.select_reference()
                self.assertEqual(result.stdout, "true\n")
                self.assertIn("conservative", result.stderr)
                result, calls = self.run_caffeine()
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("ValueError", result.stderr)
                self.assertFalse({call["key"] for call in calls} &
                                 {"micromamba", "install.sh", "unit", "lfortran"})

    def test_unknown_cmake_includes_remain_conservative_when_the_manifest_is_unchanged(self):
        self.manifest.write_text(self.manifest.read_text() + "include(test_inputs.cmake)\n")
        include = self.directory / "integration_tests/test_inputs.cmake"
        include.write_text("# input dependency\n")
        self.base = self.commit("integration_tests")
        include.write_text("# changed input dependency\n")
        self.commit("integration_tests/test_inputs.cmake")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n")
        self.assertIn("CMake dependencies", result.stderr)

    def test_all_registered_sources_match_the_existing_manifest_selection(self):
        spec = importlib.util.spec_from_file_location("coarray_tests", ROOT / "ci/coarray_tests.py")
        helper = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(helper)
        source = (INTEGRATION / "CMakeLists.txt").read_text()
        expected = []
        for line in source.splitlines():
            if line.strip().startswith("RUN(") and "coarray=true" in line:
                fields = "NAME|NUM_IMAGES|LABELS|EXTRAFILES|EXTRA_ARGS"
                data = dict(re.findall(rf"({fields})[ =]\s*(.*?)(?=\s+(?:{fields})[ =]|\))", line))
                expected.append((
                    f"integration_tests/{data['NAME']}.f90", data.get("NUM_IMAGES", ""),
                    data.get("EXTRA_ARGS", ""),
                    " ".join(f"integration_tests/{path}" for path in data.get("EXTRAFILES", "").split()),
                ))
        self.assertTrue(expected)
        self.assertEqual([test[:4] for test in helper.parse_tests(source)], expected)
        parsed = helper.parse_tests(
            "# RUN(NAME ignored EXTRA_ARGS --coarray=true)\n"
            "RUN(\n NAME multi\n EXTRA_ARGS --coarray=true\n EXTRAFILES helper.f90\n NUM_IMAGES 4)\n"
        )
        self.assertEqual(parsed, [
            ("integration_tests/multi.f90", "4", "--coarray=true", "integration_tests/helper.f90", ())
        ])
        for invalid in ("RUN(NAME ${name} EXTRA_ARGS --coarray=true)",
                        "RUN(NAME a COPY_TO_BIN data EXTRA_ARGS --coarray=true)",
                        "RUN(NAME a EXTRA_ARGS --coarray=true NUM_IMAGES=0)",
                        "RUN(NAME a EXTRA_ARGS --coarray=true EXTRAFILES ../outside.f90)",
                        "RUN(NAME a EXTRA_ARGS --coarray=true)\nRUN(NAME a EXTRA_ARGS --coarray=true)"):
            with self.subTest(invalid=invalid), self.assertRaises(ValueError):
                helper.parse_tests(invalid)

    def test_bad_scope_or_manifest_fails_before_dependency_setup(self):
        result, calls = self.run_caffeine("unknown")
        self.assertEqual(result.returncode, 2)
        self.assertFalse(any(call["command"] == "micromamba" for call in calls))
        self.manifest.write_text("RUN(NAME unrelated LABELS llvm)\n")
        result, calls = self.run_caffeine("exhaustive")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("no coarray tests found", result.stderr)
        self.assertFalse(any(call["command"] == "micromamba" for call in calls))

    def test_failed_selector_does_not_silently_skip_reference_work(self):
        helper = self.directory / "ci/coarray_tests.py"
        for script, expected in (("import sys; sys.exit(42)\n", 42),
                                 ("print('unexpected')\n", 2)):
            with self.subTest(script=script):
                helper.write_text(script)
                result, calls = self.run_caffeine()
                self.assertEqual(result.returncode, expected, result.stdout + result.stderr)
                self.assertFalse({call["key"] for call in calls} &
                                 {"micromamba", "install.sh", "unit", "lfortran"})

    def test_nonancestor_history_is_conservative(self):
        self.git_run("checkout", "-q", "--orphan", "new-history")
        self.git_run("commit", "-qm", "New root")
        result = self.select_reference()
        self.assertEqual(result.stdout, "true\n")
        self.assertIn("conservative", result.stderr)


class MergebotTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        spec = importlib.util.spec_from_file_location(
            "mergebot", ROOT / ".agents/skills/mergebot/scripts/mergebot.py")
        cls.bot = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(cls.bot)

    def setUp(self):
        temporary = tempfile.TemporaryDirectory(prefix="mergebot-tests-")
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        (self.directory / "locks").mkdir()
        state_patch = patch.object(self.bot, "state_dir", return_value=self.directory)
        state_patch.start()
        self.addCleanup(state_patch.stop)
        self.bot._cache.clear()
        self.label = {"id": "L", "createdAt": "2026-11-13T10:30:00Z",
                      "actor": {"login": "maintainer"},
                      "label": {"name": "auto-merge"}, "__typename": "LabeledEvent"}
        self.runs = [self.quick_run("H", "2026-11-13T10:00:00Z")]
        self.bot.save_pr_state(1, {"label_id": "L", "approved_head": "H", "method": "merge"})

    def info(self, **overrides):
        info = {
            "number": 1, "open": True, "labeled": True, "label_id": "L",
            "approval_problem": None, "approval_pending": None,
            "head": "H", "approved_head": "H", "method": "merge", "rebase": None,
            "head_repo": "contributor/lfortran", "head_branch": "feature",
            "draft": False, "ci": "success", "conflicts": [], "mergeable": "MERGEABLE",
            "lock": None, "head_bot_pushed": False,
            "quick_run": {"id": 10, "attempt": 1, "status": "completed",
                          "conclusion": "success"},
        }
        info.update(overrides)
        return info

    def args(self, **overrides):
        args = dict(number=1, reason="validation evidence", reason_file=None,
                    expect="H", owner="worker", worktree=str(self.directory), base="main",
                    needs_review=False, verdict="same", allow_red_main=False,
                    subject=None, body_file=None, draft=False, method="merge",
                    squash=False)
        args.update(overrides)
        return SimpleNamespace(**args)

    @staticmethod
    def quick_run(sha, created, id=10):
        return {"id": id, "event": "pull_request", "head_sha": sha, "created_at": created,
                "head_branch": "feature",
                "head_repository": {"full_name": "contributor/lfortran"},
                "run_attempt": 1, "status": "completed", "conclusion": "success",
                "html_url": f"run/{id}"}

    @staticmethod
    def force_push(sha, created):
        return {"__typename": "HeadRefForcePushedEvent", "createdAt": created,
                "afterCommit": sha and {"oid": sha}}

    def fetch_facts(self, head="H", runs=None, nodes=(), can_write=True):
        pr = {
            "title": "PR", "state": "OPEN", "createdAt": "2026-11-13T09:00:00Z",
            "baseRefName": "main", "headRefOid": head,
            "headRefName": "feature", "headRepository": {"nameWithOwner": "contributor/lfortran"},
            "author": {"login": "contributor"}, "isDraft": False,
            "maintainerCanModify": True, "mergeable": "CONFLICTING",
            "labels": {"nodes": [{"name": "auto-merge"}]},
        }
        runs = self.runs if runs is None else runs

        def items(path, key):
            return runs if "/actions/workflows/" in path else []

        with patch.object(self.bot, "load_pr", return_value=(pr, [self.label, *nodes])), \
                patch.object(self.bot, "login", return_value="maintainer"), \
                patch.object(self.bot, "can_write", return_value=can_write), \
                patch.object(self.bot, "gh_items", side_effect=items), \
                patch.object(self.bot, "required_checks", return_value={"A"}):
            return self.bot.facts(1, with_conflicts=False)

    def test_head_pushed_before_label_is_approved_while_conflicting(self):
        # The head's Quick run predates the label; main moved and now conflicts.
        self.bot.save_pr_state(1, {"label_id": "L"})
        info = self.fetch_facts()
        self.assertIsNone(info["approval_problem"])
        self.assertIsNone(info["approval_pending"])
        self.assertEqual(info["approved_head"], "H")
        self.assertEqual(info["quick_run"]["id"], 10)
        with patch.object(self.bot, "facts", return_value=info), patch.object(self.bot, "comment"):
            self.bot.cmd_pickup(self.args())
        self.assertEqual(self.bot.pr_state(1, "L")["approved_head"], "H")

    def test_unprovable_head_is_rejected_not_assumed(self):
        self.bot.save_pr_state(1, {"label_id": "L"})
        for runs in ([], [self.quick_run("G", "2026-11-13T10:00:00Z")]):
            with self.subTest(runs=runs):
                info = self.fetch_facts(runs=runs)
                self.assertIn("cannot prove", info["approval_problem"])
                self.assertIsNone(info["approved_head"])
                with patch.object(self.bot, "facts", return_value=info), \
                        patch.object(self.bot, "gh") as gh:
                    with self.assertRaisesRegex(SystemExit, "cannot prove"):
                        self.bot.cmd_pickup(self.args())
                    gh.assert_not_called()

    def test_push_at_or_after_label_is_rejected(self):
        self.bot.save_pr_state(1, {"label_id": "L"})
        for time in (self.label["createdAt"], "2026-11-13T10:31:00Z"):
            with self.subTest(time=time):
                info = self.fetch_facts(runs=self.runs + [self.quick_run("H", time, id=11)])
                self.assertIn("at or after the label", info["approval_problem"])

    def test_force_push_back_to_an_older_head_after_label_is_rejected(self):
        # H was pushed, then X (conflicting, so no run) was labeled; the
        # return to H needs a force-push, which the timeline timestamps.
        self.bot.save_pr_state(1, {"label_id": "L"})
        info = self.fetch_facts(nodes=[self.force_push("H", "2026-11-13T10:31:00Z")])
        self.assertIn("at or after the label", info["approval_problem"])
        info = self.fetch_facts(nodes=[self.force_push(None, "2026-11-13T10:31:00Z")])
        self.assertIn("unknown", info["approval_problem"])

    def test_force_push_before_label_is_evidence(self):
        evidence = self.bot.push_evidence(
            [self.label, self.force_push("X", "2026-11-13T10:10:00Z")], self.runs)
        self.assertIsNone(self.bot.labeled_head_problem(self.label["createdAt"], "X", evidence))
        self.assertIn("cannot prove",
                      self.bot.labeled_head_problem(self.label["createdAt"], "H", evidence))

    def test_simultaneous_evidence_for_two_heads_is_not_proof(self):
        evidence = [("2026-11-13T10:00:00Z", "H"), ("2026-11-13T10:00:00Z", "X")]
        self.assertIn("cannot prove",
                      self.bot.labeled_head_problem(self.label["createdAt"], "H", evidence))

    def test_journal_is_authoritative_after_pickup(self):
        # Mergebot's own rebases come after the label; the journal approves them.
        info = self.fetch_facts(runs=self.runs + [self.quick_run("H", "2026-11-13T11:00:00Z", 11)])
        self.assertIsNone(info["approval_problem"])
        self.assertEqual(info["quick_run"]["id"], 11)

    def test_labeler_must_have_write_access(self):
        self.assertIn("write access", self.fetch_facts(can_write=False)["approval_problem"])

    def test_comment_markers_never_authorize_a_head_or_method(self):
        nodes = [{
            "__typename": "IssueComment", "author": {"login": "maintainer"},
            "createdAt": "2026-11-13T10:31:00Z", "url": "comment",
            "body": "<!-- mergebot:pushed sha=X from=H -->\n"
                    "<!-- mergebot:approved sha=X method=squash -->",
        }]
        info = self.fetch_facts(head="X", nodes=nodes)
        self.assertIn("head changed", info["approval_problem"])
        self.assertEqual(info["method"], "merge")

    def test_relabel_does_not_reuse_old_approval_or_method(self):
        self.label["id"] = "new-label"
        info = self.fetch_facts(head="X", runs=[self.quick_run("X", "2026-11-13T10:00:00Z")])
        self.assertIsNone(info["approval_problem"])
        self.assertEqual(info["approved_head"], "X")
        self.assertIsNone(info["method"])

    def test_push_with_same_timestamp_is_not_approved_by_date(self):
        self.assertIn("head changed", self.fetch_facts(head="X")["approval_problem"])

    def test_pending_rebase_is_not_approved_until_completed(self):
        transition = dict(head="B", before=None, owner="worker", status="pushed")
        self.bot.save_pr_state(1, {"label_id": "L", "approved_head": "H", "method": "merge",
                                  "rebase": transition, "pushes": [{"from": "H", "head": "B"}]})
        info = self.fetch_facts(head="B")
        self.assertIsNone(info["approval_problem"])
        self.assertIn("unfinished", info["approval_pending"])
        with self.assertRaisesRegex(SystemExit, "unfinished"):
            self.bot.require_approved(info)
        self.bot.cmd_lock(self.args())
        with patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "clean_head", return_value="B"), \
                patch.object(self.bot, "comment"):
            self.bot.cmd_complete(self.args(expect="B"))
        self.assertIsNone(self.fetch_facts(head="B")["approval_pending"])
        self.assertEqual(self.bot.pr_state(1, "L")["approved_head"], "B")

    def test_completion_can_switch_to_squash_when_landed_changes_dropped_out(self):
        self.bot.save_pr_state(1, {"label_id": "L", "approved_head": "H", "method": "merge",
                                  "rebase": {"head": "B", "owner": "worker"}})
        self.bot.cmd_lock(self.args())
        info = self.info(head="B", rebase={"head": "B", "owner": "worker"},
                         approval_pending="unfinished")
        with patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "clean_head", return_value="B"), \
                patch.object(self.bot, "cmd_reject") as reject, \
                patch.object(self.bot, "comment") as comment:
            with self.assertRaisesRegex(SystemExit, "equivalent rebase"):
                self.bot.cmd_complete(self.args(expect="B", verdict="changed", squash=True))
            reject.assert_not_called()
            self.bot.cmd_complete(self.args(expect="B", squash=True))
        state = self.bot.pr_state(1, "L")
        self.assertEqual((state["approved_head"], state["method"]), ("B", "squash"))
        self.assertIn("Switching to **squash**", comment.call_args.args[1])

    def test_completion_rejects_a_different_final_head(self):
        self.bot.cmd_lock(self.args())
        info = self.info(rebase={"head": "B", "owner": "worker"}, head="B",
                         approval_pending="unfinished")
        with patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "clean_head", return_value="C"):
            with self.assertRaisesRegex(SystemExit, "worktree"):
                self.bot.cmd_complete(self.args(expect="B"))
        self.assertEqual(self.bot.pr_state(1, "L")["approved_head"], "H")

    def test_failed_push_leaves_pending_not_approved(self):
        self.bot.cmd_lock(self.args())

        def run(command, **kwargs):
            if command[:2] == ["git", "push"]:
                raise SystemExit("push failed")
            return SimpleNamespace(returncode=0)

        with patch.object(self.bot, "facts", return_value=self.info()), \
                patch.object(self.bot, "clean_head", return_value="B"), \
                patch.object(self.bot, "fetch", return_value="main"), \
                patch.object(self.bot, "check_commits"), \
                patch.object(self.bot, "run", side_effect=run), \
                patch.object(self.bot, "comment") as comment:
            with self.assertRaisesRegex(SystemExit, "push failed"):
                self.bot.cmd_push(self.args())
            comment.assert_not_called()
        state = self.bot.pr_state(1, "L")
        self.assertEqual(state["approved_head"], "H")
        self.assertEqual(state["rebase"]["status"], "prepared")
        self.assertIn("unfinished", self.fetch_facts(head="B")["approval_pending"])

    def test_changed_rebase_revokes_label_before_push(self):
        self.bot.cmd_lock(self.args())
        actions = []

        def run(command, **kwargs):
            if command[:2] == ["git", "push"]:
                actions.append("push")
            return SimpleNamespace(returncode=0)

        with patch.object(self.bot, "facts", return_value=self.info()), \
                patch.object(self.bot, "clean_head", return_value="B"), \
                patch.object(self.bot, "fetch", return_value="main"), \
                patch.object(self.bot, "check_commits"), \
                patch.object(self.bot, "run", side_effect=run), \
                patch.object(self.bot, "cmd_reject", side_effect=lambda args: actions.append("reject")), \
                patch.object(self.bot, "comment"), patch("builtins.print"):
            self.bot.cmd_push(self.args(needs_review=True))
        self.assertEqual(actions, ["reject", "push"])
        self.assertEqual(self.bot.pr_state(1, "L")["approved_head"], "H")

    def test_pr_bug_verdict_is_rejected_as_draft(self):
        self.bot.cmd_lock(self.args())
        info = self.info(head="B", rebase={"head": "B", "owner": "worker"},
                         approval_pending="unfinished")
        with patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "clean_head", return_value="B"), \
                patch.object(self.bot, "cmd_reject") as reject:
            self.bot.cmd_complete(self.args(expect="B", verdict="pr-bug"))
        self.assertTrue(reject.call_args.args[0].draft)

    def test_merge_rejects_active_and_expired_locks(self):
        for stale in (False, True):
            with self.subTest(stale=stale), \
                    patch.object(self.bot, "paused", return_value=False), \
                    patch.object(self.bot, "facts", return_value=self.info(
                        lock={"owner": "worker", "stale": stale})), \
                    patch.object(self.bot, "main_state", return_value={"blocked": False}), \
                    patch.object(self.bot, "gh") as gh:
                with self.assertRaisesRegex(SystemExit, "rebase lock"):
                    self.bot.cmd_merge(self.args())
                gh.assert_not_called()

    def test_merge_allows_pending_main_but_not_suspected_main_failure(self):
        for blocked in (False, True):
            with self.subTest(blocked=blocked), \
                    patch.object(self.bot, "paused", return_value=False), \
                    patch.object(self.bot, "facts", return_value=self.info()), \
                    patch.object(self.bot, "main_state", return_value={"green": False, "blocked": blocked}), \
                    patch.object(self.bot, "comment"), patch.object(self.bot, "gh") as gh:
                if blocked:
                    with self.assertRaisesRegex(SystemExit, "suspected"):
                        self.bot.cmd_merge(self.args())
                    gh.assert_not_called()
                else:
                    self.bot.cmd_merge(self.args())
                    self.assertIn("--match-head-commit", gh.call_args.args)

    def test_merge_waits_for_current_quick_attempt(self):
        info = self.info(quick_run={"status": "in_progress", "conclusion": None})
        with patch.object(self.bot, "paused", return_value=False), \
                patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "main_state", return_value={"blocked": False}), \
                patch.object(self.bot, "gh") as gh:
            with self.assertRaisesRegex(SystemExit, "Quick run"):
                self.bot.cmd_merge(self.args())
            gh.assert_not_called()

    def test_unfinished_rebase_cannot_be_unlocked(self):
        self.bot.cmd_lock(self.args())
        self.bot.save_pr_state(1, {"label_id": "L", "rebase": {"head": "B"}})
        with patch.object(self.bot, "facts", return_value=self.info()):
            with self.assertRaisesRegex(SystemExit, "unfinished rebase"):
                self.bot.cmd_unlock(self.args())
        self.assertIsNotNone(self.bot.lock_info(1))

    def test_new_label_can_retire_an_old_interrupted_rebase(self):
        self.bot.cmd_lock(self.args())
        self.bot.save_pr_state(1, {"label_id": "old-label", "rebase": {"head": "B"}})
        with patch.object(self.bot, "facts", return_value=self.info(label_id="new-label")):
            self.bot.cmd_unlock(self.args())
        self.assertIsNone(self.bot.lock_info(1))

    def test_merge_method_cannot_race_with_rebase_worker(self):
        with patch.object(self.bot, "facts", return_value=self.info(lock={"owner": "worker"})):
            with self.assertRaisesRegex(SystemExit, "wait for the rebase worker"):
                self.bot.cmd_squash(self.args())

    def test_wrong_worker_cannot_push_or_unlock(self):
        self.bot.cmd_lock(self.args())
        with patch.object(self.bot, "facts", return_value=self.info()):
            with self.assertRaisesRegex(SystemExit, "not locked"):
                self.bot.cmd_push(self.args(owner="other"))
        with self.assertRaisesRegex(SystemExit, "not locked"):
            self.bot.cmd_unlock(self.args(owner="other"))

    def test_partial_failure_still_counts_as_in_flight(self):
        info = self.info(ci="failure", quick_run={"status": "in_progress"})
        with patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "main_state", return_value={}), \
                patch.object(self.bot, "paused", return_value=False), \
                patch.object(self.bot, "login", return_value="maintainer"), \
                patch("builtins.print") as output:
            self.bot.cmd_status(SimpleNamespace(numbers=[1]))
        self.assertEqual(json.loads(output.call_args.args[0])["in_flight"], 1)

    def test_rerun_waits_for_the_whole_workflow(self):
        info = self.info(quick_run={"status": "in_progress", "conclusion": None})
        with patch.object(self.bot, "facts", return_value=info), \
                patch.object(self.bot, "gh") as gh, patch("builtins.print") as output:
            self.bot.cmd_rerun(self.args())
        gh.assert_not_called()
        self.assertIn("still running", output.call_args.args[0])

    def main_run(self, id, sha, conclusion=None, attempt=1):
        return {"id": id, "head_sha": sha, "conclusion": conclusion,
                "status": "completed" if conclusion else "in_progress",
                "run_attempt": attempt, "html_url": f"run/{id}"}

    def main_status(self, runs, sha="new", jobs=(), previous="failure"):
        def response(*args):
            if "/attempts/" in args[1]:
                return {"conclusion": previous}
            return {"workflow_runs": runs}
        with patch.object(self.bot, "gh_json", side_effect=response), \
                patch.object(self.bot, "gh", return_value=sha), \
                patch.object(self.bot, "gh_items", return_value=list(jobs)):
            return self.bot.main_state()

    def test_main_pending_does_not_wait_for_previous_success(self):
        state = self.main_status([self.main_run(2, "new")])
        self.assertFalse(state["green"])
        self.assertFalse(state["blocked"])

    def test_main_failed_job_blocks_before_workflow_finishes(self):
        state = self.main_status([self.main_run(2, "new"), self.main_run(1, "old", "success")],
                                 jobs=[{"conclusion": "failure"}])
        self.assertTrue(state["blocked"])

    def test_cancelled_main_run_does_not_hide_an_already_failed_job(self):
        state = self.main_status([self.main_run(2, "new", "cancelled"),
                                  self.main_run(1, "old", "success")],
                                 jobs=[{"conclusion": "failure"}])
        self.assertTrue(state["blocked"])

    def test_main_failure_stays_blocked_through_rerun_and_clears_on_success(self):
        self.assertTrue(self.main_status([self.main_run(2, "new", "failure")])["blocked"])
        self.assertTrue(self.main_status([
            self.main_run(2, "new", attempt=2), self.main_run(1, "old", "success")])["blocked"])
        self.assertFalse(self.main_status([self.main_run(2, "new", "success", attempt=2)])["blocked"])

    def test_fresh_session_recovers_failed_main_attempt(self):
        state = self.main_status([self.main_run(2, "new", attempt=2),
                                  self.main_run(1, "old", "success")])
        self.assertTrue(state["blocked"])

    def test_newer_green_main_clears_older_failure(self):
        self.main_status([self.main_run(2, "bad", "failure")], sha="bad")
        state = self.main_status([self.main_run(3, "new", "success"),
                                  self.main_run(2, "bad", "failure")])
        self.assertFalse(state["blocked"])

    def test_main_suspicion_persists_until_qualifying_success(self):
        with patch.object(self.bot, "facts", return_value=self.info()), \
                patch.object(self.bot, "main_state", return_value={
                    "green": False, "sha": "new", "run_floor": 2}), \
                patch.object(self.bot, "comment"):
            self.bot.cmd_suspect_main(self.args())
        self.assertTrue(self.main_status([self.main_run(2, "new"),
                                          self.main_run(1, "old", "success")])["blocked"])
        self.assertFalse(self.main_status([self.main_run(2, "new", "success")])["blocked"])

    def test_status_does_not_overwrite_concurrent_main_suspicion(self):
        path = self.directory / "main-suspicions" / "2.json"
        suspicion = {"head": "P", "main_sha": "new", "run_floor": 2, "reason": "shared failure"}

        def jobs(*args):
            self.bot.write_json(path, suspicion)
            return []

        with patch.object(self.bot, "gh_json", return_value={
                "workflow_runs": [self.main_run(2, "new"), self.main_run(1, "old", "success")]}), \
                patch.object(self.bot, "gh", return_value="new"), \
                patch.object(self.bot, "gh_items", side_effect=jobs):
            result = self.bot.main_state()
        self.assertTrue(result["blocked"])
        self.assertEqual(result["suspicions"]["2"], suspicion)
        self.assertEqual(json.loads(path.read_text()), suspicion)

    def test_ci_state_uses_the_latest_required_check_runs(self):
        def run(id, name, status="completed", conclusion="success"):
            return {"id": id, "name": name, "status": status, "conclusion": conclusion}

        required = {"A", "B"}
        self.assertEqual(self.bot.ci_state(required, [run(1, "A"), run(2, "B")]),
                         ("success", []))
        self.assertEqual(self.bot.ci_state(required, [run(1, "A")]), ("pending", []))
        self.assertEqual(self.bot.ci_state(required, [
            run(1, "A", conclusion="failure"), run(2, "B", "in_progress", None)]),
            ("failure", ["A"]))
        # A rerun supersedes the failed attempt; optional checks do not matter.
        self.assertEqual(self.bot.ci_state(required, [
            run(1, "A", conclusion="failure"), run(3, "A"), run(2, "B"),
            run(4, "C", conclusion="failure")]), ("success", []))

    def test_vague_subjects(self):
        for subject in ("fix", "Fix typo", "update", "wip", "fix: tests",
                        "Address review comments", "Apply suggestions from code review",
                        "fixup! fix: x", "Update reference tests"):
            self.assertTrue(self.bot.vague_subject(subject), subject)
        for subject in ("fix: evaluate real(10) digits and exponent inquiries",
                        "Fix the lower bound of implied-shape parameters",
                        "refactor: move BOZ parsing into the tokenizer"):
            self.assertFalse(self.bot.vague_subject(subject), subject)

    def test_history_facts(self):
        def commit(sha, subject, parents=("p",), body="", added=None, removed=None):
            return {"sha": sha, "subject": subject, "parents": list(parents),
                    "body": body, "added": added or {}, "removed": removed or {}}

        clean = self.bot.history_facts([
            commit("a" * 40, "fix: handle BOZ constants in data statements",
                   added={"src/x.cpp": ["int boz = 1;"]}),
            commit("b" * 40, "test: register the BOZ data statement test",
                   added={"integration_tests/CMakeLists.txt": ["RUN(NAME boz_01)"]}),
        ])
        self.assertEqual((clean["merges"], clean["reverts"], clean["vague_subjects"],
                          clean["churn"], clean["references_rewritten"]),
                         ([], [], [], [], []))
        ref = "tests/reference/asr-boz-1.json"
        messy = self.bot.history_facts([
            commit("a" * 40, "fix: handle BOZ constants",
                   added={"src/x.cpp": ["int boz = 1;", "}"], ref: ["x"]}),
            commit("b" * 40, "Merge branch main", parents=("p", "q")),
            commit("c" * 40, 'Revert "fix: handle BOZ constants"',
                   body="This reverts commit aaaa.",
                   removed={"src/x.cpp": ["int boz = 1;", "}"]}, added={ref: ["y"]}),
            commit("d" * 40, "fix", added={"src/y.cpp": ["z"]}),
        ])
        self.assertEqual(messy["merges"], ["bbbbbbbbbb"])
        self.assertEqual(messy["reverts"], ["cccccccccc"])
        self.assertEqual(messy["vague_subjects"], ["dddddddddd fix"])
        # Trivial lines such as a lone brace are not counted as churn.
        self.assertEqual(messy["churn"], [{"added_in": "aaaaaaaaaa",
                                           "removed_in": "cccccccccc", "lines": 1}])
        self.assertEqual(messy["references_rewritten"], [ref])

    def test_squash_requests_and_subjects(self):
        comments = [
            {"author": "a", "body": "Please squash this one.", "url": "u1",
             "createdAt": "2026-11-13T10:00:00Z"},
            {"author": "b", "body": "Switching.\n<!-- mergebot:method method=squash -->",
             "url": "u2", "createdAt": "2026-11-13T10:01:00Z"},
            {"author": "c", "body": "Looks good.", "url": "u3",
             "createdAt": "2026-11-13T10:02:00Z"},
        ]
        self.assertEqual([c["url"] for c in self.bot.squash_requests(comments)], ["u1"])
        self.assertEqual(self.bot.squash_subject("fix: x", 7), "fix: x (#7)")
        self.assertEqual(self.bot.squash_subject("fix: x (#7)", 7), "fix: x (#7)")
        self.assertRegex("Co-authored-by: A <a@b.c>", self.bot.TRAILER)


class ApprovebotTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        spec = importlib.util.spec_from_file_location(
            "approvebot", ROOT / ".agents/skills/approvebot/scripts/approvebot.py")
        cls.bot = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(cls.bot)

    def pr(self, **overrides):
        pr = {"number": 1, "head": "H", "draft": False, "labels": []}
        pr.update(overrides)
        return pr

    def entry(self, **overrides):
        entry = {"head": "H", "label": self.bot.APPROVED, "kind": "C3"}
        entry.update(overrides)
        return entry

    def test_select_authors(self):
        writers = {"certik", "assem2002", "rebcabin"}
        # rebcabin can merge but is outside the team, so the member list
        # never includes that login. A teammate without merge rights drops out.
        selected = self.bot.select_authors(
            ["certik", "assem2002", "reader-only"], lambda login: login in writers)
        self.assertEqual(selected, {"certik", "assem2002"})
        self.assertEqual(self.bot.select_authors(["reader-only"], lambda login: False),
                         set())

    def test_areas(self):
        area = self.bot.area
        self.assertEqual(area("src/libasr/pass/intrinsic_array_function_registry.h"),
                         "production")
        self.assertEqual(area("src/lfortran/tests/test_gpu.cpp"), "test")
        self.assertEqual(area("src/libasr/asdl_cpp.py"), "control")
        self.assertEqual(area("integration_tests/pack_01.f90"), "test")
        self.assertEqual(area("integration_tests/CMakeLists.txt"), "registration")
        self.assertEqual(area("tests/tests.toml"), "registration")
        self.assertEqual(area("tests/reference/asr-x-1.stderr"), "reference")
        self.assertEqual(area(".agents/skills/approvebot/SKILL.md"), "control")
        self.assertEqual(area("src/CMakeLists.txt"), "control")
        self.assertEqual(area("doc/src/installation.md"), "docs")
        self.assertEqual(area("examples/nbody/ANALYSIS.md"), "docs")
        summary = self.bot.summarize_files([
            {"path": "src/a.cpp", "additions": 3, "deletions": 1},
            {"path": "src/b.cpp", "additions": 2, "deletions": 0}])
        self.assertEqual(summary["production"]["lines"], 6)
        self.assertEqual(summary["production"]["files"], 2)

    def test_registrations(self):
        diff = "\n".join([
            "+++ b/integration_tests/CMakeLists.txt",
            " RUN(NAME old_01 LABELS gfortran llvm)",
            "+RUN(NAME new_01 LABELS gfortran llvm) # pack (#15051)",
            "+RUN(NAME new_02 LABELS llvm EXTRA_ARGS --fast -DFOO NO_STD_F23)",
            "+RUN(NAME new_03 LABELS gfortran llvm NO_FAST_MATH GFORTRAN_ARGS -fno-range-check)",
            "+RUN(NAME new_04 LABELS gfortran llvm",
            "-RUN(NAME gone_01 LABELS gfortran llvm)",
        ])
        entries, warnings = self.bot.registrations(diff)
        self.assertEqual([e["name"] for e in entries], ["new_01", "new_02", "new_03"])
        self.assertEqual(entries[0]["labels"], ["gfortran", "llvm"])
        self.assertEqual(entries[0]["options"], [])
        self.assertEqual(entries[1]["labels"], ["llvm"])
        self.assertEqual(entries[1]["options"], ["EXTRA_ARGS", "NO_STD_F23"])
        self.assertEqual(entries[2]["options"], ["NO_FAST_MATH", "GFORTRAN_ARGS"])
        self.assertEqual(len(warnings), 1)
        self.assertIn("multi-line", warnings[0])

    def test_next_action(self):
        bot = self.bot
        self.assertEqual(bot.next_action(self.pr(), None, "success"), "classify")
        self.assertEqual(bot.next_action(self.pr(), None, "pending"), "classify")
        self.assertEqual(bot.next_action(self.pr(), None, "failure"), "skip: CI failed")
        self.assertEqual(bot.next_action(self.pr(draft=True), None, None), "skip: draft")
        self.assertTrue(bot.next_action(self.pr(labels=[bot.AUTO_MERGE]), None, None)
                        .startswith("hands-off"))
        self.assertTrue(bot.next_action(self.pr(labels=[bot.REVIEW]), None, "success")
                        .startswith("hands-off"))
        labeled = self.pr(labels=[bot.APPROVED])
        self.assertEqual(bot.next_action(labeled, self.entry(), None), "done")
        self.assertEqual(bot.next_action(labeled, self.entry(), "pending"), "done")
        # The head failed CI after its verdict.
        self.assertEqual(bot.next_action(labeled, self.entry(), "failure"), "retract")
        # A needs-review verdict from an older policy is judged again.
        review = self.pr(labels=[bot.REVIEW])
        old_review = self.entry(label=bot.REVIEW, policy=bot.POLICY_VERSION - 1)
        self.assertEqual(bot.next_action(review, old_review, "success"), "retract")
        self.assertEqual(bot.next_action(review, self.entry(
            label=bot.REVIEW, policy=bot.POLICY_VERSION), "success"), "done")
        self.assertEqual(bot.next_action(labeled, self.entry(
            policy=bot.POLICY_VERSION - 1), "success"), "done")
        self.assertEqual(bot.next_action(self.pr(head="H2", labels=[bot.APPROVED]),
                                         self.entry(), None), "retract")
        self.assertEqual(bot.next_action(self.pr(), self.entry(retracted="t"), "success"),
                         "classify")
        # The maintainer disagreed, or took the PR over with auto-merge.
        self.assertEqual(bot.next_action(self.pr(labels=[bot.REVIEW]), self.entry(), None),
                         "ack")
        merged = self.pr(labels=[bot.APPROVED, bot.AUTO_MERGE])
        self.assertEqual(bot.next_action(merged, self.entry(), None), "ack")
        self.assertEqual(bot.next_action(merged, self.entry(acked="t"), None), "done")
        rebased = self.pr(head="H2", labels=[bot.APPROVED, bot.AUTO_MERGE])
        self.assertTrue(bot.next_action(rebased, self.entry(acked="t"), None)
                        .startswith("hands-off"))

    def test_human_action_and_outcome(self):
        bot = self.bot
        approved, review = self.entry(), self.entry(label=bot.REVIEW)
        self.assertIsNone(bot.human_action(approved, [bot.APPROVED], "OPEN"))
        action = bot.human_action(approved, [bot.APPROVED, bot.AUTO_MERGE], "OPEN")
        self.assertEqual((action, bot.outcome(approved, action)), ("auto-merge", "agree"))
        action = bot.human_action(review, [bot.REVIEW, bot.AUTO_MERGE], "OPEN")
        self.assertEqual(bot.outcome(review, action), "disagree")
        action = bot.human_action(approved, [bot.REVIEW], "OPEN")
        self.assertEqual((action, bot.outcome(approved, action)),
                         ("relabeled to needs-review", "disagree"))
        action = bot.human_action(approved, [], "OPEN")
        self.assertEqual(action, "removed bot-approved")
        self.assertEqual(bot.outcome(approved, bot.human_action(approved, [], "MERGED")),
                         "agree")
        self.assertEqual(bot.outcome(approved, bot.human_action(approved, [], "CLOSED")),
                         "disagree")
        self.assertEqual(bot.outcome(review, bot.human_action(review, [], "CLOSED")),
                         "agree")
        self.assertEqual(bot.outcome(review, bot.human_action(review, [], "MERGED")),
                         "agree")
        # Merged by mergebot after the maintainer applied auto-merge.
        action = bot.human_action(review, [bot.REVIEW, bot.AUTO_MERGE], "MERGED")
        self.assertEqual((action, bot.outcome(review, action)), ("auto-merge", "disagree"))


class VerifyReleaseTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        spec = importlib.util.spec_from_file_location(
            "verify_release",
            ROOT / ".agents/skills/verify-release/scripts/verify_release.py")
        cls.verify = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(cls.verify)

    def tarball(self, members, trailer=b""):
        """A .tar.gz of (name, content, mode, type) members."""
        raw = io.BytesIO()
        with tarfile.open(fileobj=raw, mode="w", format=tarfile.PAX_FORMAT) as archive:
            for name, content, mode, kind in members:
                info = tarfile.TarInfo(name)
                info.mode, info.type, info.size = mode, kind, len(content)
                if kind in (tarfile.SYMTYPE, tarfile.LNKTYPE):
                    info.linkname = "/etc/passwd"
                archive.addfile(info, io.BytesIO(content))
        return gzip.compress(raw.getvalue()) + trailer

    def test_reads_a_plain_tarball(self):
        data = self.tarball([
            ("lfortran-1.2.3", b"", 0o755, tarfile.DIRTYPE),
            ("lfortran-1.2.3/version", b"1.2.3\n", 0o644, tarfile.REGTYPE),
            ("lfortran-1.2.3/src/run.sh", b"#!/bin/sh\n", 0o755, tarfile.REGTYPE)])
        files, problems = self.verify.read_tarball(data, "lfortran-1.2.3")
        self.assertEqual(problems, [])
        self.assertEqual(files, {"version": (b"1.2.3\n", False),
                                 "src/run.sh": (b"#!/bin/sh\n", True)})

    def test_rejects_unsafe_tarballs(self):
        good = ("lfortran-1.2.3/version", b"1.2.3\n", 0o644, tarfile.REGTYPE)
        cases = {
            "outside": [("other/file", b"x", 0o644, tarfile.REGTYPE)],
            "unsafe path": [("lfortran-1.2.3/../../etc/x", b"x", 0o644, tarfile.REGTYPE)],
            "neither a regular file": [("lfortran-1.2.3/link", b"", 0o777, tarfile.SYMTYPE)],
            "neither a regular file ": [("lfortran-1.2.3/hard", b"", 0o644, tarfile.LNKTYPE)],
            "setuid": [("lfortran-1.2.3/tool", b"x", 0o4755, tarfile.REGTYPE)],
            "listed twice": [good, good],
        }
        for expected, members in cases.items():
            with self.subTest(expected):
                files, problems = self.verify.read_tarball(
                    self.tarball([good] + members), "lfortran-1.2.3")
                self.assertEqual(files, {})
                self.assertTrue(any(expected.strip() in p for p in problems), problems)
        for expected, data in (
                ("follow the gzip stream", self.tarball([good], trailer=b"payload")),
                ("follow the gzip stream", self.tarball([good]) + self.tarball([good])),
                ("truncated", self.tarball([good])[:-9]),
                ("not a gzip stream", b"plain text")):
            with self.subTest(expected):
                files, problems = self.verify.read_tarball(data, "lfortran-1.2.3")
                self.assertEqual(files, {})
                self.assertTrue(any(expected in p for p in problems), problems)
        # Data hidden after the end-of-archive marker of the tar stream.
        raw = gzip.decompress(self.tarball([good])) + b"payload" + bytes(512)
        files, problems = self.verify.read_tarball(gzip.compress(raw), "lfortran-1.2.3")
        self.assertEqual((files, problems), ({}, ["data follows the last tar member"]))

    def test_rebuild_may_differ_only_in_the_tokenizer_timestamp(self):
        stamp = b"/* Generated by re2c 3.1 on %s 2026 */\n"
        tokenizer = "src/lfortran/parser/tokenizer.cpp"
        ours = {tokenizer: (stamp % b"Sat Dec 12 16:36:00" + b"code\n", False),
                "a.h": (b"same\n", False)}
        theirs = {tokenizer: (stamp % b"Sat Dec 12 09:41:37" + b"code\n", False),
                  "a.h": (b"same\n", False)}
        self.assertEqual(self.verify.differing_files(ours, theirs), [])
        changed = dict(theirs)
        changed[tokenizer] = (stamp % b"Sat Dec 12 09:41:37" + b"other code\n", False)
        self.assertEqual(self.verify.differing_files(ours, changed), [tokenizer])
        changed[tokenizer] = (b"/* Generated by re2c */ system(x);\ncode\n", False)
        self.assertEqual(self.verify.differing_files(ours, changed), [tokenizer])
        # The exception is for that one file only.
        moved = {"a.h": ours[tokenizer], tokenizer: ours[tokenizer]}
        other = {"a.h": theirs[tokenizer], tokenizer: theirs[tokenizer]}
        self.assertEqual(self.verify.differing_files(moved, other), ["a.h"])
        self.assertEqual(self.verify.differing_files(ours, {**theirs, "new": (b"", False)}),
                         ["new"])

    def test_finds_content_a_reader_cannot_see(self):
        findings = self.verify.text_findings
        self.assertEqual(findings("plain\tASCII\n\u00e9 and \u0393\n".encode()), [])
        self.assertEqual(findings(b"\x7fELF\0\0"), ["binary: contains NUL bytes"])
        self.assertEqual(findings(b"\xff\xfe"), ["binary: not UTF-8"])
        self.assertIn("bidirectional control U+202E",
                      findings("if (admin\u202e) {".encode())[0])
        self.assertIn("invisible character U+200B", findings("a\u200bb".encode())[0])
        self.assertEqual(findings("\ufeffstarts with a BOM".encode()), [])
        # By Unicode category, so that no list of characters has to be kept.
        for char, expected in (("\ufe0f", "variation selector U+FE0F"),
                               ("\U000e0101", "variation selector U+E0101"),
                               ("\U000e0041", "Unicode tag character U+E0041"),
                               ("\ue000", "private-use character U+E000"),
                               ("\u2028", "line separator U+2028"),
                               ("\u00a0", "non-ASCII space U+00A0"),
                               ("\u00ad", "invisible character U+00AD"),
                               ("\x1b", "control character U+001B"),
                               ("\ufeff", "invisible character U+FEFF")):
            with self.subTest(expected):
                self.assertIn(expected, findings(f"a{char}b".encode())[0])
        self.assertIn("encoded-looking", findings(("x = '" + "QUJD" * 60 + "'").encode())[0])
        self.assertIn("a line of 4000 characters", findings(b"a " * 2000)[0])

    def test_parses_the_upload_job_log(self):
        log = "\n".join("2026-12-12T16:36:00.0000000Z " + line for line in [
            "Download action repository 'actions/checkout@v7' (SHA:" + "a" * 40 + ")",
            "##[group]Run pixi run -e llvm11 shell ci/source_tarball.sh",
            "\x1b[36;1mpixi run -e llvm11 shell ci/source_tarball.sh\x1b[0m",
            "b" * 40,
            "##[group]pixi list -e llvm11",
            "[command]/home/runner/.pixi/bin/pixi list -e llvm11 --color always",
            "Name      Version  Build       Size  Kind   Source",
            "\x1b[32m\x1b[1mre2c\x1b[0m      3.1      h59595ed_0  1 MiB  conda  https://x",
            "##[endgroup]",
            "re2c      9.9      not_a_row   1 MiB  conda  https://x",
            "+ RELEASE_ID=42",
            "RELEASE_ID=42",
            '{"url":"https://api.github.com/repos/lfortran/lfortran/releases/assets/7",'
            '"id":7,"uploader":{"login":"github-actions[bot]"},"size":3,'
            '"digest":"sha256:ff"}'])
        parsed = self.verify.parse_job_log(log)
        self.assertEqual(parsed["actions"], [["actions/checkout", "v7", "a" * 40]])
        self.assertEqual(parsed["commands"],
                         ["pixi run -e llvm11 shell ci/source_tarball.sh"])
        self.assertEqual(parsed["commits"], ["b" * 40])
        self.assertEqual(parsed["packages"], [["re2c", "3.1", "h59595ed_0"]])
        self.assertEqual(parsed["release_ids"], [42])
        self.assertEqual([(u["id"], u["digest"]) for u in parsed["uploads"]],
                         [(7, "sha256:ff")])

    def test_every_update_of_main_must_be_a_chained_pull_request_merge(self):
        def update(before, after, kind="pr_merge"):
            return {"timestamp": "T", "type": kind, "actor": "m",
                    "before": before, "after": after}
        chain = [update("c", "d"), update("b", "c"), update("a", "b"), update("z", "a")]
        window, problems = self.verify.release_window(chain, "c", "a")
        self.assertEqual(([a["after"] for a in window], problems), (["c", "b"], []))
        for kind in ("push", "force_push"):
            _, problems = self.verify.release_window(
                [update("b", "c"), update("a", "b", kind)], "c", "a")
            self.assertEqual(len(problems), 1)
            self.assertIn(kind, problems[0])
        _, problems = self.verify.release_window(
            [update("b", "c"), update("a", "x")], "c", "a")
        self.assertIn("gap", problems[0])
        self.assertEqual(self.verify.release_window(chain, "q", "a")[1],
                         ["no update of main ends at the tag's commit"])
        self.assertEqual(self.verify.release_window(chain, "c", "q")[1],
                         ["no update of main starts at the previous release's commit"])

    def test_non_ascii_in_added_lines(self):
        diff = b"\n".join([
            b"diff --git a/src/a.cpp b/src/a.cpp", b"--- a/src/a.cpp", b"+++ b/src/a.cpp",
            b"@@ -1,2 +1,3 @@", b"-old", b"--- a/not/a/header", b"+int x;",
            # Added text that looks like the header of another file.
            b"+++ b/not/a/file", "+int \u0430 = 1; // \u2014".encode(),
            b"@@ -9 +10,0 @@", b"-removed", b"\\ No newline at end of file",
            b"diff --git a/gone b/gone", b"--- a/gone", b"+++ /dev/null",
            b"@@ -1 +0,0 @@", b"-x",
            b"diff --git a/new b/new", b"--- /dev/null", b"+++ b/new",
            b"@@ -0,0 +1 @@", b"+plain", b""])
        added = self.verify.added_lines(diff)
        self.assertEqual(added, {
            "src/a.cpp": [b"int x;", b"++ b/not/a/file", "int \u0430 = 1; // \u2014".encode()],
            "new": [b"plain"]})
        self.assertIsNone(self.verify.non_ascii_findings(added["new"]))
        self.assertEqual(
            self.verify.non_ascii_findings(added["src/a.cpp"]),
            "1 added line(s) with 2 different non-ASCII character(s): "
            "U+0430 CYRILLIC SMALL LETTER A, U+2014 EM DASH")

    def test_generated_files_need_a_changed_input(self):
        explained, unexplained = self.verify.explain_generated(
            ["version", "src/libasr/asr.h", "src/libasr/asr_json_visitor.h",
             "src/lfortran/parser/parser.tab.cc", "src/server/lsp_transformer.cpp",
             "src/libasr/new_generated.h"],
            {"src/libasr/ASR.asdl", "src/server/generator/a/b.py", "src/libasr/pass/x.cpp"})
        self.assertEqual(explained, [
            "src/libasr/asr.h: src/libasr/ASR.asdl changed",
            "src/libasr/asr_json_visitor.h: src/libasr/ASR.asdl changed",
            "src/server/lsp_transformer.cpp: src/server/generator/a/b.py changed"])
        self.assertEqual(unexplained, [
            "src/lfortran/parser/parser.tab.cc: none of its inputs changed "
            "(src/lfortran/parser/parser.yy)",
            "src/libasr/new_generated.h: not a known generated file"])
        self.assertEqual(self.verify.package_changes(
            [["re2c", "3.1", "h1"], ["bison", "3.8.2", "h2"], ["gone", "1", "a"]],
            [["re2c", "3.1", "h1"], ["bison", "3.8.2", "h3"], ["new", "2", "b"]]),
            ["bison: 3.8.2 h2 -> 3.8.2 h3", "gone: 1 a -> absent", "new: absent -> 2 b"])

    @unittest.skipUnless(sys.platform == "linux", "the sandbox is for Linux")
    def test_sandbox_confines_a_child_process(self):
        if not self.verify.can_confine():
            self.skipTest("this kernel has no Landlock, or an old one")
        probe = (
            "import os, socket, sys\n"
            "def attempt(name, action):\n"
            "    try:\n"
            "        action()\n"
            "        print(name, 'allowed')\n"
            "    except OSError:\n"
            "        print(name, 'denied')\n"
            "inside, outside, parent = sys.argv[1:]\n"
            "attempt('write-inside', lambda: open(inside + '/new', 'w').close())\n"
            "attempt('write-outside', lambda: open(outside + '/new', 'w').close())\n"
            "attempt('read-outside', lambda: open(outside + '/secret').read())\n"
            "attempt('read-system', lambda: os.listdir('/usr'))\n"
            "attempt('socket', lambda: socket.socket(socket.AF_INET, socket.SOCK_DGRAM))\n"
            "attempt('unix-socket', lambda: socket.socket(socket.AF_UNIX))\n"
            "attempt('signal', lambda: os.kill(int(parent), 0))\n")
        with tempfile.TemporaryDirectory() as temporary:
            inside, outside = Path(temporary, "inside"), Path(temporary, "outside")
            inside.mkdir()
            outside.mkdir()
            (outside / "secret").write_text("token")
            results = {}
            for network in (False, True):
                completed = subprocess.run(
                    [sys.executable, "-I", "-c", probe, str(inside), str(outside),
                     str(os.getpid())], stdout=subprocess.PIPE, text=True, check=True,
                    preexec_fn=self.verify.confine(
                        str(inside), self.verify.READABLE + [sys.base_prefix], network))
                results[network] = dict(line.split() for line in completed.stdout.splitlines())
            self.assertFalse((outside / "new").exists())
        expected = {"write-inside": "allowed", "write-outside": "denied",
                    "read-outside": "denied", "read-system": "allowed",
                    "socket": "denied", "unix-socket": "denied", "signal": "denied"}
        self.assertEqual(results[False], expected)
        self.assertEqual(results[True], {**expected, "socket": "allowed",
                                         "unix-socket": "allowed"})

    def test_areas_and_previous_tag(self):
        area = self.verify.area
        for path, expected in {
                "src/libasr/asr_utils.cpp": "compiler",
                "src/libasr/runtime/lfortran_intrinsics.c": "compiler",
                "integration_tests/arrays_01.f90": "test",
                "tests/reference/asr-x.json": "test",
                "integration_tests/helper.c": "test",
                "doc/src/design.md": "doc",
                "doc/src/asr/examples/coarray_stmt.asr": "doc",
                # In the test directories only known kinds of input are tests.
                "tests/tests.toml": "control",
                "tests/run_extra": "control",
                "integration_tests/Makefile": "control",
                "integration_tests/tool.ps1": "control",
                "integration_tests/data.yml": "control",
                # Everything that runs in CI, a build or an agent, and every
                # kind of file this list does not know.
                "integration_tests/CMakeLists.txt": "control",
                "integration_tests/run_tests.py": "control",
                "src/libasr/asdl_cpp.py": "control",
                "src/libasr/CMakeLists.txt": "control",
                ".github/workflows/Quick-Checks-CI.yml": "control",
                "ci/upload_tarball_to_release.sh": "control",
                ".agents/skills/verify-release/SKILL.md": "control",
                "AGENTS.md": "control",
                "pixi.toml": "control",
                "build0.sh": "control",
                "src/bin/glfortran": "control",
                "share/lfortran/nb/Plot.ipynb": "control",
                "new_directory/tool.bin": "control"}.items():
            with self.subTest(path):
                self.assertEqual(area(path), expected)
        self.assertEqual(area("integration_tests/arrays_01.f90", executable=True), "control")
        tags = ["v0.9.0", "v0.10.0", "v0.10.1", "v0.11.0", "latest", "v0.10.0-rc1"]
        self.assertEqual(self.verify.previous_tag("v0.11.0", tags), "v0.10.1")
        self.assertEqual(self.verify.previous_tag("v0.10.0", tags), "v0.9.0")
        self.assertIsNone(self.verify.previous_tag("v0.9.0", tags))
        self.assertEqual(self.verify.blob_id(b"hello\n"),
                         "ce013625030ba8dba906f756967f9e9ca394464a")


if __name__ == "__main__":
    unittest.main()
