#!/usr/bin/env python3

"""Tests of lean/run_integration_tests.py: which `RUN` entries it selects,
and how `--apply` labels them."""

import importlib.util
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch


ROOT = Path(__file__).resolve().parents[2]
CMAKE = ROOT / "integration_tests" / "CMakeLists.txt"


def runner():
    spec = importlib.util.spec_from_file_location(
        "run_integration_tests", ROOT / "lean" / "run_integration_tests.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def labels(text):
    return {run["name"]: run["labels"] for run in runner().parse_runs(text)}


class ParseRunsTests(unittest.TestCase):
    def parse(self, text):
        return runner().parse_runs(text)

    def test_entry(self):
        (run,) = self.parse("RUN(NAME expr_01 FAIL LABELS lean gfortran llvm"
                            " EXTRA_ARGS --cpp -fPIE)\n")
        self.assertEqual(run["name"], "expr_01")
        self.assertEqual(run["file"], "expr_01")
        self.assertEqual(run["labels"], ["lean", "gfortran", "llvm"])
        self.assertEqual(run["extra"], ["--cpp", "-fPIE"])
        self.assertTrue(run["fail"])

    def test_file_and_gfortran_args(self):
        # `EXTRA_ARGS` ends at the next keyword.
        (run,) = self.parse("RUN(NAME mcpu_01 FILE target_options_01"
                            " LABELS gfortran llvm\n"
                            "    EXTRA_ARGS --mcpu=native"
                            " GFORTRAN_ARGS -mcpu=native)\n")
        self.assertEqual(run["file"], "target_options_01")
        self.assertEqual(run["extra"], ["--mcpu=native"])
        self.assertEqual(run["labels"], ["gfortran", "llvm"])

    def test_parentheses_in_an_argument(self):
        (run,) = self.parse("RUN(NAME format_01 LABELS llvm"
                            " EXTRA_ARGS -DFORMAT=(1x,a))\n")
        self.assertEqual(run["extra"], ["-DFORMAT=(1x,a)"])

    def test_commented_out_entry_is_skipped(self):
        runs = self.parse("RUN(NAME stop_01 LABELS lean llvm)\n"
                          "# RUN(NAME doconcurrentloop_02 LABELS lean gfortran)\n"
                          "  # RUN(NAME array_init LABELS lean gfortran llvm)\n"
                          "RUN(NAME stop_02 FAIL LABELS lean gfortran)\n")
        self.assertEqual([run["name"] for run in runs], ["stop_01", "stop_02"])


class RegisteredTestsTests(unittest.TestCase):
    def test_entries_are_enabled_and_lean_sources_exist(self):
        rit = runner()
        text = CMAKE.read_text()
        runs = rit.parse_runs(text)
        for run in runs:
            line = text[text.rfind("\n", 0, run["start"]) + 1:run["start"]]
            self.assertNotIn("#", line, run["name"])
        lean = [run for run in runs if "lean" in run["labels"]]
        self.assertTrue(lean)
        for run in lean:
            source = rit.TESTS / (run["file"] + ".f90")
            self.assertTrue(source.is_file()
                            or source.with_suffix(".f").is_file(), run["name"])


class ApplyLabelsTests(unittest.TestCase):
    # e_05 is disabled.
    TEXT = ("RUN(NAME a_01 LABELS gfortran llvm)\n"
            "RUN(NAME b_02 LABELS lean gfortran llvm)\n"
            "RUN(NAME c_03 LABELS lean gfortran llvm)\n"
            "RUN(NAME d_04 LABELS lean gfortran llvm)\n"
            "# RUN(NAME e_05 LABELS lean gfortran llvm)\n")

    def test_only_attempted_tests_are_relabelled(self):
        rit = runner()
        # a_01 passed, b_02 was attempted and did not pass; c_03 and d_04
        # were not attempted.
        updated, added, removed = rit.apply_labels(
            self.TEXT, rit.parse_runs(self.TEXT), ["a_01"], ["a_01", "b_02"])
        self.assertEqual((added, removed), (1, 1))
        found = labels(updated)
        self.assertEqual(found["a_01"], ["lean", "gfortran", "llvm"])
        self.assertEqual(found["b_02"], ["gfortran", "llvm"])
        self.assertEqual(found["c_03"], ["lean", "gfortran", "llvm"])
        self.assertEqual(found["d_04"], ["lean", "gfortran", "llvm"])

    def test_disabled_entry_is_left_alone(self):
        rit = runner()
        updated, added, removed = rit.apply_labels(
            self.TEXT, rit.parse_runs(self.TEXT), ["e_05"], ["e_05"])
        self.assertEqual((added, removed), (0, 0))
        self.assertIn("# RUN(NAME e_05 LABELS lean gfortran llvm)", updated)
        self.assertNotIn("e_05", labels(updated))


class RunOneTests(unittest.TestCase):
    def test_entries_with_one_name_get_separate_files(self):
        # A test registered in two platform-dependent branches.
        rit = runner()
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "dup_01.f90").write_text("end\n")
            tasks = [dict(name="dup_01", index=index, file="dup_01", extra=[],
                          fail=False, lfortran="lfortran", toolchain="v0",
                          lean_path="cache", workdir=directory, timeout=1)
                     for index in (3, 7)]
            with patch.object(rit, "TESTS", root), \
                    patch.object(rit.subprocess, "run") as command:
                command.return_value = SimpleNamespace(returncode=1, stdout="",
                                                       stderr="")
                for task in tasks:
                    rit.run_one(task)
            outputs = [Path(call.args[0][call.args[0].index("-o") + 1]).name
                       for call in command.call_args_list]
        self.assertEqual(outputs, ["dup_01_3.lean", "dup_01_7.lean"])


if __name__ == "__main__":
    unittest.main()
