#!/usr/bin/env python3

"""Tests of lean/label_tests.py: which labels it decides to write, how it
writes them into the `RUN` entries of integration_tests/CMakeLists.txt, and
how it counts the errors of the translations."""

from collections import Counter
import importlib.util
from pathlib import Path
import re
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[2]
CMAKE = ROOT / "integration_tests" / "CMakeLists.txt"


def tool():
    spec = importlib.util.spec_from_file_location(
        "label_tests", ROOT / "lean" / "label_tests.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class LabelChangesTests(unittest.TestCase):
    def test_only_tried_tests_with_a_wrong_label_change(self):
        changes = tool().label_changes(
            {"passed_labeled": ["gfortran", "lean", "llvm"],
             "passed_unlabeled": ["gfortran", "llvm"],
             "failed_labeled": ["gfortran", "lean", "llvm"],
             "failed_unlabeled": ["gfortran", "llvm"]},
            failed={"failed_labeled", "failed_unlabeled"})
        self.assertEqual(changes, [
            ("passed_unlabeled", ["gfortran", "llvm"], True),
            ("failed_labeled", ["gfortran", "lean", "llvm"], False)])


class SetLabelsTests(unittest.TestCase):
    # As CTest reports them: in alphabetical order.
    STOP_02 = ["gfortran", "lean", "llvm", "llvm_wasm", "llvm_wasm_emcc"]

    @classmethod
    def setUpClass(cls):
        cls.tool = tool()

    def set(self, text, name, labels, lean):
        return self.tool.set_labels(text, name, labels, lean)

    def test_takes_the_label_away(self):
        text, found = self.set(
            "RUN(NAME stop_02 FAIL LABELS lean gfortran llvm llvm_wasm llvm_wasm_emcc)\n",
            "stop_02", self.STOP_02, False)
        self.assertEqual((found, text), (1, "RUN(NAME stop_02 FAIL LABELS gfortran llvm"
                                          " llvm_wasm llvm_wasm_emcc)\n"))

    def test_adds_the_label_and_keeps_the_layout(self):
        line = ("RUN(NAME stop_01 LABELS llvm llvm_wasm llvm_wasm_emcc wasm"
                " llvm2 c fortran\n    GFORTRAN_ARGS -w)\n")
        labels = ["c", "fortran", "llvm", "llvm2", "llvm_wasm", "llvm_wasm_emcc",
                  "wasm"]
        text, found = self.set(line, "stop_01", labels, True)
        self.assertEqual((found, text), (1, line.replace("LABELS ", "LABELS lean ")))

    def test_the_last_label_takes_its_clause(self):
        for line, expected in (
                ("RUN(NAME x LABELS lean)\n", "RUN(NAME x)\n"),
                ("    RUN(NAME x LABELS lean)\n", "    RUN(NAME x)\n"),
                ("RUN(NAME x LABELS lean EXTRA_ARGS --cpp)\n",
                 "RUN(NAME x EXTRA_ARGS --cpp)\n"),
                ("RUN(NAME x LABELS lean\n    EXTRA_ARGS --cpp)\n",
                 "RUN(NAME x EXTRA_ARGS --cpp)\n")):
            with self.subTest(line=line):
                self.assertEqual(self.set(line, "x", ["lean"], False),
                                 (expected, 1))

    def test_an_entry_without_these_labels_is_not_taken(self):
        # A commented-out entry, no labels, another name, and an argument
        # with parentheses before the labels: none is taken.
        for line, labels in (
                ("# RUN(NAME x LABELS lean gfortran llvm)\n",
                 ["gfortran", "lean", "llvm"]),
                ("RUN(NAME x EXTRA_ARGS --cpp)\n", ["llvm"]),
                ("RUN(NAME xy LABELS gfortran llvm)\n", ["gfortran", "llvm"]),
                ("RUN(NAME x EXTRA_ARGS -DFORMAT=(1x,a) LABELS gfortran llvm)\n",
                 ["gfortran", "llvm"])):
            with self.subTest(line=line):
                self.assertEqual(self.set(line, "x", labels, True), (line, 0))

    def test_among_the_entries_of_one_name_the_one_with_these_labels_is_taken(self):
        # A test registered in two platform-dependent branches; CMake reports
        # the labels of the one that is active.
        text = ("if (X86)\n    RUN(NAME x LABELS gfortran llvm)\nelse()\n"
                "    RUN(NAME x LABELS llvm)\nendif()\n")
        self.assertEqual(self.set(text, "x", ["llvm"], True),
                         (text.replace("LABELS llvm)", "LABELS lean llvm)"), 1))
        self.assertEqual(self.set(text, "x", ["gfortran", "llvm"], True),
                         (text.replace("LABELS gfortran llvm)",
                                       "LABELS lean gfortran llvm)"), 1))
        self.assertEqual(self.set(text, "x", ["gfortran", "lean", "llvm"], True),
                         (text, 0))

    def test_an_entry_that_is_as_asked_stays_as_it_is(self):
        text = "RUN(NAME x LABELS gfortran    llvm)\n"
        self.assertEqual(self.set(text, "x", ["gfortran", "llvm"], False), (text, 0))

    def test_no_labels_is_an_error(self):
        with self.assertRaises(ValueError):
            self.set("RUN(NAME x)\n", "x", [], True)

    def test_every_entry_of_the_file_can_be_relabelled(self):
        text = CMAKE.read_text()
        starts = [m.start() for m in re.finditer(r"(?m)^[ \t]*RUN\(", text)]
        starts.append(len(text))
        entries = {}
        for i in range(len(starts) - 1):
            # The entry and what follows it up to the next entry.
            snippet = text[starts[i]:starts[i + 1]]
            m = re.match(r"[ \t]*RUN\(\s*NAME\s+(\S+)([^)]*)", snippet)
            # The labels of an entry are the tokens after LABELS up to the
            # keywords of `RUN`, which are upper case.
            listed = re.search(r"LABELS\s+([\w.\-+]+(?:\s+[\w.\-+]+)*)", m.group(2))
            if listed:
                labels = []
                for token in listed.group(1).split():
                    if token.isupper():
                        break
                    labels.append(token)
                entries.setdefault(m.group(1), []).append((snippet, labels))
        once = {name: items[0] for name, items in entries.items()
                if len(items) == 1}
        self.assertGreater(len(once), 1000)
        problems = []
        for name, (snippet, labels) in once.items():
            for lean in (True, False):
                changed, count = self.set(snippet, name, labels, lean)
                # An entry that is as asked stays as it is.
                if count != int(("lean" in labels) != lean) or (
                        not count and changed != snippet):
                    problems.append((name, lean, "changed", count))
                    continue
                if not count:
                    continue
                written = re.match(
                    r"[ \t]*RUN\(\s*NAME\s+" + re.escape(name) + r"\b[^)]*",
                    changed).group(0)
                expected = ((["lean"] if lean else [])
                            + [x for x in labels if x != "lean"])
                listed = re.search(r"LABELS\s+(.*)", written, re.S)
                if not expected and "LABELS" in written:
                    problems.append((name, lean, "the LABELS clause is left"))
                elif expected and listed.group(1).split()[:len(expected)] != expected:
                    problems.append((name, lean, "labels", listed.group(1)))
        self.assertEqual(problems[:10], [])


class TranslationErrorsTests(unittest.TestCase):
    def test_counts_each_diagnostic_once_up_to_the_tests(self):
        with tempfile.TemporaryDirectory() as directory:
            log = Path(directory) / "label-lean.log"
            log.write_text(
                "+ FC=lfortran cmake\n"
                "+ make -j4 -k\n"
                "Generating a.lean\n"
                "warning: `abort` is an LFortran extension\n"
                "code generation error: this statement is not supported by the Lean"
                " backend\n"
                " --> a.f90:3:16\n"
                "3 |   if (.false.) call abort()\n"
                "  |                ^^^^^ Use `error stop` instead\n"
                "Generating b.lean\n"
                "code generation error: this print is not supported by the Lean"
                " backend\n"
                "make: *** [Makefile:225: a] Error 2\n"
                "+ ctest -j4 --output-on-failure\n"
                "code generation error: printed by a test, not by a translation\n")
            self.assertEqual(tool().translation_errors(log), Counter({
                "code generation error: this statement is not supported by the"
                " Lean backend": 1,
                "code generation error: this print is not supported by the Lean"
                " backend": 1}))


if __name__ == "__main__":
    unittest.main()
