#!/usr/bin/env python3
"""Label the integration tests that the `lean` backend can run.

The `lean` backend of integration_tests (`pixi run -e llvm11
integration_tests -b lean`) runs the tests labeled `lean`: CMake translates
each with `lfortran --backend=lean`, and the test runs `lean --run`. This tool
keeps those labels true to the backend.

It runs the backend on every test labeled `llvm` (the programs the host LLVM
backend runs), through integration_tests/run_tests.py: CMake selects the
tests, translates them and runs them as it does for a check. A test passes
when it is translated and exits as its `RUN` entry says, with zero unless it
is marked `FAIL`. The tool prints how many tests did not pass, and the errors
of the translations.

The labels are in integration_tests/CMakeLists.txt, and `--apply` edits that
file: it adds `lean` to the tests that passed and removes it from the other
tests that were tried. CMake is the only reader of the file. The tool finds
the entry of a test by its name, and edits the labels only where they are the
ones CMake reports for the test.

Run it through `pixi run -e llvm11 python lean/label_tests.py`.
"""

import argparse
from collections import Counter
import json
import os
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
RUN_TESTS = ROOT / "integration_tests" / "run_tests.py"
CMAKE = ROOT / "integration_tests" / "CMakeLists.txt"
BACKEND = "lean"
TRIED_LABEL = "llvm"


def label_changes(tests, failed):
    """The labels to write, as `(name, labels, lean)`, for every tried test
    whose `lean` label is wrong; `lean` is whether the test is to have it.
    `tests` maps the name of a test to the labels CMake reports for it, and
    `failed` are the tests that did not pass."""
    changes = []
    for name, labels in tests.items():
        if name in failed:
            if BACKEND in labels:
                changes.append((name, labels, False))
        elif BACKEND not in labels:
            changes.append((name, labels, True))
    return changes


def set_labels(text, name, labels, lean):
    """Give every `RUN` entry `NAME name` of the CMake file `text` the `lean`
    label, or take it away. An entry is taken when its labels are `labels`,
    the ones CMake reports for the test, whatever their order; the other
    labels keep theirs. Return the new text and the number of entries that
    were changed."""
    if not labels:
        raise ValueError(f"{name}: no labels")
    # An entry starts a line, so a commented-out one is never taken.
    entry_pattern = (r"(?m)^(?P<head>[ \t]*RUN\(\s*NAME\s+" + re.escape(name)
                     + r"\b[^)]*?)\s*LABELS\s+")
    pieces = []
    cursor = 0
    changed = 0
    for entry in re.finditer(entry_pattern, text):
        start = entry.end()
        after = text[start:start + 2000]
        # The labels of the entry are its first tokens that are `labels`.
        written = []
        end = None
        for token in re.finditer(r"[^\s)]+", after):
            written.append(token.group(0))
            if set(written) == set(labels):
                end = start + token.end()
                break
            if len(written) == len(labels):
                break
        if end is None or (BACKEND in written) == lean:
            continue
        if lean:
            # The other labels keep the layout of the entry.
            new = BACKEND + " " + text[start:end]
        else:
            new = " ".join([x for x in written if x != BACKEND])
        if new:
            pieces += [text[cursor:start], new]
            cursor = end
        else:
            # The last label goes, and with it the LABELS clause.
            following = after[end - start:].lstrip()
            pieces += [text[cursor:entry.start()], entry.group("head")
                       + ("" if following.startswith(")") else " ")]
            cursor = end + len(after[end - start:]) - len(following)
        changed += 1
    pieces.append(text[cursor:])
    return "".join(pieces), changed


def translation_errors(log):
    """The error messages of the translations in the build log, counted: the
    first line of each diagnostic. The build translates several tests at
    once, so their outputs interleave and a message cannot be attributed to
    its test."""
    counted = Counter()
    with log.open(errors="replace") as lines:
        for line in lines:
            if line.startswith("+ ctest"):
                break
            # `code generation error: ...`, `semantic error: ...`, `error: ...`
            if re.match(r"[a-z ]*error:|^assertion", line.strip()):
                counted[line.strip()] += 1
    return counted


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--apply", action="store_true",
                        help="add the lean label to the tests that passed and "
                             "remove it from the other tried tests")
    parser.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 4)
    parser.add_argument("-t", "--test",
                        help="try only the tests whose name matches this "
                             "regular expression")
    args = parser.parse_args()

    build = os.environ.get("LFORTRAN_BUILD_DIR")
    if not build:
        sys.exit("LFORTRAN_BUILD_DIR is not set; run via `pixi run -e llvm11`")
    build = Path(build) / "integration_tests"
    build.mkdir(parents=True, exist_ok=True)
    selection = ["-R", args.test] if args.test else []
    command = [sys.executable, RUN_TESTS, "--build-dir", str(build), "-b", BACKEND,
               "--select-label", TRIED_LABEL, "--keep-going", "-j", str(args.jobs)]
    if args.test:
        command += ["-t", args.test]
    log = build / f"label-{BACKEND}.log"
    print(f"running the {BACKEND} backend on the tests labeled {TRIED_LABEL}; "
          f"the log is {log}", flush=True)
    with log.open("w") as out:
        # Tests that do not pass are the point of the run. Unbuffered, the
        # driver's own output says in the log where the build ends.
        subprocess.run(command, stdout=out, stderr=subprocess.STDOUT,
                       env=dict(os.environ, PYTHONUNBUFFERED="1"))
    work = build / f"test-{BACKEND}"
    if not (work / "CTestTestfile.cmake").is_file():
        sys.exit(f"the {BACKEND} backend could not be set up; see {log}")

    shown = subprocess.run(["ctest", "--show-only=json-v1"] + selection, cwd=work,
                           check=True, capture_output=True, text=True)
    tests = {}
    for test in json.loads(shown.stdout)["tests"]:
        tests[test["name"]] = next(
            (p["value"] for p in test["properties"] if p["name"] == "LABELS"), [])
    failed_file = work / "Testing" / "Temporary" / "LastTestsFailed.log"
    failed = set()
    if failed_file.is_file():
        # CTest writes `<number>: <name>` for each test that failed.
        failed = {line.rsplit(":", 1)[-1]
                  for line in failed_file.read_text().splitlines()}
    untranslated = {name for name in failed
                    if not (work / f"{name}.lean").is_file()}
    print(f"tried {len(tests)}: {len(tests) - len(failed)} pass, "
          f"{len(failed)} do not, {len(untranslated)} of them not translated")
    print("errors of the translations:")
    for message, count in translation_errors(log).most_common(25):
        print(f"{count:6}  {message}")
    with (build / f"label-{BACKEND}.rejects").open("w") as out:
        for name in sorted(failed):
            why = ("not translated" if name in untranslated else
                   "translated, but did not exit as its RUN entry says")
            out.write(f"{name}\t{why}\n")

    changes = label_changes(tests, failed)
    if not changes:
        return
    if not args.apply:
        print(f"{len(changes)} labels to change; --apply writes them")
        return
    text = CMAKE.read_text()
    for name, labels, lean in changes:
        text, found = set_labels(text, name, labels, lean)
        if not found:
            sys.exit(f"{name}: no RUN entry of {CMAKE} is labeled "
                     f"{' '.join(labels)}")
    CMAKE.write_text(text)
    added = sum(lean for _, _, lean in changes)
    print(f"{added} labels added, {len(changes) - added} removed, in {CMAKE}")


if __name__ == "__main__":
    main()
