#!/usr/bin/env python3
"""scripts/hotspots, black-box, from a scratch copy of its checkout whose scripts/sbt-warm and scripts/ci/hotspots.py are
fakes: unasked for a --files it measures with coupling.sbt's `qualityRows` and ranks what that wrote; a failed measure is
exit 2. And the class of Quality hotspots #3: every command line of this repository that runs the library's QualityReport
itself names each option the library requires (a caller left behind when one became required fails only when it next
runs, a month later for that workflow)."""
from __future__ import annotations

import json
import os
import re
import shutil
import sys
import unittest
from typing import Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
import tool_git  # noqa: E402
from harness import cli_harness  # noqa: E402

ROOT = os.path.dirname(HERE)
LIBRARY = "vendor/ratchets/jvm/src/main/scala/ratchets/quality/QualityReport.scala"
CALL = re.compile(r"ratchets\.quality\.QualityReport(?= --root)")
LONGEST_CALL = 900  # characters from the class's name to its last option: quality-report's own, the longest, is under it
CALLERS = (".github", "scripts", "coupling.sbt", "build.sbt")
SBT_WARM = '''
root = os.path.dirname(os.path.dirname(os.path.abspath(sys.argv[0])))
with open(os.path.join(root, "called"), "a") as f:
    f.write(json.dumps(argv) + "\\n")
if env.get("SBT_FAILS"):
    out("[error] boom")
    exit(1)
os.makedirs(os.path.join(root, "target", "quality"), exist_ok=True)
with open(os.path.join(root, "target", "quality", "files.tsv"), "w") as f:
    f.write("measured")
'''
RANK = '''
with open(argv[argv.index("--files") + 1]) as f:
    out(f"ranked {f.read()}")
'''


def required_options(library: str) -> List[str]:
    """The options QualityReport.main refuses to run without."""
    listed = re.search(r"this\.options\(args, Seq\(([^)]*)\)", library)
    return re.findall(r'"(--[a-z-]+)"', listed.group(1)) if listed else []


def missing_options(text: str, required: List[str]) -> List[List[str]]:
    """What each QualityReport call in `text` leaves out of `required`, one list a call."""
    calls = [text[call.start():call.start() + LONGEST_CALL] for call in CALL.finditer(text)]
    return [[option for option in required if f"{option} " not in call] for call in calls]


class HotspotsToolTest(cli_harness.ToolCase):
    def setUp(self) -> None:
        super().setUp()
        self.root = self.path("root")
        os.makedirs(os.path.join(self.root, "scripts", "ci"))
        for name in ("hotspots", "own-checkout"):
            shutil.copy2(os.path.join(HERE, name), os.path.join(self.root, "scripts", name))
        shutil.copy2(self.fakes.program("sbt-warm", SBT_WARM), os.path.join(self.root, "scripts", "sbt-warm"))
        shutil.copy2(self.fakes.program("hotspots.py", RANK), os.path.join(self.root, "scripts", "ci", "hotspots.py"))

    def hotspots(self, *args: str, **extra: str) -> cli_harness.Done:
        return self.run_tool(*args, env=dict(extra), tool=os.path.join(self.root, "scripts", "hotspots"))

    def test_it_ranks_what_the_quality_measure_wrote(self) -> None:
        done = self.hotspots()
        self.assertEqual((0, "ranked measured\n"), (done.code, done.stdout), done.output)
        with open(os.path.join(self.root, "called")) as f:
            self.assertEqual([["qualityRows"]], [json.loads(line) for line in f])

    def test_files_already_measured_are_ranked_with_no_sbt_run(self) -> None:
        done = self.hotspots("--files", self.write("files.tsv", "given"))
        self.assertEqual((0, "ranked given\n"), (done.code, done.stdout), done.output)
        self.assertFalse(os.path.exists(os.path.join(self.root, "called")))

    def test_a_failed_measure_is_exit_2(self) -> None:
        done = self.hotspots(SBT_FAILS="1")
        self.assertEqual(2, done.code, done.output)
        self.assertIn("boom", done.stderr)


class QualityReportCallsTest(unittest.TestCase):
    def calls(self) -> Dict[str, List[List[str]]]:
        with open(os.path.join(ROOT, LIBRARY), encoding="utf-8") as f:
            required = required_options(f.read())
        self.assertIn("--effects", required)
        listed = tool_git.Git.here(ROOT).lines("ls-files", "--", *CALLERS)
        found: Dict[str, List[List[str]]] = {}
        for path in listed:
            if path.endswith(("_test.py", "-test.sh")) or not os.path.isfile(os.path.join(ROOT, path)):
                continue
            with open(os.path.join(ROOT, path), encoding="utf-8", errors="replace") as f:
                found[path] = missing_options(f.read(), required)
        return {path: missing for path, missing in found.items() if missing}

    def test_every_call_names_each_required_option(self) -> None:
        calls = self.calls()
        self.assertGreaterEqual(len(calls), 4, f"the calls were not found: {sorted(calls)}")
        self.assertEqual({}, {path: missing for path, missing in calls.items() if any(missing)})


if __name__ == "__main__":
    unittest.main()
