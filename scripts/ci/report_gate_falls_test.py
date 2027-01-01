#!/usr/bin/env python3
"""report_gate_falls.py: the weekly run records its own falls, so the library's gate fails on rises only (Code reports 52976613528
went red on 29 unrecorded falls beside its 3 rises). Black-box over a scratch checkout: the tool, then the library's own `check`."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from typing import Dict, List, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
TOOL = os.path.join(HERE, "report_gate_falls.py")
LIBRARY = os.path.join(ROOT, "vendor", "ratchets", "python")
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import report_gate_falls  # noqa: E402
from harness import cli_harness  # noqa: E402

REGISTRY = "setting\tuncovered-reports\treports/*.info\nsetting\tuncovered-baseline\tbaseline.tsv\n"


def lcov(counts: Dict[str, Tuple[int, int]]) -> str:
    """An lcov report: each file with (uncovered, covered) lines."""
    return "".join(f"SF:{path}\n" + "".join(f"DA:{n},0\n" for n in range(1, uncovered + 1))
                   + "".join(f"DA:{n},1\n" for n in range(uncovered + 1, uncovered + covered + 1)) + "end_of_record\n"
                   for path, (uncovered, covered) in counts.items())


class Checkout:
    def __init__(self, case: unittest.TestCase, sources: List[str], baseline: Dict[str, int], report: Dict[str, Tuple[int, int]]) -> None:
        self.scratch = tempfile.TemporaryDirectory()
        case.addCleanup(self.scratch.cleanup)
        self.root = self.scratch.name
        for path in sources:
            self.write(path, "object A\n")
        self.write("ratchets.tsv", REGISTRY)
        self.write("baseline.tsv", "limit\tuncovered\t0\n" + "".join(f"uncovered\t{p}\t{n}\n" for p, n in baseline.items()))
        self.write("reports/module.info", lcov(report))
        cli_harness.scratch_repo(self.root)

    def write(self, path: str, text: str) -> None:
        full = os.path.join(self.root, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w", encoding="utf-8") as f:
            f.write(text)

    def read(self, path: str) -> str:
        with open(os.path.join(self.root, path), encoding="utf-8") as f:
            return f.read()

    def run(self, *argv: str) -> Tuple[int, str]:
        env = cli_harness.isolated_env(os.environ, {"PYTHONPATH": LIBRARY})
        done = subprocess.run([sys.executable, "-B", *argv], cwd=self.root, env=env, capture_output=True, text=True, timeout=60)
        return done.returncode, done.stdout + done.stderr

    def weekly_step(self) -> Tuple[int, str, int, str]:
        """The workflow's step: the falls recorded, then the library's check."""
        falls, said = self.run(TOOL, "uncovered", "--out", "recorded.tsv")
        check, judged = self.run("-m", "ratchets.uncovered_gate", "check")
        return falls, said, check, judged

    def rows(self, path: str = "baseline.tsv") -> List[str]:
        return [line for line in self.read(path).splitlines() if line.startswith("uncovered\t")]


class WeeklyStepTest(unittest.TestCase):
    def test_falls_alone_pass_and_are_recorded_in_the_run_s_baseline(self) -> None:
        checkout = Checkout(self, ["src/A.scala", "src/B.scala"], {"src/A.scala": 3, "src/B.scala": 1, "src/Deleted.scala": 2},
                            {"src/A.scala": (1, 2), "src/B.scala": (0, 1)})
        before, _ = checkout.run("-m", "ratchets.uncovered_gate", "check")
        self.assertEqual(1, before, "the library's fall lock alone refuses them")
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 0), (falls, check), said + judged)
        self.assertEqual(["uncovered\tsrc/A.scala\t1"], checkout.rows())
        self.assertEqual(checkout.read("baseline.tsv"), checkout.read("recorded.tsv"))
        self.assertIn("src/A.scala 3 -> 1", said)
        self.assertIn("src/B.scala 1 -> 0", said)
        self.assertIn("src/Deleted.scala 2 -> 0", said)
        self.assertIn("3 file(s) fell by 5", said)

    def test_a_rise_fails_the_step_and_is_never_recorded_beside_the_falls(self) -> None:
        checkout = Checkout(self, ["src/A.scala", "src/B.scala", "src/New.scala"], {"src/A.scala": 3, "src/B.scala": 2},
                            {"src/A.scala": (5, 0), "src/B.scala": (1, 1), "src/New.scala": (1, 0)})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 1), (falls, check), said + judged)
        self.assertEqual(["uncovered\tsrc/A.scala\t3", "uncovered\tsrc/B.scala\t1"], checkout.rows("recorded.tsv"))
        self.assertIn("src/A.scala", judged)
        self.assertIn("src/New.scala", judged)
        self.assertNotIn("fell below", judged.lower())

    def test_a_file_no_report_names_keeps_its_row_so_the_gate_still_refuses_it(self) -> None:
        checkout = Checkout(self, ["src/A.scala", "src/Unmeasured.scala"], {"src/A.scala": 1, "src/Unmeasured.scala": 4},
                            {"src/A.scala": (1, 0)})
        falls, said, check, judged = checkout.weekly_step()
        self.assertEqual((0, 1), (falls, check), said + judged)
        self.assertIn("uncovered\tsrc/Unmeasured.scala\t4", checkout.rows())
        self.assertIn("src/Unmeasured.scala", judged)

    def test_no_report_is_could_not_measure_and_the_baseline_is_untouched(self) -> None:
        checkout = Checkout(self, ["src/A.scala"], {"src/A.scala": 1}, {})
        os.remove(os.path.join(checkout.root, "reports/module.info"))
        written = checkout.read("baseline.tsv")
        falls, said = checkout.run(TOOL, "uncovered")
        self.assertEqual(2, falls, said)
        self.assertEqual(written, checkout.read("baseline.tsv"))


class RecordedTest(unittest.TestCase):
    def test_only_the_gate_s_kind_falls_and_other_rows_stay(self) -> None:
        rows, falls = report_gate_falls.recorded(
            "uncovered", {("limit", "uncovered"): 0.0, ("uncovered", "a"): 2.0, ("other", "a"): 5.0}, {"a": 1}, lambda _: True)
        self.assertEqual({("limit", "uncovered"): 0.0, ("uncovered", "a"): 1.0, ("other", "a"): 5.0}, rows)
        self.assertEqual([report_gate_falls.Fall("a", 2.0, 1.0)], falls)


class WorkflowTest(unittest.TestCase):
    def workflow(self) -> str:
        with open(os.path.join(ROOT, ".github", "workflows", "code-reports.yml"), encoding="utf-8") as f:
            return f.read()

    def test_both_gates_record_their_falls_before_the_check_and_upload_the_baseline(self) -> None:
        text = self.workflow()
        for gate, module, baseline in (("uncovered", "uncovered_gate", "uncovered-baseline.tsv"),
                                       ("mutants", "mutants_gate", "mutants-baseline.tsv")):
            falls = f"scripts/ci/report_gate_falls.py {gate} --out target/{baseline}"
            self.assertIn(falls, text)
            self.assertLess(text.index(falls), text.index(f"python3 -B -m ratchets.{module} check"))
            self.assertIn(f"name: {gate}-baseline-recorded", text)


if __name__ == "__main__":
    unittest.main()
