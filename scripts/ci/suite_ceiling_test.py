"""`run_convergence_suite.py ceiling` and suite_ceiling.py's judgement, on an in-memory disk: what a suite stopped at its ceiling is called, by the runner it ran on."""
from __future__ import annotations

import os
import re
import sys
import unittest
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import run_convergence_suite  # noqa: E402
from seams.tool_files import Files  # noqa: E402

LEG = "order-independence-p01-pass1 (united-states)"
ENV = {"LEG": LEG, "LIMIT_MINUTES": "30", "RUNNER_TEMP": "/runner/temp", "GITHUB_STEP_SUMMARY": "/runner/summary"}
# agentctl's lib/agentctl/classify.py UNKNOWN_LOG: a cause outside the code.
OUTSIDE_THE_CODE = re.compile(r"::(error|warning)[^:]*::UNKNOWN: ")


def cpuinfo(clock: str) -> str:
    return "".join(f"processor\t: {n}\nmodel name\t: AMD EPYC 9V45 96-Core Processor\n{clock}\n" for n in range(4))


class Ceiling:
    """One row's report, `ran` seconds after its suite started."""

    def __init__(self, clock: str = "cpu MHz\t\t: 4241.5", load: str = "2.35 2.94 3.40", ran: int = 1800) -> None:
        self.files = Files.in_memory()
        self.files.write_text("/proc/cpuinfo", cpuinfo(clock))
        self.files.write_text("/proc/loadavg", f"{load} 3/400 999\n")
        self.files.write_text("/runner/temp/suite-started", "1000\n")
        self.said: List[str] = []
        run_convergence_suite.report_ceiling(ENV, self.files, 1000.0 + ran, self.said.append)

    def why(self) -> str:
        return self.files.read_text_or("/runner/temp/leg-verdict-why", "")


class SuiteCeilingTest(unittest.TestCase):
    def test_throttled_cores_are_a_cause_outside_the_code(self) -> None:
        # Identity model convergence #2258: the runner's own numbers.
        row = Ceiling(clock="cpu MHz\t\t: 603.2")
        self.assertRegex(row.said[0], OUTSIDE_THE_CODE)
        self.assertIn("load 2.35 / 2.94 / 3.40 (1/5/15 min) on 4 cores of AMD EPYC 9V45 96-Core Processor at 603 MHz", row.said[0])
        self.assertEqual("UNKNOWN: runner's cores throttled to 603 MHz, 30-min suite ceiling\n", row.why())

    def test_the_throttled_status_fits_a_commit_status(self) -> None:
        self.assertLessEqual(len(f"{LEG} FAILED: {Ceiling(clock='cpu MHz : 603.2').why().strip()}"), 140)

    def test_the_slowest_healthy_clock_seen_is_not_throttled(self) -> None:
        self.assertNotRegex(Ceiling(clock="cpu MHz\t\t: 2873.0").said[0], OUTSIDE_THE_CODE)

    def test_contention_is_an_infra_verdict(self) -> None:
        row = Ceiling(load="61.2 58.0 40.1")
        self.assertIn("timed out under load", row.why())
        self.assertIn("an infra verdict", row.said[0])

    def test_healthy_idle_cores_do_not_excuse_the_suite(self) -> None:
        row = Ceiling()
        self.assertNotIn("infra", row.said[0])
        self.assertIn("not explained by the runner", row.why())

    def test_an_unread_clock_is_said_and_blames_nothing(self) -> None:
        row = Ceiling(clock="flags : none")
        self.assertIn("at an unread clock", row.said[0])
        self.assertNotRegex(row.said[0], OUTSIDE_THE_CODE)

    def test_a_suite_that_failed_before_its_ceiling_is_left_to_its_own_red(self) -> None:
        row = Ceiling(clock="cpu MHz\t\t: 603.2", ran=1739)
        self.assertEqual(([], ""), (row.said, row.why()))

    def test_a_row_whose_suite_never_started_says_nothing(self) -> None:
        said: List[str] = []
        run_convergence_suite.report_ceiling(ENV, Files.in_memory(), 5000.0, said.append)
        self.assertEqual([], said)


if __name__ == "__main__":
    unittest.main()
