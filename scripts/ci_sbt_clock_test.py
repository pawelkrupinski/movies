#!/usr/bin/env python3
"""scripts/ci_sbt.py's wait for a run to complete, on a manual clock and a recording runner: the polls sleep the
KINOWO_CI_SBT_POLL interval and the deadline is the injected clock's, no real time passes."""
from __future__ import annotations

import json
import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_sbt  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class Statuses(tool_process.RecordingRunner):
    def __init__(self, statuses: List[str]) -> None:
        super().__init__()
        self.statuses = statuses

    def captured(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(0, json.dumps({"status": self.statuses.pop(0)}), "")


def waiting(clock: ManualClock, runner: Statuses) -> ci_sbt.CiSbt:
    options = ci_sbt.options(["--", "true"])
    return ci_sbt.CiSbt(options, {"KINOWO_CI_SBT_POLL": "7", "KINOWO_CI_SBT_TIMEOUT": "20"}, runner, Files.in_memory(), clock)


class CompletedTest(unittest.TestCase):
    def test_each_poll_that_is_not_complete_sleeps_the_poll_interval_then_the_completed_view_is_returned(self) -> None:
        clock, runner = ManualClock(), Statuses(["in_progress", "queued", "completed"])
        self.assertEqual({"status": "completed"}, waiting(clock, runner).completed("9"))
        self.assertEqual([7.0, 7.0], clock.slept)

    def test_a_run_not_complete_by_the_deadline_is_no_verdict(self) -> None:
        clock, runner = ManualClock(), Statuses(["in_progress"] * 9)
        with self.assertRaises(ci_sbt.NoVerdict):
            waiting(clock, runner).completed("9")
        self.assertEqual([7.0, 7.0, 7.0], clock.slept)

    def test_the_poll_interval_is_read_once_however_many_passes(self) -> None:
        reads: List[str] = []

        class Counting(dict):  # type: ignore[type-arg]
            def get(self, key, default=None):  # type: ignore[no-untyped-def]
                reads.append(key)
                return super().get(key, default)

        runner = Statuses(["in_progress", "queued", "completed"])
        sbt = ci_sbt.CiSbt(ci_sbt.options(["--", "true"]), Counting(KINOWO_CI_SBT_POLL="7", KINOWO_CI_SBT_TIMEOUT="20"),
                           runner, Files.in_memory(), ManualClock())
        sbt.completed("9")
        self.assertEqual(1, reads.count("KINOWO_CI_SBT_POLL"))


if __name__ == "__main__":
    unittest.main()
