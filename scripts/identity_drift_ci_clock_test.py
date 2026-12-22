#!/usr/bin/env python3
"""identity_drift_ci_baseline.Poll.until_ended reads the clock once a pass (read once per unit of work)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_drift_ci_baseline as baseline  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class CountingClock:
    def __init__(self) -> None:
        self.reads = 0

    def __call__(self) -> float:
        self.reads += 1
        return 0.0


class Reads:
    """The run's reads: one unfinished pass, then a completed run with no drift rows."""

    def __init__(self) -> None:
        self.statuses: List[Optional[str]] = ["in_progress", "completed"]

    def drift_jobs(self, run: str) -> List[object]:
        return []

    def status(self, run: str) -> Optional[str]:
        return self.statuses.pop(0)


class UntilEndedTest(unittest.TestCase):
    def test_each_pass_reads_the_clock_once(self) -> None:
        clock = CountingClock()
        poll = baseline.Poll(Reads(), "7", [], clock, 0.0, {}, Files.in_memory(), lambda _: None)  # type: ignore[arg-type] # a stand-in for the run reads
        poll.until_ended(5)
        self.assertEqual(2 + 1, clock.reads)  # two passes, plus the one the deadline starts from


if __name__ == "__main__":
    unittest.main()
