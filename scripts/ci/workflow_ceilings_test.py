#!/usr/bin/env python3
"""workflow_ceilings.py: the pure decisions over a workflow's jobs -- which job calls a workflow, whose own ceiling it
has none, and where a called workflow's jobs sit among the caller's.

    python3 scripts/ci/workflow_ceilings_test.py
"""
from __future__ import annotations

import os
import re
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import workflow_ceilings as wc  # noqa: E402


class JobEntriesTest(unittest.TestCase):
    def test_a_call_has_no_ceiling_and_any_other_job_its_timeout(self) -> None:
        entries = wc.job_entries({"build": ({"timeout-minutes": "30"}, ""),
                                  "leg": ({"uses": "./.github/workflows/leg.yml"}, "")})
        self.assertEqual((30, ""), (entries[0].ceiling, entries[0].calls))
        self.assertEqual((None, "./.github/workflows/leg.yml"), (entries[1].ceiling, entries[1].calls))

    def test_a_workflow_adds_nothing_when_followed_already_or_no_file(self) -> None:
        files = {"main.yml": "jobs:\n  build:\n    timeout-minutes: 12\n  again:\n    uses: ./.github/workflows/main.yml\n"}
        found = wc.workflow_ceilings(".github/workflows/main.yml", lambda name: files.get(name, ""))
        self.assertEqual([12, None], [ceiling for _, _, ceiling in found])
        self.assertEqual([], wc.workflow_ceilings("absent.yml", lambda name: files.get(name, "")))
        self.assertEqual([], wc.workflow_ceilings("", files.__getitem__))

    def test_a_called_workflows_ceilings_come_just_before_the_calls_own(self) -> None:
        entries = [wc.JobEntry(re.compile("a"), 1, 10, ""), wc.JobEntry(re.compile("c"), 1, None, "./x.yml")]
        inner = [(re.compile("x"), 1, 5)]
        found = wc.with_called(entries, [inner])
        self.assertEqual([10, 5, None], [ceiling for _, _, ceiling in found])


if __name__ == "__main__":
    unittest.main()
