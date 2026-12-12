#!/usr/bin/env python3
"""pre_push_scripttests.py: a failed self-run shows the table's failing rows first, so agentctl's verdict names the test."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "..", "lib"))
from pre_push_hook.checks import pre_push_scripttests as st  # noqa: E402


class FailureLinesTest(unittest.TestCase):
    def test_a_failing_row_behind_a_long_block_is_still_shown_first(self) -> None:
        log = ["PASS      3s  scripts/a-test.sh", *[f"noise {i}" for i in range(200)], "FAIL      9s  scripts/b-test.sh",
               "POLLUTE  505s  scripts/c-test.sh (floor)"]
        shown = st.failure_lines(log)
        self.assertEqual(["FAIL      9s  scripts/b-test.sh", "POLLUTE  505s  scripts/c-test.sh (floor)"], shown[:2])
        self.assertEqual(st.SHOWN, len(shown))
        self.assertNotIn("PASS      3s  scripts/a-test.sh", shown)


if __name__ == "__main__":
    unittest.main()
