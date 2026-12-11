#!/usr/bin/env python3
"""lane_handback_check.earlier_heads: the reflog's heads committed by the time a run was written, the lane's own head aside."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import lane_handback_check as check  # noqa: E402


class EarlierHeadsTest(unittest.TestCase):
    def test_only_heads_committed_by_the_run_and_not_the_lanes_head_are_kept_sorted(self) -> None:
        reflog = ["bbb 100", "aaa 90", "", "ccc 300", "head 50", "aaa 90"]
        self.assertEqual(["aaa", "bbb"], check.earlier_heads(reflog, 100.0, "head"))

    def test_a_reflog_with_nothing_earlier_gives_none(self) -> None:
        self.assertEqual([], check.earlier_heads(["ccc 300"], 100.0, "head"))


if __name__ == "__main__":
    unittest.main()
