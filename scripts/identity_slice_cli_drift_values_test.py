#!/usr/bin/env python3
"""The pure decisions of identity_slice_cli_drift.py: the replay's verdict line, what its logs mention."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_slice_cli_drift_values as v  # noqa: E402


class DriftValuesTest(unittest.TestCase):
    def test_the_last_verdict_line_wins(self) -> None:
        text = "## de: 1 listings\n## DRIFT VERDICT: RED\nnoise\n## DRIFT VERDICT: CLEAN\n"
        self.assertEqual("CLEAN", v.last_verdict(text))

    def test_a_replay_with_no_verdict_line_has_none(self) -> None:
        self.assertEqual("", v.last_verdict("java.lang.OutOfMemoryError\n"))
        self.assertEqual("", v.last_verdict(""))

    def test_a_verdict_must_start_its_line(self) -> None:
        self.assertEqual("", v.last_verdict("x ## DRIFT VERDICT: CLEAN\n"))

    def test_any_text_holding_the_needle_is_a_mention(self) -> None:
        self.assertTrue(v.mentioned_in("OutOfMemoryError", ["", "java.lang.OutOfMemoryError: heap"]))
        self.assertFalse(v.mentioned_in("OutOfMemoryError", ["", "fine"]))
        self.assertFalse(v.mentioned_in("x", []))


if __name__ == "__main__":
    unittest.main()
