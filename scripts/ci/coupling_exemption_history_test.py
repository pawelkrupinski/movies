#!/usr/bin/env python3
"""coupling_exemption_history.py: the pure parts of the exemption-row admission check -- git's trailer output split, and
the refusal's text.

    python3 scripts/ci/coupling_exemption_history_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import coupling_exemption_history as history  # noqa: E402


class PureHistoryTest(unittest.TestCase):
    def test_trailer_values_are_split_on_the_separator_and_blanks_dropped(self) -> None:
        self.assertEqual(["a", "b"], history.split_trailers(" a \x1e\x1e b\x1e \n"))
        self.assertEqual([], history.split_trailers(""))

    def test_the_refusal_names_the_range_and_lists_each_row(self) -> None:
        text = history.refusal_text("a..b", "x.tsv", ["row one", "row two"])
        lines = text.splitlines()
        self.assertIn("a..b (x.tsv)", lines[0])
        self.assertEqual(["  - row one", "  - row two"], lines[1:3])
        self.assertTrue(lines[3].startswith("  The reason: "))


if __name__ == "__main__":
    unittest.main()
