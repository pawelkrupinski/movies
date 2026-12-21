#!/usr/bin/env python3
"""cross_country.py: the pure reads of the mirror's exported rows -- blank lines skipped, listing facts grouped under the
(venue, raw title) they state.

    python3 scripts/ci/cross_country_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cross_country  # noqa: E402


class CrossCountryReadsTest(unittest.TestCase):
    def test_blank_lines_are_skipped(self) -> None:
        self.assertEqual(["a", " b"], list(cross_country.nonblank(["a", "", "  \n", " b"])))

    def test_facts_are_grouped_by_venue_and_raw_title(self) -> None:
        rows = [{"v": "v1", "t": "A", "n": 1}, {"v": "v1", "t": "A", "n": 2}, {"v": "v2", "t": "A", "n": 3}]
        facts = cross_country.facts_by_trace(rows)
        self.assertEqual([1, 2], [r["n"] for r in facts[("v1", "A")]])
        self.assertEqual([3], [r["n"] for r in facts[("v2", "A")]])


if __name__ == "__main__":
    unittest.main()
