#!/usr/bin/env python3
"""order_compare_verdicts.verdict_json: the run's word and order-verdict.json's text from each leg's readings."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import order_compare_verdicts as verdicts  # noqa: E402


class VerdictJsonTest(unittest.TestCase):
    def test_no_leg_recorded_is_no_verdict(self) -> None:
        self.assertEqual(("none", '{"verdict":"none","legs":{}}\n'), verdicts.verdict_json([]))

    def test_a_regression_outranks_an_order_dependence_and_each_leg_lists_its_failing_tests(self) -> None:
        word, text = verdicts.verdict_json([("reverse", "order", ["A", ""], []), ("shuffled", "regression", ["B"], ["B", "C"])])
        self.assertEqual("regression", word)
        self.assertEqual('{"verdict":"regression","legs":{"reverse":{"verdict":"order","failed":["A"],"default_order_failed":[]},'
                         '"shuffled":{"verdict":"regression","failed":["B"],"default_order_failed":["B","C"]}}}\n', text)


if __name__ == "__main__":
    unittest.main()
