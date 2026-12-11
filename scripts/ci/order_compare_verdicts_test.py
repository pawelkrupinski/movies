#!/usr/bin/env python3
"""order_compare_verdicts.verdict_json: the run's word and order-verdict.json's text from each leg's readings."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import order_compare_verdicts as verdicts  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class VerdictJsonTest(unittest.TestCase):
    def test_no_leg_recorded_is_no_verdict(self) -> None:
        self.assertEqual(("none", '{"verdict":"none","legs":{}}\n'), verdicts.verdict_json([]))

    def test_a_regression_outranks_an_order_dependence_and_each_leg_lists_its_failing_tests(self) -> None:
        word, text = verdicts.verdict_json([("reverse", "order", ["A", ""], []), ("shuffled", "regression", ["B"], ["B", "C"])])
        self.assertEqual("regression", word)
        self.assertEqual('{"verdict":"regression","legs":{"reverse":{"verdict":"order","failed":["A"],"default_order_failed":[]},'
                         '"shuffled":{"verdict":"regression","failed":["B"],"default_order_failed":["B","C"]}}}\n', text)


class RecordedLegsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.files = Files.in_memory()
        for name, text in (("scala-reverse.verdict", "order\n"), ("scala-reverse.txt", "a.A\n"),
                           ("android.verdict", "regression\n"), ("android.txt", "b.B\n"), ("android.control.txt", "b.B\n")):
            self.files.write_text(f"rec/{name}", text)

    def test_the_summary_lists_each_leg_in_name_order_and_says_what_scala_missed(self) -> None:
        text = verdicts.summary(self.files, "rec", "7")
        self.assertIn("- `android`: **REGRESSION, not an order dependence**: `b.B` fail in default order too\n"
                      "- `scala-reverse`: **order dependence (or a flake)**: `a.A` pass in default order\n", text)
        self.assertIn("`a.A` failed in the reverse order; the shuffled leg reached no verdict to compare it with", text)

    def test_the_verdict_is_the_worst_leg_and_its_json_is_recorded(self) -> None:
        self.assertEqual("regression", verdicts.run_verdict(self.files, "rec"))
        self.assertIn('"scala-reverse":{"verdict":"order","failed":["a.A"]', self.files.read_text("rec/order-verdict.json"))

    def test_a_directory_with_no_record_has_no_verdict(self) -> None:
        self.assertEqual("none", verdicts.run_verdict(self.files, "empty"))
        self.assertIn("no leg recorded a verdict", verdicts.summary(self.files, "empty", ""))


if __name__ == "__main__":
    unittest.main()
