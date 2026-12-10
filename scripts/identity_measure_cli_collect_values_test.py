#!/usr/bin/env python3
"""The pure decisions of identity_measure_cli_collect.py: conclusions by country, whose judgements, the timings lines."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_measure_cli_collect_values as v  # noqa: E402


class CollectValuesTest(unittest.TestCase):
    def test_an_empty_conclusion_is_unfinished_and_a_nameless_line_is_skipped(self) -> None:
        self.assertEqual({"uk": "success", "pl": "unfinished"}, v.takes_conclusions("uk\tsuccess\npl\t\n\tfailure\n"))

    def test_the_checkouts_judgements_only_when_asked_for_and_present(self) -> None:
        self.assertIs(v.JudgementsFrom.CHECKOUT, v.judgements_source(True, True))
        self.assertIs(v.JudgementsFrom.COMMIT, v.judgements_source(True, False))
        self.assertIs(v.JudgementsFrom.COMMIT, v.judgements_source(False, True))

    def test_phases_skip_the_header_and_short_rows(self) -> None:
        self.assertEqual("uk phases: a 3s (ran), b 4s (reused)",
                         v.phases_text("identity-takes-uk", "phase\tsecs\tnote\na\t3\tran\nshort\t1\nb\t4\treused\n"))

    def test_the_first_line_or_none(self) -> None:
        self.assertEqual("abc", v.first_line_or_none("abc\ndef"))
        self.assertIsNone(v.first_line_or_none("\nx"))

    def test_the_timings_report_lists_the_run_then_its_phases(self) -> None:
        self.assertEqual(["timings of run 7", "  a", "  b", "  uk phases: x"], v.timings_report("7", "a\nb\n", ["uk phases: x"]))


if __name__ == "__main__":
    unittest.main()
