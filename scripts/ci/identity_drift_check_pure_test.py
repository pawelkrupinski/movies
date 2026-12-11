#!/usr/bin/env python3
"""The pure helpers of identity_drift_check.py: what its report keeps, how it reads the divergence count, which rows a
seed's base stores and what the explorer says."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import identity_drift_check as check  # noqa: E402

LOG = "noise\n## de: 5 divergence(s), 2 allow-listed\n  3 listing(s)\n      row\n## de flips: 4, 1 known\nbuild noise\n"


class DriftCheckPureTest(unittest.TestCase):
    def test_the_report_keeps_the_verdict_lines_and_counts_and_rows_only(self) -> None:
        self.assertEqual(["## de: 5 divergence(s), 2 allow-listed", "  3 listing(s)", "      row", "## de flips: 4, 1 known"],
                         check.reported_lines(LOG))

    def test_the_report_before_the_flips_stops_at_the_flips_line_and_keeps_all_without_one(self) -> None:
        report = check.reported_lines(LOG)
        self.assertEqual(report[:3], check.before_flips(report))
        self.assertEqual(report[:3], check.before_flips(report[:3]))

    def test_open_divergences_are_found_less_allowed(self) -> None:
        self.assertEqual(3, check.open_divergences("## de: 5 divergence(s), 2 allow-listed, x"))

    def test_a_seeds_rows_keep_the_header_and_its_own_column_value(self) -> None:
        text = "h\ta\n1\tx\n2\ty\n1\tz\n"
        self.assertEqual("h\ta\n1\tx\n1\tz\n", check.seed_rows(text, 0, "1"))
        self.assertEqual("h\ta\n2\ty\n", check.seed_rows(text, 0, "2"))

    def test_a_stored_replay_holds_sbt_log_and_the_countrys_tsvs_sorted(self) -> None:
        self.assertEqual(["sbt.log", "drift-de.tsv", "flips-de.tsv"],
                         check.replay_tsvs(["flips-de.tsv", "flips-pl.tsv", "drift-de.tsv", "x.txt"], "de"))

    def test_the_explorer_names_each_flip_after_its_header(self) -> None:
        out = "film\tvenue\tx\tseed\nA\tV\t-\t7\n"
        self.assertEqual(["      explored: A | V [seed 7] -- not in the backlog"], check.explored_lines(out))
        self.assertEqual([], check.explored_lines("film\tvenue\n"))


if __name__ == "__main__":
    unittest.main()
