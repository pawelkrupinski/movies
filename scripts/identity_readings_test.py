#!/usr/bin/env python3
"""The pure readings of the identity tools' files: a stored result's key, the Polish takes' judgement keys, a what-if run's
verdict lines and the files they publish."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import identity_impact_check_mutations as mutations  # noqa: E402
import identity_measure_cli_run as measure_run  # noqa: E402
import identity_stamp_carry_published as published  # noqa: E402


class IdentityReadingsTest(unittest.TestCase):
    def test_a_result_key_file_gives_five_fields_the_pinned_recording_empty_and_a_short_file_empty_ones(self) -> None:
        self.assertEqual(("k", "c", "b", "", "pl,uk"), measure_run.result_key_fields("k\tc\tb\tpinned\tpl,uk"))
        self.assertEqual(("k", "c", "", "", ""), measure_run.result_key_fields("k\tc"))

    def test_the_polish_takes_key_their_judgements_by_venue_and_by_any_venue(self) -> None:
        text = "country\tvenue\ttitle\tfilm\nuk\tV\tT\tF\npl\tMuza\tRaw\ttmdb:1\n"
        self.assertEqual({("pl", "Muza", "Raw", "tmdb:1"), ("pl", "*", "Raw", "tmdb:1")}, mutations.pl_take_keys(text))

    def test_a_runs_lines_are_those_naming_its_asset_and_each_country_gets_its_diff_files(self) -> None:
        lines = published.run_lines("pl\tx\ty\ttakes-diff-pl\tz\tfinal\tA\nuk\tx\ty\ttakes-diff-uk\tz\ttakes\tB\n", "A")
        self.assertEqual(1, len(lines))
        self.assertEqual({"pl": {"takes": "takes-diff-pl", "final": "final-diff-pl", "transient": "transient-pl"}},
                         published.lines_diff_paths(lines))


if __name__ == "__main__":
    unittest.main()
