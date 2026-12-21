#!/usr/bin/env python3
"""The pure decisions of identity_measure_cli_paths.py: the kept patterns, matches.sh's answer, the patch-id, the stored
entry and what a run's artifacts must hold."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_measure_cli_path_values as v  # noqa: E402


class PathValuesTest(unittest.TestCase):
    def test_the_plumbing_is_left_out_of_the_patterns_and_the_takes_checks_own_scripts_kept(self) -> None:
        text = v.patterns_text("worker/**\n.github/x\nscripts/ci/identity_takes_diff.py\nscripts/other.py\n")
        self.assertEqual(["worker/**", "scripts/ci/identity_takes_diff.py", *v.READ_BY_THE_CHECK], (text or "").splitlines())

    def test_a_ref_with_no_convergence_paths_or_only_plumbing_has_no_patterns(self) -> None:
        self.assertIsNone(v.patterns_text(None))
        self.assertIsNone(v.patterns_text(".github/x\nscripts/y\n"))

    def test_matches_sh_says_moves_none_or_unknown(self) -> None:
        self.assertIs(v.PathMatch.MOVES, v.path_match(0, "true\n"))
        self.assertIs(v.PathMatch.NONE_MOVE, v.path_match(0, "false\n"))
        self.assertIs(v.PathMatch.UNKNOWN, v.path_match(2, "true"))

    def test_the_patch_id_is_the_first_word_or_empty_on_failure(self) -> None:
        self.assertEqual("abc", v.patch_id(0, "abc def\n"))
        self.assertEqual("", v.patch_id(1, "abc def"))

    def test_the_footprint_is_the_named_countries_in_order_and_every_one_on_failure_or_all(self) -> None:
        self.assertEqual("pl,uk", v.footprint_countries(0, "uk,pl\n"))
        everything = v.footprint_countries(1, "")
        self.assertEqual(everything, v.footprint_countries(0, "all"))
        self.assertIn("pl", everything.split(","))

    def test_a_stored_entry_needs_three_fields_the_last_a_number(self) -> None:
        self.assertEqual(("run", "head", 12), v.parse_entry("run\thead\t12\n"))
        self.assertEqual(("run", "head", -1), v.parse_entry("run\thead\t-1"))
        self.assertIsNone(v.parse_entry("run\thead\n"))
        self.assertIsNone(v.parse_entry("run\thead\tx"))

    def test_artifacts_answer_when_every_country_is_there_and_none_names_a_recording(self) -> None:
        directories = {"identity-takes-pl", "identity-takes-uk"}
        self.assertTrue(v.holds_countries("pl,uk", directories, [False, False]))
        self.assertFalse(v.holds_countries("pl,de", directories, [False]))
        self.assertFalse(v.holds_countries("pl", directories, [False, True]))

    def test_hidden_entries_and_the_default_reuse_age(self) -> None:
        self.assertEqual(["a", "b"], v.visible([".tmp", "a", "b"]))
        self.assertEqual(24, v.reuse_hours(None))
        self.assertEqual(6, v.reuse_hours("6"))
        self.assertTrue(v.names_recording(["x", "named foo"]))
        self.assertFalse(v.names_recording(["pinned"]))

    def test_a_run_answers_a_change_only_once_downloaded_and_where_the_ref_has_patterns(self) -> None:
        self.assertTrue(v.storable(True, "/p"))
        self.assertFalse(v.storable(False, "/p"))
        self.assertFalse(v.storable(True, None))

    def test_a_stored_measurement_is_looked_up_only_with_patterns_and_a_change_id(self) -> None:
        self.assertTrue(v.reusable("/p", "abc"))
        self.assertFalse(v.reusable(None, "abc"))
        self.assertFalse(v.reusable("/p", ""))


if __name__ == "__main__":
    unittest.main()
