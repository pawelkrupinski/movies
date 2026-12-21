#!/usr/bin/env python3
"""The pure decisions of scripts/identity_what_if_cli_flow.py: the answer arguments, the side mode, the exit status, the vault."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_what_if_cli_flow as f  # noqa: E402


class AnswerArgumentsTest(unittest.TestCase):
    def test_offline_answers_name_no_directory(self) -> None:
        self.assertEqual(["--answers", "offline"], f.answer_arguments("offline", "", "/cache"))

    def test_other_answers_name_the_given_directory_or_the_cache_s(self) -> None:
        self.assertEqual(["--answers", "live", "--answers-dir", "/d"], f.answer_arguments("live", "/d", "/cache"))
        self.assertEqual(["--answers", "cached", "--answers-dir", "/cache/what-if-answers"],
                         f.answer_arguments("cached", "", "/cache"))

    def test_the_side_mode_is_offline_or_live(self) -> None:
        self.assertEqual(("offline", "live", "live"), (f.side_mode("offline"), f.side_mode("live"), f.side_mode("cached")))


class StatusTest(unittest.TestCase):
    def test_a_country_that_failed_sets_the_status_and_one_that_passed_keeps_it(self) -> None:
        self.assertEqual(3, f.latest_failure(3, 1))
        self.assertEqual(1, f.latest_failure(0, 1))


class VaultTest(unittest.TestCase):
    def test_the_vault_is_asked_for_live_answers_with_no_key_and_not_yet_tried(self) -> None:
        self.assertTrue(f.vault_wanted("live", {}))
        self.assertFalse(f.vault_wanted("live", {"TMDB_API_KEY": "k"}))
        self.assertFalse(f.vault_wanted("live", {"KINOWO_WHAT_IF_NO_VAULT": "1"}))
        self.assertFalse(f.vault_wanted("cached", {}))

    def test_live_answers_with_no_key_fall_back_to_the_store(self) -> None:
        self.assertTrue(f.keyless_live("live", {"KINOWO_WHAT_IF_NO_VAULT": "1"}))
        self.assertFalse(f.keyless_live("live", {"TMDB_API_KEY": "k"}))
        self.assertFalse(f.keyless_live("offline", {}))


if __name__ == "__main__":
    unittest.main()
