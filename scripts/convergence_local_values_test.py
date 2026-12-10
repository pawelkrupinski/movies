#!/usr/bin/env python3
"""The pure decisions of convergence_local.py: the command line, its refusals, the bounds and the laid pair's place."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import convergence_local_values as v  # noqa: E402


class ConvergenceLocalValuesTest(unittest.TestCase):
    def test_the_flag_may_stand_anywhere_and_an_alias_replaces_the_countrys_suite(self) -> None:
        self.assertEqual(v.Invocation(True, "pl", "convergencePoland"), v.parse_invocation([v.FLAG, "pl"]))
        self.assertEqual(v.Invocation(True, "de", "myAlias"), v.parse_invocation(["de", "myAlias", v.FLAG]))
        self.assertEqual(v.Invocation(False, "uk", "convergenceUk"), v.parse_invocation(["uk", ""]))

    def test_an_unknown_country_gets_the_usage_and_a_run_without_the_flag_is_refused_with_the_faster_tools(self) -> None:
        self.assertIn("usage:", v.refusal_of(v.parse_invocation([v.FLAG, "xx"])) or "")
        refused = v.refusal_of(v.parse_invocation(["pl"])) or ""
        self.assertIn("refused", refused)
        self.assertIn(v.FASTER_TOOLS, refused)
        self.assertTrue(refused.endswith(f"add {v.FLAG}."))
        self.assertIsNone(v.refusal_of(v.parse_invocation([v.FLAG, "pl"])))

    def test_a_laid_directory_stands_and_a_recording_run_lives_in_the_identity_cache(self) -> None:
        self.assertEqual("/laid", v.pair_directory("/laid", True, "", "/home/a"))
        self.assertEqual("/home/a/.cache/kinowo-identity/recordings/573/pair/test/resources/fixtures",
                         v.pair_directory("573", False, "", "/home/a"))
        self.assertEqual("/c/recordings/573/pair/test/resources/fixtures", v.pair_directory("573", False, "/c", "/home/a"))

    def test_the_settings_default_when_empty(self) -> None:
        self.assertEqual("kinowo_conv_pl_7", v.database_name("", "pl", 7))
        self.assertEqual("mine", v.database_name("mine", "pl", 7))
        self.assertEqual(120, v.mongo_wait_seconds(""))
        self.assertEqual(5, v.mongo_wait_seconds("5"))
        self.assertEqual(21600.0, v.sbt_timeout_seconds(""))
        self.assertEqual(9.0, v.sbt_timeout_seconds("9"))

    def test_mongosh_errors_show_only_when_asked_and_its_output_only_on_success(self) -> None:
        self.assertEqual("", v.shown_stderr(True, "boom"))
        self.assertEqual("boom", v.shown_stderr(False, "boom"))
        self.assertEqual("1", v.stdout_if_ok(0, "1"))
        self.assertIsNone(v.stdout_if_ok(1, "1"))

    def test_a_missing_program_exits_127_and_any_other_failure_126(self) -> None:
        self.assertEqual(127, v.exec_failure_code(FileNotFoundError()))
        self.assertEqual(126, v.exec_failure_code(PermissionError()))
        self.assertEqual(("*-pl.json*", "*-pl-sample.json*"), v.corpus_patterns("pl"))


if __name__ == "__main__":
    unittest.main()
