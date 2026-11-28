#!/usr/bin/env python3
"""scripts/local-mirror/freshness, black-box (cli_harness): its arguments reach the mongosh rule scripts as the
variables they read, and mongosh's exit maps to 0 fresh / 2 no mirror / 3 stale. mongosh is a fake: no Mongo is
contacted. Ported from freshness-test.sh case for case; the same cases hold the shell tool and its Python rewrite.
Run: python3 scripts/local-mirror/freshness_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402


class FreshnessTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/local-mirror/freshness.py", "scripts/local-mirror/freshness")

    def setUp(self) -> None:
        super().setUp()
        self.fakes.script("mongosh", 'exit "${STUB_MONGOSH_EXIT:-0}"')

    def fresh(self, *args: str, exit_code: str = "") -> cli_harness.Done:
        self.fakes.clear()
        return self.run_tool(*args, env={"LOCAL_MIRROR_PORT": None, "STUB_MONGOSH_EXIT": exit_code or None})

    def mongosh(self) -> str:
        return " ".join(self.fakes.calls("mongosh")[0])

    def test_no_country_asks_all_five_with_the_default_lag_against_the_local_mirror(self) -> None:
        done = self.fresh()
        self.assertEqual(0, done.code, done.output)
        args = self.mongosh()
        self.assertIn("var CCS=['pl','de','uk','us','es']", args)
        self.assertIn("var MAX_LAG_MS=21600000", args)
        self.assertIn("var GENERATION=false", args)
        self.assertIn("mongodb://127.0.0.1:28017", args)
        self.assertRegex(args, r"--file \S*mirror-targets.js --file \S*staleness-rule.js --file \S*freshness-rule.js "
                               r"--file \S*freshness.js")

    def test_countries_are_lowercased_and_flags_reach_the_rule_scripts(self) -> None:
        self.fresh("DE", "uk", "--max-lag-hours", "1.5", "--need", "cinema_scrapes,venue_pages", "--quiet")
        args = self.mongosh()
        self.assertIn("var CCS=['de','uk']", args)
        self.assertIn("var MAX_LAG_MS=5400000", args)
        self.assertIn("var NEED=['cinema_scrapes','venue_pages']", args)
        self.assertIn("var QUIET=true", args)

    def test_generation_asks_for_the_seed_generation_line(self) -> None:
        self.fresh("pl", "--generation", "--quiet")
        self.assertIn("var GENERATION=true", self.mongosh())

    def test_not_before_takes_a_recordings_nanosecond_moment_as_epoch_ms(self) -> None:
        self.fresh("pl", "--not-before", "2026-10-06T03:05:51.123456789Z")
        self.assertIn("var NOT_BEFORE_MS=1791255951123", self.mongosh())

    def test_a_not_before_that_is_no_moment_and_an_unknown_argument_are_refused(self) -> None:
        self.assertEqual(2, self.fresh("pl", "--not-before", "yesterday").code)
        self.assertEqual(2, self.fresh("--wat").code)

    def test_mongoshs_exit_is_passed_on_when_it_is_a_verdict(self) -> None:
        self.assertEqual(3, self.fresh("pl", exit_code="3").code)
        self.assertEqual(2, self.fresh("pl", exit_code="2").code)

    def test_any_other_mongosh_failure_says_the_mirror_did_not_answer_naming_the_starter(self) -> None:
        done = self.fresh("pl", exit_code="1")
        self.assertEqual(2, done.code, done.output)
        self.assertIn("start-local-mongo.sh", done.stderr)


if __name__ == "__main__":
    unittest.main()
