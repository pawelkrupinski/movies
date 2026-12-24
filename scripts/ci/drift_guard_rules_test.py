#!/usr/bin/env python3
"""drift_guard_rules.py: the pure readings behind the gauge rule (which changes need gauges, which trailers answer).

    python3 scripts/ci/drift_guard_rules_test.py
"""
from __future__ import annotations

import os
import sys
import unittest
from types import SimpleNamespace
from typing import Any, cast
from unittest import mock

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import drift_guard_rules as rules  # noqa: E402


class GaugeRuleTest(unittest.TestCase):
    def test_a_behaviour_change_needs_gauges_only_without_a_gauge_file_in_the_commit(self) -> None:
        gauge = "worker/src/main/scala/services/metrics/X.scala"
        self.assertFalse(rules.needs_gauges([], ["a"]))
        self.assertTrue(rules.needs_gauges(["a"], ["a"]))
        self.assertFalse(rules.needs_gauges(["a"], ["a", gauge]))

    def test_unmet_claims_are_none_when_one_shipped_trailer_has_no_problem(self) -> None:
        self.assertIsNone(rules.unmet_reasons(["x"], [None, "bad"]))
        self.assertEqual(["'Gauges: x' gives no why (write 'Gauges: none -- <why>')", "bad"],
                         rules.unmet_reasons(["x"], ["bad"]))
        self.assertEqual([], rules.unmet_reasons([], []))

    def test_no_shipped_trailer_is_checked_after_one_that_shows_its_gauges(self) -> None:
        checked: list[str] = []

        def problem(_c: object, value: str, in_push: set[str]) -> str | None:
            checked.append(value)
            return "bad" if value == "a" else None
        commit = cast(Any, SimpleNamespace(trailers={"gauges-shipped": ["a", "b", "c"]}))
        with mock.patch.object(rules, "shipped_gauge_problem", problem):
            self.assertIsNone(rules.unmet_gauge_claims(commit, set()))
        self.assertEqual(["a", "b"], checked)  # each check reads git: "c" is never asked

    def test_a_finding_names_the_files_and_each_reason_and_none_when_a_claim_is_met(self) -> None:
        self.assertEqual([], rules.missing_gauges(["w.scala"], None))
        found = rules.missing_gauges(["w.scala"], ["why one"])
        self.assertEqual(1, len(found))
        self.assertIn("(w.scala) without its gauges", found[0])
        self.assertIn("  why one.\n", found[0])

    def test_a_gauges_none_trailer_with_a_why_answers_for_the_gauges(self) -> None:
        self.assertTrue(rules.declares_none(["none -- the existing series see it"]))
        self.assertFalse(rules.declares_none(["tbd"]))


class RevertAndRefusalTest(unittest.TestCase):
    def test_a_revert_names_its_commit_and_any_other_message_none(self):
        sha = "a" * 40
        self.assertEqual(sha, rules.reverted_commit(f"Revert x\n\nThis reverts commit {sha}.\n"))
        self.assertIsNone(rules.reverted_commit("a plain fix"))

    def test_the_refusal_names_the_rules_and_the_unmatched_design_docs(self):
        plain = rules.red_fix_refusal(["a.scala", "b.scala"], [])
        self.assertIn("RULE code: a.scala b.scala\n", plain)
        self.assertNotIn("names no file", plain)
        self.assertIn("(Identity-Design: d.md names no file of the commit)", rules.red_fix_refusal(["a.scala"], ["d.md"]))


class ServingTest(unittest.TestCase):
    def test_serving_paths_are_the_changed_ones_the_probe_says_serve_sorted(self) -> None:
        asked: list[str] = []

        def serves_path(path: str) -> bool:
            asked.append(path)
            return path != "b"

        self.assertEqual(["a", "c"], rules.serving(["c", "b", "a"], serves_path))
        self.assertEqual(["c", "b", "a"], asked)


if __name__ == "__main__":
    unittest.main()
