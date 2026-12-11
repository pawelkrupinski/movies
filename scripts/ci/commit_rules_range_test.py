#!/usr/bin/env python3
"""commit_rules.range_options and range_refusals: a range's options and verdicts from the commits already read.

    python3 scripts/ci/commit_rules_range_test.py
"""
from __future__ import annotations

import os
import sys
import unittest
from types import SimpleNamespace

sys.path[:0] = [os.path.dirname(os.path.abspath(__file__))]
import commit_rules as rules  # noqa: E402


def commit(sha: str, **trailers: list[str]) -> SimpleNamespace:
    return SimpleNamespace(sha=sha, trailers={k.replace("_", "-"): v for k, v in trailers.items()},
                           label=lambda: f"{sha[:7]} subject")


class RangeOptionsTest(unittest.TestCase):
    def test_declared_slices_are_the_later_commits_sha_trailers_lowercased(self):
        commits = [commit("a" * 40), commit("b" * 40, drift_slice_for=["ABCDEF1 the slice", "not a sha trailer"])]
        got = rules.range_options({"registry": "r"}, {"x.scala"}, commits)  # type: ignore[arg-type]
        self.assertEqual({"registry": "r", "pushed": {"x.scala"}, "in_push": {"a" * 40, "b" * 40},
                          "declared": [("abcdef1", "the slice")]}, got)

    def test_the_options_given_are_left_unchanged(self):
        given: dict[str, object] = {"registry": "r"}
        rules.range_options(given, set(), [])  # type: ignore[arg-type]
        self.assertEqual({"registry": "r"}, given)


class RangeRefusalsTest(unittest.TestCase):
    def test_each_refusal_is_prefixed_with_its_commits_label(self):
        saved = rules.RULE_SETS
        rules.RULE_SETS = {"s": [lambda c, o: [f"no {o['k']}"] if c.sha == "b" else []]}  # type: ignore[dict-item]
        try:
            got = rules.range_refusals("s", [commit("a"), commit("b")], {"k": "v"})  # type: ignore[arg-type,dict-item]
        finally:
            rules.RULE_SETS = saved
        self.assertEqual(["b subject: no v"], got)


if __name__ == "__main__":
    unittest.main()
