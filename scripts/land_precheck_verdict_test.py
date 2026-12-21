#!/usr/bin/env python3
"""The pure verdicts of scripts/land_precheck.py: an sbt step's status and the last line."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import land_precheck as p  # noqa: E402
from land_precheck_lines import final_line, without_gitops_flag  # noqa: E402


class SbtVerdictTest(unittest.TestCase):
    def test_a_zero_exit_passes_with_no_detail(self) -> None:
        self.assertEqual(("PASS", ""), p.sbt_verdict(0, "anything"))

    def test_a_step_whose_bound_ran_out_is_unchecked_with_its_text(self) -> None:
        self.assertEqual(("UNCHECKED", "log"), p.sbt_verdict(p.BOUND_ENDED[0], "log"))

    def test_any_other_failure_is_a_fail_with_the_failure_s_own_lines(self) -> None:
        status, detail = p.sbt_verdict(1, "[error] boom\n")
        self.assertEqual(("FAIL", p.refusal_detail("[error] boom\n")), (status, detail))


class FinalLineTest(unittest.TestCase):
    def test_a_failed_step_wins_over_an_unchecked_one(self) -> None:
        self.assertEqual(("PRECHECK FAIL: a (3 s)", 1), final_line(" a", " b", 3))

    def test_an_unchecked_step_without_a_failure_exits_2(self) -> None:
        self.assertEqual(("PRECHECK UNCHECKED: b (3 s)", 2), final_line("", " b", 3))

    def test_nothing_failed_or_unchecked_passes(self) -> None:
        self.assertEqual(("PRECHECK PASS (3 s)", 0), final_line("", "", 3))


class GitopsEnvironmentTest(unittest.TestCase):
    def test_an_inherited_gitops_flag_is_dropped(self) -> None:
        self.assertEqual({"PATH": "/bin"}, without_gitops_flag({"PATH": "/bin", "PREPUSH_GITOPS": "1"}))


if __name__ == "__main__":
    unittest.main()
