#!/usr/bin/env python3
"""The sbt check's lint lines folded into the basic set's (pre_push_sbt.folded): no spec runs twice, one fork a module."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from pre_push_hook.checks.pre_push_sbt import folded  # noqa: E402

BASIC = ["Test/compile", "e2e/testOnly services.movies.FilmScheduleEndToEndSpec",
         "worker/testOnly tools.DocCommentPlacementSpec deploy.*", "repochecks/testOnly deploy.*"]


class FoldedTest(unittest.TestCase):
    def test_a_lint_its_modules_basic_line_selects_runs_once_in_that_line(self) -> None:
        self.assertEqual(["Test/compile", "e2e/testOnly services.movies.FilmScheduleEndToEndSpec",
                          "worker/testOnly tools.DocCommentPlacementSpec deploy.* tools.NoWallClockInTestsSpec",
                          "repochecks/testOnly deploy.*"],
                         folded(["repochecks/Test/testOnly deploy.ASpec deploy.BSpec",
                                 "worker/Test/testOnly deploy.CSpec tools.DocCommentPlacementSpec tools.NoWallClockInTestsSpec"],
                                BASIC))

    def test_a_module_the_basic_set_runs_no_line_for_keeps_its_lint_line_first(self) -> None:
        self.assertEqual(["web/Test/testOnly lint.StandingSpec", *BASIC],
                         folded(["web/Test/testOnly lint.StandingSpec"], BASIC))

    def test_an_excluded_spec_or_an_options_line_keeps_the_lint_line_apart(self) -> None:
        basic = ["repochecks/testOnly deploy.* -deploy.GitopsSpec", "worker/testOnly services.identity.* -- -Dx=1"]
        self.assertEqual(["repochecks/Test/testOnly deploy.GitopsSpec", "worker/Test/testOnly services.identity.ASpec",
                          *basic],
                         folded(["repochecks/Test/testOnly deploy.GitopsSpec",
                                 "worker/Test/testOnly services.identity.ASpec"], basic))

    def test_an_exclusion_stays_last_when_specs_join(self) -> None:
        self.assertEqual(["repochecks/testOnly deploy.* tools.XSpec -deploy.GitopsSpec"],
                         folded(["repochecks/Test/testOnly deploy.ASpec tools.XSpec"],
                                ["repochecks/testOnly deploy.* -deploy.GitopsSpec"]))


if __name__ == "__main__":
    unittest.main()
