#!/usr/bin/env python3
"""The sbt check's lint lines folded into the basic set's (pre_push_sbt.folded): no spec runs twice, one fork a module."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
from pre_push_hook.checks.pre_push_sbt import folded, sbt_run, sbt_ticket  # noqa: E402

LOCAL_TESTS = os.path.join(os.path.dirname(os.path.abspath(__file__)), *[os.pardir] * 3, "hooks", "local-tests.txt")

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

    def test_the_real_basic_set_leaves_the_specs_booting_an_sbt_to_the_lint_registry(self) -> None:
        """Each boots a whole `sbt -batch` (44 s for ForkDeathSpec): the basic deploy line excludes it, the lint line stays apart."""
        basic = [line.split(" sbt ", 1)[1] for line in open(LOCAL_TESTS).read().splitlines()
                 if line.startswith("basic sbt ")]
        for spec in ("deploy.ForkDeathSpec", "deploy.StaleDefinitionsSpec"):
            lint = f"repochecks/Test/testOnly {spec}"
            ran = [line for line in folded([lint], basic) if spec in line.replace(f"-{spec}", "")]
            self.assertEqual([lint], ran)


class SbtRunTest(unittest.TestCase):
    def test_a_kept_server_drops_its_session_settings_before_the_check(self) -> None:
        """A `set` left in the server (coverage instrumentation) must not reach the classes the ratchets read."""
        self.assertEqual(["/r/scripts/sbt-warm", "session clear; Test/compile; effectSites a b c"],
                         sbt_run("/r", True, ["Test/compile", "effectSites a b c"]))

    def test_a_batch_sbt_starts_with_no_session_and_runs_the_lines_as_given(self) -> None:
        self.assertEqual(["sbt", "-batch", "-Dsbt.server.forcestart=false", "Test/compile"],
                         sbt_run("/r", False, ["Test/compile"]))

    def test_the_side_by_side_measures_charge_the_ticket_for_both_their_heaps(self) -> None:
        self.assertEqual({"KINOWO_GOV_CORES": "6", "KINOWO_GOV_MEM_GB": "12"},
                         sbt_ticket(["Test/compile", "measuredRows a b c d e f g h i", "Lint/ratchetsWarnings"]))

    def test_a_run_without_them_keeps_the_default_ticket(self) -> None:
        self.assertEqual({}, sbt_ticket(["couplingReport a b c d e", "qualityTastyInputs; effectSites a b c"]))


if __name__ == "__main__":
    unittest.main()
