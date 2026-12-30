"""What the hook's run decides over values it read (pre_push_steps): the push's source, the squash guard, the step after the
selection, the exit a failed run has, the --verify-only additions.
Run: python3 scripts/lib/pre_push_hook/pre_push_steps_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from pre_push_hook import pre_push_steps as steps  # noqa: E402
from pre_push_hook.pre_push_run import Run  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class MeasureCacheTest(unittest.TestCase):
    def test_the_checks_share_the_measures_in_the_git_dir_every_worktree_has_in_common(self) -> None:
        self.assertEqual("/m/.git/kinowo-cache/ratchets-measure", steps.measure_cache_dir("/m/.git", {}))

    def test_a_cache_the_caller_named_stays_and_no_git_dir_keeps_none(self) -> None:
        self.assertIsNone(steps.measure_cache_dir("/m/.git", {"RATCHETS_MEASURE_CACHE": "/elsewhere"}))
        self.assertIsNone(steps.measure_cache_dir("", {}))


class PushSourceTest(unittest.TestCase):
    def test_git_hands_the_ranges_on_stdin_unless_a_dry_run_names_them(self) -> None:
        self.assertEqual(steps.PushSource.GIT_STDIN, steps.push_source([]))
        self.assertEqual(steps.PushSource.GIT_STDIN, steps.push_source(["origin", "git@x:y"]))
        self.assertEqual(steps.PushSource.DRY_RANGE, steps.push_source(["--range", "a..b"]))
        self.assertEqual(steps.PushSource.DRY_WITHOUT_RANGE, steps.push_source(["--fast-only"]))

    def test_the_squash_guard_speaks_for_a_push_to_main_where_agentctl_is_installed(self) -> None:
        self.assertTrue(steps.squash_guarded(True, True))
        self.assertFalse(steps.squash_guarded(True, False))
        self.assertFalse(steps.squash_guarded(False, True))


class NextAfterSelectionTest(unittest.TestCase):
    def test_listing_wins_then_nothing_selected_then_the_run(self) -> None:
        self.assertEqual(steps.Next.LIST_CHECKS, steps.next_after_selection("1", [], False))
        self.assertEqual(steps.Next.NOTHING_TO_RUN, steps.next_after_selection(None, [], False))
        self.assertEqual(steps.Next.RUN_CHECKS, steps.next_after_selection("0", [], True))
        self.assertEqual(steps.Next.RUN_CHECKS, steps.next_after_selection(None, ["sbt"], False))


class BlockedStatusTest(unittest.TestCase):
    def test_a_stall_is_75_any_other_failure_1_and_a_clear_run_0(self) -> None:
        self.assertEqual(0, steps.blocked_status([], []))
        self.assertEqual(1, steps.blocked_status(["a"], []))
        self.assertEqual(75, steps.blocked_status(["a", "b"], ["b"]))


class VerifyExtrasTest(unittest.TestCase):
    def test_readers_add_the_script_tests_and_a_unit_plan_puts_sbt_first_once(self) -> None:
        self.assertEqual(steps.VerifyExtras("1", ["sbt", "x", "scripttests"]), steps.verify_extras(True, ["u"], ["x"]))
        self.assertEqual(steps.VerifyExtras("", ["x"]), steps.verify_extras(False, None, ["x"]))
        self.assertEqual(steps.VerifyExtras("", ["sbt", "x"]), steps.verify_extras(False, ["u"], ["sbt", "x"]))
        self.assertEqual(steps.VerifyExtras("", ["x"]), steps.verify_extras(False, [], ["x"]))

    def test_the_readers_are_asked_only_when_the_script_tests_are_not_run_anyway(self) -> None:
        def holds(checks: List[str], paths: List[str], runner_text: str) -> bool:
            run = Run.__new__(Run)  # only what readers_hold reads: the checks, the paths, the runner's text, its --reads globs
            run.checks, run.paths, run.files = checks, paths, Files.in_memory()
            run.files.write_text("scripts/run-script-tests", runner_text)
            run.reader_globs = lambda runner: ["a"]  # type: ignore[method-assign]
            return run.readers_hold()

        self.assertTrue(holds(["sbt"], ["a"], "has --readers"))
        self.assertFalse(holds(["scripttests"], ["a"], "has --readers"))
        self.assertFalse(holds(["sbt"], [], "has --readers"))
        self.assertFalse(holds(["sbt"], ["a"], "an older runner"))

    def test_the_banner_counts_one_path_for_none(self) -> None:
        self.assertEqual("a b — for 1 changed path(s)", steps.run_banner(["a", "b"], []))
        self.assertEqual("a — for 2 changed path(s)", steps.run_banner(["a"], ["x", "y"]))


if __name__ == "__main__":
    unittest.main()
