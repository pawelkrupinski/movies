#!/usr/bin/env python3
"""The pure decisions of the tools' e2e harness (scripts/e2e/e2e_world.py), split out of the world that also ran
processes: the step bound, the mutation read from the environment, the mutated text, the file mode and git's file
list. Run: python3 scripts/e2e/e2e_world_test.py"""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.realpath(__file__))
sys.path.insert(0, HERE)
import e2e_world  # noqa: E402
from harness import cli_harness  # noqa: E402


class StepBoundTest(unittest.TestCase):
    def test_the_bound_is_240_seconds_unless_the_environment_says_otherwise(self) -> None:
        self.assertEqual(240.0, e2e_world.step_bound({}))
        self.assertEqual(5.0, e2e_world.step_bound({"TOOLS_E2E_STEP_BOUND": "5"}))


class MutationTest(unittest.TestCase):
    CHANGE = {"file": "scripts/x.py", "old": "a", "new": "b"}

    def test_no_mutation_is_none(self) -> None:
        self.assertIsNone(e2e_world.mutation_of({}))

    def test_a_mutation_is_the_json_of_the_environment(self) -> None:
        self.assertEqual(self.CHANGE, e2e_world.mutation_of({"E2E_MUTATION": '{"file": "scripts/x.py", "old": "a", "new": "b"}'}))

    def test_a_text_matching_once_is_replaced(self) -> None:
        self.assertEqual("xbx", e2e_world.mutated_text(self.CHANGE, "xax"))

    def test_a_text_matching_twice_or_never_is_stale(self) -> None:
        for text in ("aa", "z"):
            with self.assertRaisesRegex(e2e_world.StepFailed, "is stale"):
                e2e_world.mutated_text(self.CHANGE, text)


class FilesTest(unittest.TestCase):
    def test_an_executable_file_is_0755_and_any_other_0644(self) -> None:
        self.assertEqual((0o755, 0o644), (e2e_world.mode_for(True), e2e_world.mode_for(False)))

    def test_gits_nul_separated_list_is_sorted_and_deduplicated(self) -> None:
        done = cli_harness.Done(0, "b\0a\0b\0", "")
        self.assertEqual(["a", "b"], e2e_world.tracked_and_new(done, "/src"))

    def test_pyrights_transient_copy_of_an_extensionless_tool_is_no_file_of_the_tree(self) -> None:
        done = cli_harness.Done(0, "scripts/claude-hooks/owner-decisions\0scripts/claude-hooks/owner-decisions.extensionless.py\0", "")
        self.assertEqual(["scripts/claude-hooks/owner-decisions"], e2e_world.tracked_and_new(done, "/src"))

    def test_a_failed_listing_is_a_failed_step(self) -> None:
        with self.assertRaisesRegex(e2e_world.StepFailed, "git ls-files in /src"):
            e2e_world.tracked_and_new(cli_harness.Done(128, "", "fatal"), "/src")


if __name__ == "__main__":
    unittest.main()
