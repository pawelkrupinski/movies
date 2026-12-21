#!/usr/bin/env python3
"""The pure helpers of identity_drift_check.py: what its report keeps, how it reads the divergence count, which rows a
seed's base stores and what the explorer says."""
from __future__ import annotations

import contextlib
import datetime
import io
import os
import sys
import unittest
from typing import List
from unittest import mock

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import identity_drift_check as check  # noqa: E402
import tool_process  # noqa: E402
from cli import tool_actions  # noqa: E402
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402

LOG = "noise\n## de: 5 divergence(s), 2 allow-listed\n  3 listing(s)\n      row\n## de flips: 4, 1 known\nbuild noise\n"


class DriftCheckPureTest(unittest.TestCase):
    def test_the_report_keeps_the_verdict_lines_and_counts_and_rows_only(self) -> None:
        self.assertEqual(["## de: 5 divergence(s), 2 allow-listed", "  3 listing(s)", "      row", "## de flips: 4, 1 known"],
                         check.reported_lines(LOG))

    def test_the_report_before_the_flips_stops_at_the_flips_line_and_keeps_all_without_one(self) -> None:
        report = check.reported_lines(LOG)
        self.assertEqual(report[:3], check.before_flips(report))
        self.assertEqual(report[:3], check.before_flips(report[:3]))

    def test_open_divergences_are_found_less_allowed(self) -> None:
        self.assertEqual(3, check.open_divergences("## de: 5 divergence(s), 2 allow-listed, x"))

    def test_a_seeds_rows_keep_the_header_and_its_own_column_value(self) -> None:
        text = "h\ta\n1\tx\n2\ty\n1\tz\n"
        self.assertEqual("h\ta\n1\tx\n1\tz\n", check.seed_rows(text, 0, "1"))
        self.assertEqual("h\ta\n2\ty\n", check.seed_rows(text, 0, "2"))

    def test_a_stored_replay_holds_sbt_log_and_the_countrys_tsvs_sorted(self) -> None:
        self.assertEqual(["sbt.log", "drift-de.tsv", "flips-de.tsv"],
                         check.replay_tsvs(["flips-de.tsv", "flips-pl.tsv", "drift-de.tsv", "x.txt"], "de"))

    def test_the_explorer_names_each_flip_after_its_header(self) -> None:
        out = "film\tvenue\tx\tseed\nA\tV\t-\t7\n"
        self.assertEqual(["      explored: A | V [seed 7] -- not in the backlog"], check.explored_lines(out))
        self.assertEqual([], check.explored_lines("film\tvenue\n"))


class ScriptedRunner:
    """Answers every capture with an explorer that found nothing; keeps the commands."""

    def __init__(self) -> None:
        self.argvs: List[List[str]] = []

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        self.argvs.append(list(command.argv))
        return tool_process.Captured(0, "film\tvenue\tx\tseed\n", "")

    def run(self, command: tool_process.Command) -> int:
        return 0


class DriftCheckClockTest(unittest.TestCase):
    def test_the_explorer_is_dated_by_the_injected_clock(self) -> None:
        files, runner = Files.in_memory(), ScriptedRunner()
        drift = check.Check("pl", "/out", "/repo", {}, runner, mock.Mock(), tool_actions.Actions({}, io.StringIO(), files), files,
                            ManualClock(wall=datetime.datetime(2026, 12, 13, 23, 59, tzinfo=datetime.timezone.utc).timestamp()))
        drift.seed_said = "1"
        with contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(0, drift.explore())
        explorer = runner.argvs[0]
        self.assertEqual("2026-12-13", explorer[explorer.index("--date") + 1])


class DriftBasePlansTest(unittest.TestCase):
    def setUp(self) -> None:
        import identity_drift_check_base as base
        import identity_drift_check_store as store
        self.base = base
        self.store = store

    def test_history_depth_and_step_limit_default_when_unset(self) -> None:
        self.assertEqual(60, self.base.history_depth({}))
        self.assertEqual(7, self.base.history_depth({"DRIFT_BASE_DEPTH": "7"}))
        self.assertEqual(3, self.base.step_limit({}))
        self.assertEqual(1, self.base.step_limit({"DRIFT_BASE_STEPS": "1"}))

    def test_stepping_ends_when_the_base_compiled_or_the_steps_are_used(self) -> None:
        self.assertTrue(self.base.stepping_ends(True, 0, 3))
        self.assertTrue(self.base.stepping_ends(False, 3, 3))
        self.assertFalse(self.base.stepping_ends(False, 2, 3))

    def test_a_merge_base_names_no_base_when_empty_or_the_head(self) -> None:
        self.assertTrue(self.base.no_base("", "h"))
        self.assertTrue(self.base.no_base("h", "h"))
        self.assertFalse(self.base.no_base("b", "h"))
        self.assertTrue(self.base.off_main({"GITHUB_REF": "refs/pull/1/merge"}))
        self.assertFalse(self.base.off_main({"GITHUB_REF": "refs/heads/main"}))

    def test_no_base_says_what_the_fetch_said_else_that_the_head_has_no_parent(self) -> None:
        self.assertIn("no parent in the fetched history", self.base.no_parent_said("pl", ""))
        self.assertIn("fetch failed", self.base.no_parent_said("pl", "fetch failed"))

    def test_the_replay_lines_are_the_listed_inputs_and_the_temp_directory_defaults(self) -> None:
        listed = "100644 blob a1\tbuild.sbt\n\n100644 blob b2\tweb/README.md\n"
        self.assertTrue(all(line.endswith("build.sbt") for line in self.store.replay_lines(listed)))
        self.assertEqual("/tmp", self.store.temp_directory({}))
        self.assertEqual("/r", self.store.temp_directory({"RUNNER_TEMP": "/r"}))


class StartRefusalTest(unittest.TestCase):
    def test_no_seed_or_no_corpus_refuses_with_its_reason_else_nothing(self) -> None:
        self.assertIn("no seed to replay", check.start_refusal([], True, "pl", "fx"))
        self.assertIn("no recorded corpus in fx/corpus", check.start_refusal(["1"], False, "pl", "fx"))
        self.assertEqual("", check.start_refusal(["1"], True, "pl", "fx"))

    def test_the_explorers_verdict_counts_its_output_less_the_header(self) -> None:
        self.assertIn("2 flip(s) no backlog row names, on seed(s) 1 2", check.explorer_said("pl", "h\na\nb\n", "1 2"))


if __name__ == "__main__":
    unittest.main()
