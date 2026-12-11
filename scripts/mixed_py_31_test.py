#!/usr/bin/env python3
"""The pure decisions that batch 31 of the `mixed` split took out of functions that also did IO: the budget figures of
a TSV's lines, a keep file's class names, the worktrees of `git worktree list --porcelain`, the agent sessions of the
environment lines, the targets of ci-wait's arguments and the recordings identity-measure runs.

    python3 scripts/mixed_py_31_test.py
"""
from __future__ import annotations

import argparse
import importlib.util
import os
import sys
import unittest
from types import ModuleType

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import adopt_ci_budgets  # noqa: E402
import agent_procs_core  # noqa: E402
import agent_procs_watchers  # noqa: E402
import ci_wait  # noqa: E402
import identity_measure_cli_recordings as recordings  # noqa: E402


def load(path: str, name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, os.path.join(HERE, path))
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class AddFiguresTest(unittest.TestCase):
    def test_a_budgets_first_row_names_it_and_every_row_adds_its_actual(self) -> None:
        figures: dict[str, adopt_ci_budgets.Figure] = {}
        adopt_ci_budgets.add_figures(figures, ["a\t5\t10\t1\t20\n", "bad line\n", "a\t7\t99\t1\t99\n", "b\t1\t2\t0\t3\n"])
        self.assertEqual(list(figures), ["a"])
        self.assertEqual((figures["a"].measured, figures["a"].actuals), (10, [5, 7]))


class KeptInTest(unittest.TestCase):
    def test_comments_and_blanks_are_no_name_and_dots_become_slashes(self) -> None:
        aot = load("aot-class-list.py", "aot_class_list")
        self.assertEqual(aot.kept_in(["# c\n", "\n", " a.b.C \n", "d.E\n"]), {"a/b/C", "d/E"})


class WorktreesInTest(unittest.TestCase):
    def test_each_block_is_a_worktree(self) -> None:
        found = agent_procs_core.worktrees_in("worktree /r\nHEAD abc\nbranch refs/heads/main\n\nworktree /w\nHEAD def\ndetached\n")
        self.assertEqual([t.path for t in found], ["/r", "/w"])


class EnvironmentsInTest(unittest.TestCase):
    def test_only_wanted_pids_with_a_numeric_claude_pid(self) -> None:
        lines = ["1 CLAUDE_PID=9 CLAUDE_CODE_SESSION_ID=s", "2 CLAUDE_PID=x", "3 CLAUDE_PID=4", "bad CLAUDE_PID=1"]
        self.assertEqual(agent_procs_watchers.environments_in(lines, {1, 2}),
                         {1: {"CLAUDE_PID": "9", "CLAUDE_CODE_SESSION_ID": "s"}})


class TargetsInTest(unittest.TestCase):
    def test_runs_by_id_then_the_workflows_at_the_resolved_sha(self) -> None:
        args = argparse.Namespace(no_follow=False, or_later=False, until_green=False, run=["7"], workflow=["ci.yml"],
                                  branch="main", any_completed=False)
        targets = ci_wait.targets_of(args, "abc")
        self.assertEqual([(t.run_id, t.workflow, t.sha) for t in targets], [("7", "", ""), (None, "ci.yml", "abc")])


class RecordingJobsTest(unittest.TestCase):
    def test_a_recording_holding_none_of_the_countries_is_left_out(self) -> None:
        self.assertEqual(recordings.recording_jobs("pl,uk", [("1", "pl,de"), ("2", "de"), ("", "pl")]), [("1", "pl")])


if __name__ == "__main__":
    unittest.main()
