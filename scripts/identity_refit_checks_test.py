#!/usr/bin/env python3
"""identity_refit_checks.Checks over in-memory files: the snapshots a check regenerates are deleted first (an absent
one is no error) and the spec runs twice over them; the films the whole-corpus read model moved are appended to the
report."""
from __future__ import annotations

import os
import sys
import unittest
from typing import List, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import identity_refit_checks as checks  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402


class CleanTreeRunner:
    """A runner whose every git command succeeds with no output: the diff is quiet, nothing moved."""

    def run(self, command: tool_process.Command) -> int:
        return 0

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(0, "", "")


def checks_over(files: Files, specs: List[Sequence[str]]) -> checks.Checks:
    env: dict[str, str] = {}

    def sbt_run(commands: Sequence[str]) -> int:
        specs.append(commands)
        return 0

    return checks.Checks(CleanTreeRunner(), env, tool_git.Git(CleanTreeRunner(), env, "."), sbt_run, files)


class ChecksFilesTest(unittest.TestCase):
    def test_regenerated_deletes_the_snapshots_present_and_runs_the_spec_twice(self) -> None:
        files = Files.in_memory()
        files.write_text("a.txt", "old")
        specs: List[Sequence[str]] = []
        self.assertEqual(0, checks_over(files, specs).regenerated(["a.txt", "absent.txt"], "the spec"))
        self.assertFalse(files.exists("a.txt"))
        self.assertEqual([["the spec"], ["the spec"]], specs)

    def test_the_moved_films_are_appended_to_the_report(self) -> None:
        files = Files.in_memory()
        files.write_text("report.md", "# report\n")
        step = checks_over(files, []).steps("report.md")[6]
        step()
        self.assertEqual("# report\n\n### Films the whole-corpus read model moved (expected-schedules.txt)\n\nNone.\n",
                         files.read_text("report.md"))

    def test_the_warm_sbt_server_is_stopped_before_it_local_runs_unless_ci_has_none(self) -> None:
        ran: List[List[str]] = []

        class Recording(CleanTreeRunner):
            def run(self, command: tool_process.Command) -> int:
                ran.append(list(command.argv))
                return 3

        def release(env: dict[str, str]) -> int:
            return checks.Checks(Recording(), env, tool_git.Git(CleanTreeRunner(), env, "."), lambda commands: 0,
                                 Files.in_memory()).release_warm_server()

        self.assertEqual((0, []), (release({"CI": "true"}), ran))
        self.assertEqual((3, [["scripts/sbt-warm", "--stop", "--root"]]), (release({}), ran))


if __name__ == "__main__":
    unittest.main()
