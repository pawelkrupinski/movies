#!/usr/bin/env python3
"""hotspots.commits_of: `git log --numstat` text into each commit's production sources and their changed lines."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import hotspots  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured  # noqa: E402

SRC = "web/src/main/scala/controllers/A.scala"


class CommitsOfTest(unittest.TestCase):
    def test_lines_added_and_deleted_sum_per_source_and_a_commit_without_production_changes_is_dropped(self) -> None:
        log = f"\x00\n3\t2\t{SRC}\n1\t1\tdocs/x.md\n\x00\n-\t-\t{SRC}\n\x00\n4\t0\t{SRC}\n6\t0\t{SRC}\n"
        self.assertEqual([{SRC: 5}, {SRC: 10}], hotspots.commits_of(log))

    def test_no_log_no_commits(self) -> None:
        self.assertEqual([], hotspots.commits_of(""))


class ScriptedRunner:
    """A Runner whose capture answers with one Captured and remembers the command."""

    def __init__(self, answer: Captured) -> None:
        self.answer, self.seen = answer, []

    def run(self, command):
        raise AssertionError("hotspots only captures")

    def capture(self, command):
        self.seen.append(command)
        return self.answer


class MainTest(unittest.TestCase):
    def test_the_files_table_and_the_git_log_become_the_report(self) -> None:
        files = Files.in_memory()
        files.write_text("files.tsv", f"{SRC}\t10\t20\n\n")
        runner = ScriptedRunner(Captured(0, f"\x00\n3\t2\t{SRC}\n", ""))
        self.assertEqual({SRC: (10, 20)}, hotspots.read_files(files, "files.tsv"))
        self.assertEqual([{SRC: 5}], hotspots.history(runner.capture(hotspots.log_command({}, "30 days ago"))))
        self.assertIn("--since=30 days ago", runner.seen[0].argv)

    def test_a_failed_git_log_is_a_value_error_not_an_empty_history(self) -> None:
        with self.assertRaises(ValueError):
            hotspots.history(Captured(128, "", "not a repository"))

    def test_main_reports_a_missing_files_table_as_exit_2(self) -> None:
        self.assertEqual(2, hotspots.main(["--files", "absent.tsv"], {}, Files.in_memory(),
                                          ScriptedRunner(Captured(0, "", ""))))


if __name__ == "__main__":
    unittest.main()
