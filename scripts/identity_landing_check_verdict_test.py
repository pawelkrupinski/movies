#!/usr/bin/env python3
"""identity_landing_check_verdict.group_outcome: how a spec group's exit text and failing specs read."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import identity_landing_check_sbt as sbt  # noqa: E402
import identity_landing_check_verdict as verdict  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class GroupOutcomeTest(unittest.TestCase):
    def test_exit_0_with_no_failure_passes_and_exit_2_with_none_could_not_run(self) -> None:
        self.assertEqual("passed", verdict.group_outcome("0", []))
        self.assertEqual("could-not-run", verdict.group_outcome("2", []))

    def test_a_named_failure_fails_whatever_the_exit_and_any_other_exit_fails(self) -> None:
        self.assertEqual("failed", verdict.group_outcome("0", ["Spec\ttest\tdetail"]))
        self.assertEqual("failed", verdict.group_outcome("2", ["Spec\ttest\tdetail"]))
        self.assertEqual("failed", verdict.group_outcome("1", []))


class FilesTest(unittest.TestCase):
    """What the verdict reads off the out directory, through in-memory files: a missing file is no lines, a spec group
    without an exit file could not run, an sbt log is read with its colours dropped."""

    def test_a_missing_file_has_no_lines_and_its_last_line_and_why_are_empty(self) -> None:
        files = Files.in_memory()
        self.assertEqual([], verdict.lines(files, "/out/none.txt"))
        self.assertEqual("", verdict.last_line(files, "/out/none.txt"))
        self.assertEqual("", verdict.why_not(files, "/out/none.log", "identity-measure"))

    def test_the_last_word_of_a_tool_is_read_from_its_log(self) -> None:
        files = Files.in_memory()
        files.write_text("/out/measure.log", "noise\nidentity-measure: could not push\nidentity-measure: remote rejected\n")
        self.assertEqual("remote rejected", verdict.why_not(files, "/out/measure.log", "identity-measure")[2:])
        self.assertEqual("remote rejected", verdict.last_line(files, "/out/measure.log")[len("identity-measure: "):])

    def test_a_group_with_no_exit_file_could_not_run_and_one_with_a_failed_log_blocks(self) -> None:
        files = Files.in_memory()
        files.write_text("/out/it/sbt.log", "[info] FooSpec:\n[info] - works *** FAILED ***\n[info]   1 did not equal 2 (FooSpec.scala:9)\n")
        files.write_text("/out/it/exit", "1\n")
        judged = verdict.Verdict("c" * 40, "b" * 40, "/out", files)
        judged.group("unit")
        judged.group("it")
        self.assertEqual(["unit"], judged.unknown)
        self.assertEqual(1, len(judged.blocked))
        self.assertTrue(judged.blocked[0].startswith("FooSpec\tworks\t"))

    def test_an_sbt_log_is_read_with_its_colours_dropped(self) -> None:
        files = Files.in_memory()
        files.write_text("/l.log", "\x1b[32m[success] Total time: 3 s\x1b[0m\n")
        self.assertEqual(0, sbt.verdict(files, "/l.log"))
        files.write_text("/l.log", "[info] cut short\n")
        self.assertEqual(2, sbt.verdict(files, "/l.log"))


if __name__ == "__main__":
    unittest.main()
