#!/usr/bin/env python3
"""scripts/ratchet_diff_cli.py's `run` over a recording runner and the in-memory disk: the table's command line, no
process started."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ratchet_diff_cli  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ENV = {"A": "b"}


class RatchetDiffRunnerTest(unittest.TestCase):
    def test_a_range_becomes_base_and_head_for_the_table_run_with_the_given_environment(self) -> None:
        runner = tool_process.RecordingRunner()
        self.assertEqual(0, ratchet_diff_cli.run(["a..b", "--tsv"], Files.in_memory(), runner, ENV))
        (table,) = runner.commands
        self.assertEqual(["--base", "a", "--head", "b", "--tsv"], list(table.argv)[2:])
        self.assertEqual(ENV, table.env)

    def test_a_base_alone_has_no_head(self) -> None:
        runner = tool_process.RecordingRunner()
        ratchet_diff_cli.run(["a"], Files.in_memory(), runner, ENV)
        self.assertEqual(["--base", "a"], list(runner.commands[0].argv)[2:])

    def test_measure_from_another_checkout_is_refused_before_any_measure_runs(self) -> None:
        class Other(tool_process.RecordingRunner):
            def ran(self, command: tool_process.Command) -> int:
                return 1
        runner = Other()
        with self.assertRaises(ratchet_diff_cli.Refused):
            ratchet_diff_cli.run(["a", "--measure"], Files.in_memory(), runner, ENV)
        self.assertEqual(1, len(runner.commands))


class HeadFlagsTest(unittest.TestCase):
    def test_a_range_names_its_head_a_bare_base_means_the_working_tree(self) -> None:
        self.assertEqual(["--head", "HEAD"], ratchet_diff_cli.head_flags("..", "HEAD"))
        self.assertEqual([], ratchet_diff_cli.head_flags("..", ""))
        self.assertEqual([], ratchet_diff_cli.head_flags("", ""))


if __name__ == "__main__":
    unittest.main()
