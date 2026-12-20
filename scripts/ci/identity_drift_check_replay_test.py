#!/usr/bin/env python3
"""SubprocessProcesses (identity_drift_check_replay.py): a real child, its output into the log file (both streams) or
inherited, started in the directory it is given with exactly the environment it is given."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import identity_drift_check_replay as replay  # noqa: E402
from seams.tool_files import Files  # noqa: E402

PROGRAM = "import os, sys; print(os.getcwd()); print(os.environ['PROBE']); print('err', file=sys.stderr)"


class SubprocessProcessesTest(unittest.TestCase):
    def test_a_logged_child_writes_both_streams_to_the_log_in_its_directory_with_its_environment(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            log = os.path.join(root, "out", "sbt.log")
            handle = replay.SubprocessProcesses(Files.here()).start(
                [sys.executable, "-I", "-B", "-c", PROGRAM], {"PROBE": "value"}, root, log)
            self.assertEqual(0, handle.wait())
            with open(log, encoding="utf-8") as f:
                lines = f.read().splitlines()
            self.assertEqual({"err", "value", os.path.realpath(root)}, {os.path.realpath(x) if x == root else x for x in lines})

    def test_an_unlogged_child_runs_and_reports_its_status(self) -> None:
        with tempfile.TemporaryDirectory() as root:
            handle = replay.SubprocessProcesses(Files.here()).start(
                [sys.executable, "-I", "-B", "-c", "raise SystemExit(3)"], {}, root, None)
            self.assertEqual(3, handle.wait())
            self.assertIsNotNone(handle.poll())


if __name__ == "__main__":
    unittest.main()
