#!/usr/bin/env python3
"""swift_test_shuffled's read of a case's log, over in-memory Files and a runner that logs through them: a pass is exit 0
with exactly one test executed, an undecodable byte is replaced rather than fatal. The whole tool is
swift_test_shuffled_test.py's, black-box."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))),
                                "scripts", "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from seams.tool_files import Files  # noqa: E402
from tool_process import Captured, Command  # noqa: E402
import swift_test_shuffled as sts  # noqa: E402


class LoggingRunner:
    def __init__(self, files: Files, log_bytes: bytes, code: int) -> None:
        self.files, self.log_bytes, self.code = files, log_bytes, code
        self.commands: List[Command] = []

    def run(self, command: Command) -> int:
        self.commands.append(command)
        if command.log:
            self.files.disk.make_directories(os.path.dirname(command.log))
            self.files.disk.write(command.log, self.log_bytes)
        return self.code

    def capture(self, command: Command) -> Captured:
        raise AssertionError("passes_alone only runs")


class PassesAloneTest(unittest.TestCase):
    def alone(self, log_bytes: bytes, code: int) -> "tuple[bool, str]":
        files = Files.in_memory()
        shuffled = sts.Shuffled(LoggingRunner(files, log_bytes, code), {}, files, "/pkg", "/scratch")
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            return shuffled.passes_alone("T.a"), out.getvalue()

    def test_exit_zero_with_one_test_executed_passes(self) -> None:
        self.assertEqual(self.alone(b"Executed 1 test, with 0 failures\n", 0), (True, ""))

    def test_a_filter_matching_nothing_is_a_failure_even_at_exit_zero(self) -> None:
        passed, out = self.alone(b"Executed 0 tests\n", 0)
        self.assertFalse(passed)
        self.assertIn("expected exactly 1 test to run, saw 0", out)

    def test_an_undecodable_byte_in_the_log_is_replaced(self) -> None:
        passed, out = self.alone(b"\xff boom\n", 1)
        self.assertFalse(passed)
        self.assertIn("� boom", out)


if __name__ == "__main__":
    unittest.main()
