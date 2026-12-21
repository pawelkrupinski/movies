#!/usr/bin/env python3
"""identity_slice_cli.py's `ended` (the exit status each way the flow can end gives) and the context's end-the-tool helpers."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, HERE)
import identity_slice_cli as slice_cli  # noqa: E402
from cli import tool_cli  # noqa: E402
from identity_slice_cli_context import Exit, exit_unless, missing_ref_line, required  # noqa: E402
from identity_slice_cli_options import Usage  # noqa: E402


class EndedTest(unittest.TestCase):
    def ended(self, e: BaseException) -> tuple[int, str]:
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            return slice_cli.ended(e), err.getvalue()

    def test_an_exit_gives_its_own_code_and_says_nothing(self) -> None:
        self.assertEqual((3, ""), self.ended(Exit(3)))

    def test_a_usage_error_is_said_and_gives_2(self) -> None:
        code, said = self.ended(Usage("bad option"))
        self.assertEqual(2, code)
        self.assertIn("bad option", said)

    def test_a_signal_gives_128_plus_its_number(self) -> None:
        self.assertEqual((143, ""), self.ended(tool_cli.Interrupted(15)))

    def test_an_unexpected_failure_is_said_and_gives_1(self) -> None:
        try:
            raise ValueError("boom")
        except ValueError as e:
            code, said = self.ended(e)
        self.assertEqual(1, code)
        self.assertIn("HARNESS ERROR", said)


class RequiredTest(unittest.TestCase):
    def test_a_step_done_ends_nothing(self) -> None:
        exit_unless(True, 4)
        required(True, "unused", 4)

    def test_a_step_not_done_ends_the_tool_with_its_code(self) -> None:
        with self.assertRaises(Exit) as ended:
            exit_unless(False, 4)
        self.assertEqual(4, ended.exception.code)

    def test_a_required_step_not_done_says_its_line_first(self) -> None:
        err = io.StringIO()
        with contextlib.redirect_stderr(err), self.assertRaises(Exit) as ended:
            required(False, "no capture", 2)
        self.assertEqual((2, True), (ended.exception.code, "no capture" in err.getvalue()))

    def test_a_missing_ref_names_a_shallow_clone_with_its_fix(self) -> None:
        self.assertEqual("no commit abc", missing_ref_line("abc", False))
        self.assertIn("git fetch --unshallow", missing_ref_line("abc", True))


if __name__ == "__main__":
    unittest.main()
