#!/usr/bin/env python3
"""The pure decisions of scripts/page_tests_local.py: which rows run, the governed command of a row, its finished line."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import page_tests_local as p  # noqa: E402


class RowsTest(unittest.TestCase):
    def test_all_selects_every_row_and_an_engine_only_its_own(self) -> None:
        self.assertEqual(list(p.ROWS), p.selected_rows("all"))
        self.assertTrue(p.selected_rows("webkit"))
        self.assertEqual({"webkit"}, {row.engine for row in p.selected_rows("webkit")})


class GovernedCommandTest(unittest.TestCase):
    def test_a_row_without_workers_takes_pw_workers_and_the_default_npx(self) -> None:
        row = p.Row("r", "chromium", ("--project", "x"))
        workers, command = p.governed_command(row, {"PW_WORKERS": "5"})
        self.assertEqual("5", workers)
        self.assertEqual(["--cores", "5", "--mem", "2", "--label", "page-tests r", "--", "npx", "playwright", "test",
                          "--project", "x"], command[command.index("--cores"):])

    def test_a_row_s_own_workers_and_the_npx_variable_win(self) -> None:
        row = p.Row("r", "webkit", ("a",), "2")
        workers, command = p.governed_command(row, {"PW_WORKERS": "5", "PAGE_TESTS_NPX": "/x/npx"})
        self.assertEqual("2", workers)
        self.assertIn("/x/npx", command)


class FinishedLineTest(unittest.TestCase):
    def test_the_line_says_ok_or_failed_with_the_seconds(self) -> None:
        self.assertEqual("==> r ok (7s)", p.finished_line("r", 0, 7))
        self.assertEqual("==> r FAILED (7s)", p.finished_line("r", 1, 7))


class RequireOkTest(unittest.TestCase):
    def test_a_nonzero_exit_fails_with_its_code(self) -> None:
        p.require_ok(0)
        with self.assertRaises(p.Failed) as raised:
            p.require_ok(3)
        self.assertEqual((3,), raised.exception.args)


if __name__ == "__main__":
    unittest.main()
