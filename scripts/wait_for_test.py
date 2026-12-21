#!/usr/bin/env python3
"""scripts/wait-for, black-box (cli_harness): a line matching appears (in a file that may not exist yet) -> printed, exit 0;
the writer ends with none -> exit 1 with its tail; nothing by the deadline -> exit 2; a usage error -> exit 2. The same
cases hold the shell tool and its Python rewrite. Run: python3 scripts/wait_for_test.py"""
from __future__ import annotations

import os
import subprocess
import sys
import threading
import unittest
from typing import Optional

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402


class WaitForTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/wait_for.py", "scripts/wait-for")

    def later(self, script: str) -> "subprocess.Popen[bytes]":
        """A writer: `script` (a shell body, run in the scratch directory) in the background."""
        proc = subprocess.Popen(["sh", "-c", script], cwd=self.work, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        threading.Thread(target=proc.wait, daemon=True).start()   # reaped when it ends: a zombie still answers kill -0
        return proc

    def wait(self, *args: str, timeout: str = "10") -> cli_harness.Done:
        return self.run_tool(*args, "--poll", "0.1", "--timeout", timeout)

    def test_a_line_that_appears_later_is_printed_once_it_matches(self) -> None:
        self.later("(sleep 0.3; echo compiling; echo 'exit=0 done') > late.log")
        done = self.wait(self.path("late.log"), "^exit=")
        self.assertEqual((0, "exit=0 done\n"), (done.code, done.stdout))

    def test_a_file_that_does_not_exist_yet_is_waited_for_then_matched(self) -> None:
        self.later("sleep 0.3; echo 'LANDABLE (local)' > missing.log")
        done = self.wait(self.path("missing.log"), "LANDABLE")
        self.assertEqual((0, "LANDABLE (local)\n"), (done.code, done.stdout))

    def test_its_writer_ending_with_no_match_is_exit_1_with_the_files_tail(self) -> None:
        self.write("dead.log", "[error] compile failed\n")
        writer = self.later("sleep 0.2")
        done = self.wait(self.path("dead.log"), "^exit=", "--pid", str(writer.pid))
        self.assertEqual(1, done.code)
        self.assertIn(f"wait-for: process {writer.pid} ended with no line matching /^exit=/ in", done.stderr)
        self.assertIn("compile failed", done.stderr)

    def test_nothing_by_the_deadline_is_exit_2_said(self) -> None:
        self.write("never.log", "")
        done = self.wait(self.path("never.log"), "x", timeout="0")
        self.assertEqual(2, done.code)
        self.assertIn("after 0s", done.stderr)

    def test_no_file_is_a_usage_error(self) -> None:
        done = self.run_tool()
        self.assertEqual(2, done.code)
        self.assertIn("a file is required", done.stderr)

    def test_contains_is_a_literal_text_and_the_timeout_takes_a_unit(self) -> None:
        self.later("sleep 0.3; echo '[x] DONE (a+b)' > literal.log")
        done = self.run_tool(self.path("literal.log"), "--contains", "[x] DONE (a+b)", "--poll", "0.1", "--timeout", "1m")
        self.assertEqual((0, "[x] DONE (a+b)\n"), (done.code, done.stdout))

    def test_no_pattern_means_any_content_its_first_line_printed(self) -> None:
        self.later("sleep 0.3; printf 'first\\nsecond\\n' > any.log")
        done = self.wait(self.path("any.log"))
        self.assertEqual((0, "first\n"), (done.code, done.stdout))

    def test_an_empty_file_is_no_content(self) -> None:
        self.write("empty.log", "")
        done = self.wait(self.path("empty.log"), timeout="0")
        self.assertEqual(2, done.code)
        self.assertIn("no content in", done.stderr)

    def test_a_pattern_and_contains_together_a_unit_it_does_not_know_and_a_missing_value_are_usage_errors(self) -> None:
        self.write("never.log", "")
        log = self.path("never.log")
        self.assertEqual(2, self.run_tool(log, "x", "--contains", "y").code)
        self.assertEqual(2, self.run_tool(log, "x", "--timeout", "2d").code)
        missing = self.run_tool(log, "x", "--timeout")
        self.assertEqual(2, missing.code)
        self.assertIn("--timeout needs a value", missing.stderr)
        self.assertEqual(2, self.run_tool(log, "x", "--poll", "").code)
        self.assertEqual(2, self.run_tool(log, "x", "--pid", "abc").code)
        self.assertEqual(2, self.run_tool(log, "x", "--bogus").code)

    def test_help_prints_the_header(self) -> None:
        done = self.run_tool("--help")
        self.assertEqual(0, done.code)
        self.assertIn("scripts/wait-for <file> --contains <text> [--timeout DURATION]", done.stdout)
        self.assertIn("Prints the first matching line", done.stdout)


class WaitDecisionTest(unittest.TestCase):
    def test_a_line_is_looked_for_only_with_contains_or_a_pattern(self) -> None:
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        import wait_for
        self.assertFalse(wait_for.Wait("f").matches_text)
        self.assertTrue(wait_for.Wait("f", pattern="x").matches_text)
        self.assertTrue(wait_for.Wait("f", fixed="x").matches_text)


if __name__ == "__main__":
    unittest.main()
