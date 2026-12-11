#!/usr/bin/env python3
"""ios_compile_check.build_outcome and started: how one build's log is judged, and a command that cannot start."""
from __future__ import annotations

import io
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ios_compile_check as check  # noqa: E402

RACE = "/w/Foo.swift:12:5: warning: capture of 'self' with non-Sendable type 'Foo' in a '@Sendable' closure"


class BuildOutcomeTest(unittest.TestCase):
    def test_a_clean_log_passes_and_shows_nothing(self) -> None:
        self.assertEqual(check.Outcome("", [], True), check.build_outcome(0, "Compiling\n", "error:", "/t/log"))

    def test_a_failed_build_shows_only_its_matching_lines_and_names_its_log(self) -> None:
        outcome = check.build_outcome(65, "noise\nFoo.swift:1: error: no such thing\n", "error:", "/t/log")
        self.assertEqual(check.Outcome("Foo.swift:1: error: no such thing\n", ["full log: /t/log"], False), outcome)

    def test_a_concurrency_diagnostic_fails_a_build_that_compiled(self) -> None:
        outcome = check.build_outcome(0, f"{RACE}\n{RACE}\n", "error:", "/t/log")
        self.assertEqual(f"{RACE}\n", outcome.shown)
        self.assertFalse(outcome.passed)
        self.assertTrue(outcome.warnings[0].startswith("1 concurrency diagnostic(s)"))

    def test_a_command_that_cannot_start_exits_127_and_says_why_in_its_output(self) -> None:
        sink = io.BytesIO()
        self.assertEqual(127, check.started(sink, ["/no/such/command"], None))
        self.assertTrue(sink.getvalue().startswith(b"/no/such/command: "))


if __name__ == "__main__":
    unittest.main()
