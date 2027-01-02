#!/usr/bin/env python3
"""scripts/run-script-tests, black-box: a --changed run does not run a test again that already passed on the same
inputs (its tool, what it names) -- a changed input runs it again, a failure is never remembered, and a full run reads
no record.
Run: python3 scripts/run_script_tests_passed_test.py"""
from __future__ import annotations

import sys
import unittest

from run_script_tests_fixture import ScriptTestsCase
from harness import cli_harness


class PassedTest(ScriptTestsCase):
    def setUp(self) -> None:
        super().setUp()
        self.append("scripts/a.sh", "# changed")

    def changed(self) -> cli_harness.Done:
        return self.runner("--changed", self.base)

    def test_a_test_that_passed_on_these_inputs_is_not_run_again(self) -> None:
        first = self.changed()
        self.assertEqual((0, 1), (first.code, self.rows(first, "PASS", "scripts/a-test.sh")), first.output)
        again = self.changed()
        self.assertEqual((0, 0), (again.code, self.rows(again, "PASS", "")), again.output)
        self.assertIn("all 1 selected test(s) already passed on these inputs", again.stdout)

    def test_a_changed_input_runs_it_again(self) -> None:
        self.changed()
        self.append("scripts/a.sh", "# changed again")
        again = self.changed()
        self.assertEqual(1, self.rows(again, "PASS", "scripts/a-test.sh"), again.output)

    def test_a_failure_is_not_remembered(self) -> None:
        self.append("scripts/c-test.sh", "# changed")
        for _ in range(2):
            done = self.changed()
            self.assertEqual((1, 1), (done.code, self.rows(done, "FAIL", "scripts/c-test.sh")), done.output)
        self.assertEqual(0, self.rows(done, "PASS", "scripts/a-test.sh"), done.output)

    def test_a_full_run_and_the_switch_off_run_everything(self) -> None:
        self.changed()
        full = self.runner("scripts/a-test.sh")
        self.assertEqual(1, self.rows(full, "PASS", "scripts/a-test.sh"), full.output)
        off = self.runner("--changed", self.base, env={"RUN_SCRIPT_TESTS_PASS_CACHE": "0"})
        self.assertEqual(1, self.rows(off, "PASS", "scripts/a-test.sh"), off.output)

    def test_ci_remembers_nothing(self) -> None:
        for _ in range(2):
            done = self.runner("--changed", self.base, env={"GITHUB_ACTIONS": "true"})
            self.assertEqual(1, self.rows(done, "PASS", "scripts/a-test.sh"), done.output)


if __name__ == "__main__":
    sys.exit(not unittest.main(exit=False).result.wasSuccessful())
