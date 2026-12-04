#!/usr/bin/env python3
"""mutant_verdict: only a failed run kills a mutant and only a fully-run pass lets it survive; a broken run is no verdict."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from harness import mutant_verdict  # noqa: E402

PASSED = "..\n----\nRan 2 tests in 1s\n\nOK\n"
SKIPPED = "s.\n----\nRan 2 tests in 1s\n\nOK (skipped=1)\n"
FAILED = "F\n----\nRan 2 tests in 1s\n\nFAILED (failures=1)\n"


class MutantVerdictTest(unittest.TestCase):
    def test_a_failed_run_kills_and_a_full_pass_survives(self) -> None:
        self.assertFalse(mutant_verdict.survived("m", 1, FAILED))
        self.assertTrue(mutant_verdict.survived("m", 0, PASSED))

    def test_a_pass_with_a_skipped_test_is_no_verdict_not_a_survivor(self) -> None:
        with self.assertRaisesRegex(mutant_verdict.UnjudgedMutant, "skipped"):
            mutant_verdict.survived("js clock not read", 0, SKIPPED)

    def test_a_skip_the_caller_expected_is_a_survivor_as_before(self) -> None:
        self.assertTrue(mutant_verdict.survived("m", 0, SKIPPED, skips_allowed=True))

    def test_a_run_killed_by_a_signal_or_with_no_summary_is_no_verdict_not_a_kill(self) -> None:
        with self.assertRaisesRegex(mutant_verdict.UnjudgedMutant, "signal 9"):
            mutant_verdict.survived("m", -9, "")
        with self.assertRaisesRegex(mutant_verdict.UnjudgedMutant, "no unittest summary"):
            mutant_verdict.survived("m", 1, "Traceback: out of memory\n")


if __name__ == "__main__":
    unittest.main()
