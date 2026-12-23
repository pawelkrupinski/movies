#!/usr/bin/env python3
# script-test-reads: scripts/identity_slice*.py scripts/lib/*.py
"""scripts/identity_slice_cli_run.py's words for a kept JVM start that ended without listening."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_slice_cli_context  # noqa: E402,F401  (puts scripts/lib on the path)
from identity_slice_cli_run import index_args, needs_start, serves_kept, start_failure, went_away  # noqa: E402
from identity_tooling.ci.identity_kept_jvms import Listen  # noqa: E402


class StartFailureTest(unittest.TestCase):
    def test_a_listening_jvm_has_nothing_to_say_and_each_failure_its_own_words(self) -> None:
        self.assertEqual("", start_failure(Listen.LISTENING, 900))
        self.assertEqual("the kept JVM did not start", start_failure(Listen.DIED, 900))
        self.assertEqual("the kept JVM did not listen within 900s: stopped ($KINOWO_IDENTITY_SLICE_START_SECONDS)",
                         start_failure(Listen.TIMED_OUT, 900))


class RequestDecisionsTest(unittest.TestCase):
    def test_the_index_key_comes_first_then_the_results_and_threads_that_are_set(self) -> None:
        self.assertEqual(["--index-key", "k"], index_args("k", "", ""))
        self.assertEqual(["--index-key", "k", "--results", "/r", "--threads", "4"], index_args("k", "/r", "4"))

    def test_only_an_unmirrored_unfaithful_serve_goes_to_the_kept_jvm(self) -> None:
        self.assertTrue(serves_kept("1", "", ""))
        self.assertFalse(serves_kept("0", "", ""))
        self.assertFalse(serves_kept("1", "prod", ""))
        self.assertFalse(serves_kept("1", "", "x"))

    def test_a_kept_jvm_needs_starting_unless_its_socket_is_up_and_its_process_alive_asked_only_then(self) -> None:
        self.assertFalse(needs_start(True, lambda: True))
        self.assertTrue(needs_start(True, lambda: False))

        def not_asked() -> bool:
            raise AssertionError("the process asked although no socket is up")
        self.assertTrue(needs_start(False, not_asked))

    def test_nothing_listening_and_a_vanished_jvm_are_the_two_ways_it_went_away(self) -> None:
        self.assertEqual([True, True, False, False], [went_away(111), went_away(112), went_away(0), went_away(1)])


if __name__ == "__main__":
    unittest.main()
