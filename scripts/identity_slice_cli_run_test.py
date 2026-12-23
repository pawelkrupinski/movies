#!/usr/bin/env python3
# script-test-reads: scripts/identity_slice*.py scripts/lib/*.py
"""scripts/identity_slice_cli_run.py's words for a kept JVM start that ended without listening."""
from __future__ import annotations

import os
import sys
import types
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_slice_cli_context  # noqa: E402,F401  (puts scripts/lib on the path)
import identity_slice_cli_run  # noqa: E402
from identity_slice_cli_run import Slicer, index_args, serves_kept, start_failure, went_away  # noqa: E402
from seams.tool_files import Files  # noqa: E402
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


    def test_nothing_listening_and_a_vanished_jvm_are_the_two_ways_it_went_away(self) -> None:
        self.assertEqual([True, True, False, False], [went_away(111), went_away(112), went_away(0), went_away(1)])



class EnsuredTest(unittest.TestCase):
    def test_no_socket_starts_a_jvm_without_reading_its_pid_or_signalling_it(self) -> None:
        def never(pid: str) -> bool:
            raise AssertionError("the process asked although no socket is up")

        kept = types.SimpleNamespace(path=lambda key, ext: key + ext)
        slicer = object.__new__(Slicer)
        slicer.ctx, slicer.kept = types.SimpleNamespace(files=Files.in_memory()), kept
        slicer.start = lambda tree, ref, key, sock: True  # type: ignore[method-assign]
        original, identity_slice_cli_run.alive = identity_slice_cli_run.alive, never
        try:
            self.assertTrue(slicer.ensured("t", "r", "k", "/no/such.sock"))
        finally:
            identity_slice_cli_run.alive = original

if __name__ == "__main__":
    unittest.main()
