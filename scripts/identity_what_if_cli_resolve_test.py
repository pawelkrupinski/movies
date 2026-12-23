#!/usr/bin/env python3
"""scripts/identity_what_if_cli_resolve.py's reading of the untracked sources a `--head .` code stamp hashes."""
from __future__ import annotations

import os
import sys
import types
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from identity_what_if_cli_resolve import Resolver, answered, needs_start, start_failure, untracked_names  # noqa: E402
from identity_tooling.ci.identity_kept_jvms import Listen  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class UntrackedNamesTest(unittest.TestCase):
    def test_a_checkout_with_no_untracked_source_names_none(self) -> None:
        self.assertEqual([], untracked_names(""))

    def test_each_listed_line_is_a_name(self) -> None:
        self.assertEqual(["a/B.scala", "c.tsv"], untracked_names("a/B.scala\nc.tsv\n"))
        self.assertEqual(["a/B.scala"], untracked_names("a/B.scala"))


class StartFailureTest(unittest.TestCase):
    def test_a_listening_jvm_has_nothing_to_say_and_each_failure_its_own_words(self) -> None:
        self.assertEqual("", start_failure(Listen.LISTENING))
        self.assertEqual("the kept JVM did not start", start_failure(Listen.DIED))
        self.assertEqual("the kept JVM did not listen in 300 s", start_failure(Listen.TIMED_OUT))


class KeptAnswerTest(unittest.TestCase):
    def test_every_answer_but_no_kept_jvm_settles_the_resolve(self) -> None:
        self.assertEqual([True, True, False], [answered(0), answered(2), answered(3)])
    def test_a_kept_jvm_needs_starting_unless_its_socket_is_up_and_its_pid_kept_and_the_pid_is_asked_only_then(self) -> None:
        self.assertFalse(needs_start(True, lambda: True))
        self.assertTrue(needs_start(True, lambda: False))

        def not_asked() -> bool:
            raise AssertionError("the pid asked although no socket is up")
        self.assertTrue(needs_start(False, not_asked))


class EnsuredTest(unittest.TestCase):
    def test_no_socket_starts_a_jvm_without_asking_ps_about_a_pid(self) -> None:
        class Kept:
            def path(self, key: str, ext: str) -> str:
                return key + ext

            def is_kept(self, pid: str) -> bool:
                raise AssertionError('ps asked although no socket is up')

        resolver = object.__new__(Resolver)
        resolver.ctx, resolver.kept = types.SimpleNamespace(files=Files.in_memory()), Kept()
        resolver.start_kept = lambda tree, key, sock: 7  # type: ignore[method-assign]
        self.assertEqual(7, resolver.ensured('t', 'k', '/no/such.sock'))


if __name__ == "__main__":
    unittest.main()
