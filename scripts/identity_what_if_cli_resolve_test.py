#!/usr/bin/env python3
"""scripts/identity_what_if_cli_resolve.py's reading of the untracked sources a `--head .` code stamp hashes."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from identity_what_if_cli_resolve import answered, needs_start, start_failure, untracked_names  # noqa: E402
from identity_tooling.ci.identity_kept_jvms import Listen  # noqa: E402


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

    def test_a_kept_jvm_needs_starting_unless_its_socket_is_up_and_its_pid_kept(self) -> None:
        self.assertFalse(needs_start(True, True))
        self.assertTrue(needs_start(False, True))
        self.assertTrue(needs_start(True, False))


if __name__ == "__main__":
    unittest.main()
