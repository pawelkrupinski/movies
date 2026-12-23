#!/usr/bin/env python3
"""scripts/identity_what_if_cli_resolve.py's reading of the untracked sources a `--head .` code stamp hashes."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from identity_what_if_cli_resolve import start_failure, untracked_names  # noqa: E402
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


if __name__ == "__main__":
    unittest.main()
