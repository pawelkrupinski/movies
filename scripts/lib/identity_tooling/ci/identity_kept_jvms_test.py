#!/usr/bin/env python3
"""identity_kept_jvms.py's pid decisions: what a pid file's text may name, and that a dead or malformed one is no live JVM."""
from __future__ import annotations

import os
import sys
import unittest

LIB = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, LIB)
sys.path.insert(0, os.path.join(LIB, "processes"))
from identity_tooling.ci import identity_kept_jvms as jvms  # noqa: E402


class PidTest(unittest.TestCase):
    def test_a_pid_is_ascii_digits_only(self) -> None:
        self.assertEqual(42, jvms.pid_number("42"))
        for text in ("", "-1", "4 2", "4x", "٤٢"):
            self.assertIsNone(jvms.pid_number(text), text)

    def test_this_process_is_alive_and_malformed_or_huge_pids_are_not(self) -> None:
        self.assertTrue(jvms.alive(str(os.getpid())))
        self.assertFalse(jvms.alive("not-a-pid"))
        self.assertFalse(jvms.alive("9" * 40))


if __name__ == "__main__":
    unittest.main()
