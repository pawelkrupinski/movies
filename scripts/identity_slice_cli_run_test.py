#!/usr/bin/env python3
# script-test-reads: scripts/identity_slice*.py scripts/lib/*.py
"""scripts/identity_slice_cli_run.py's words for a kept JVM start that ended without listening."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_slice_cli_context  # noqa: E402,F401  (puts scripts/lib on the path)
from identity_slice_cli_run import start_failure  # noqa: E402
from identity_tooling.ci.identity_kept_jvms import Listen  # noqa: E402


class StartFailureTest(unittest.TestCase):
    def test_a_listening_jvm_has_nothing_to_say_and_each_failure_its_own_words(self) -> None:
        self.assertEqual("", start_failure(Listen.LISTENING, 900))
        self.assertEqual("the kept JVM did not start", start_failure(Listen.DIED, 900))
        self.assertEqual("the kept JVM did not listen within 900s: stopped ($KINOWO_IDENTITY_SLICE_START_SECONDS)",
                         start_failure(Listen.TIMED_OUT, 900))


if __name__ == "__main__":
    unittest.main()
