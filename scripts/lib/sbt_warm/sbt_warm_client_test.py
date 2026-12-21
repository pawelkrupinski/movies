#!/usr/bin/env python3
"""sbt_warm_client.py: the pure readings of `ps` and of a thread dump.

    python3 scripts/lib/sbt_warm/sbt_warm_client_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from sbt_warm import sbt_warm_client  # noqa: E402

RUNNING_DUMP = '"main" #1 prio=5\n at sbt.Execute.runKeep(x)\n at services.Foo.bar(Foo.scala:1)\n'


class ClientReadingsTest(unittest.TestCase):
    def test_a_zombie_is_no_live_process(self) -> None:
        self.assertTrue(sbt_warm_client.live_states("S\nZ\n"))
        self.assertFalse(sbt_warm_client.live_states("Z\n\n"))
        self.assertFalse(sbt_warm_client.live_states(""))

    def test_a_dump_whose_main_thread_runs_a_command_says_this_one_queued_behind_it(self) -> None:
        said = sbt_warm_client.queued_note(RUNNING_DUMP)
        self.assertTrue(said.startswith("...its main thread is running a command"))
        self.assertIn("services.Foo.bar", said)
        self.assertEqual("", sbt_warm_client.queued_note('"main" #1\n idle\n'))


if __name__ == "__main__":
    unittest.main()
