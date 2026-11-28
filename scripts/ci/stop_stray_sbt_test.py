#!/usr/bin/env python3
"""scripts/ci/stop-stray-sbt.sh, black-box (cli_harness), against stand-in JVMs: a `java` (a bash run under that name)
left running in the build root and in a module under it, one in another build, a sibling directory sharing the root's
prefix, and a non-JVM in the build root. The same cases hold the shell tool and its Python rewrite.
Run: python3 scripts/ci/stop_stray_sbt_test.py"""
from __future__ import annotations

import os
import subprocess
import sys
import threading
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402

LOOP = "while :; do sleep 1; done"


class StopStraySbtTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/ci/stop_stray_sbt.py", "scripts/ci/stop-stray-sbt.sh")

    def setUp(self) -> None:
        super().setUp()
        for name in ("build/worker", "other", "build-two"):
            os.makedirs(self.path(name))
        self.started: List["subprocess.Popen[bytes]"] = []

    def start(self, where: str, program: str) -> "subprocess.Popen[bytes]":
        """A process whose command line's program is `program` (a bash under that name), in `where`, reaped when it ends."""
        proc = subprocess.Popen([program, "-c", LOOP], executable="/bin/bash", cwd=self.path(where),
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, start_new_session=True)
        threading.Thread(target=proc.wait, daemon=True).start()
        self.started.append(proc)
        self.addCleanup(lambda: proc.kill())
        return proc

    @staticmethod
    def gone(proc: "subprocess.Popen[bytes]") -> bool:
        return proc.poll() is not None

    def test_nothing_running_exits_zero_and_says_nothing(self) -> None:
        done = self.run_tool(self.path("build"))
        self.assertEqual((0, ""), (done.code, done.output))

    def test_it_ends_the_strays_under_the_build_root_and_leaves_every_other_process_alone(self) -> None:
        sbt, forked = self.start("build", "java"), self.start("build/worker", "java")
        elsewhere, sibling, helper = self.start("other", "java"), self.start("build-two", "java"), self.start("build", "sleeper")
        self.assertTrue(cli_harness.wait_until(lambda: all(p.poll() is None for p in self.started)))
        done = self.run_tool(self.path("build"))
        self.assertEqual(0, done.code, done.output)
        self.assertTrue(cli_harness.wait_until(lambda: self.gone(sbt) and self.gone(forked)), "the JVMs are gone")
        self.assertEqual(2, done.stdout.count("::warning::ending a JVM an earlier step left running in this build (pid "))
        self.assertEqual([False, False, False], [self.gone(elsewhere), self.gone(sibling), self.gone(helper)])

    def test_the_build_root_defaults_to_the_current_directory(self) -> None:
        again = self.start("build", "java")
        self.assertTrue(cli_harness.wait_until(lambda: again.poll() is None))
        done = self.run_tool(cwd=self.path("build"))
        self.assertEqual(0, done.code, done.output)
        self.assertTrue(cli_harness.wait_until(lambda: self.gone(again)))


if __name__ == "__main__":
    unittest.main()
