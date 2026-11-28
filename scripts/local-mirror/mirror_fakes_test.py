#!/usr/bin/env python3
# script-test-reads: scripts/local-mirror/mirror_test.py scripts/lib/harness/cli_harness.py
"""The fake mongosh and ssh of mirror_test.py end on a TERM that landed before they began to wait for it, and a case's
tearDown signals only the processes that are still its own.
Run: python3 scripts/local-mirror/mirror_fakes_test.py
"""
from __future__ import annotations

import os
import signal
import subprocess
import unittest
from typing import List

from mirror_test import MirrorCase


class FakeTermTest(MirrorCase):
    def termed_before_it_waits(self, fake: str, args: List[str]) -> int:
        """The exit status of `fake` started with TERM blocked and TERM already sent: the signal is pending before the
        fake can install anything, the window of a TERM landing between its setup and its wait."""
        signal.pthread_sigmask(signal.SIG_BLOCK, {signal.SIGTERM})
        try:
            proc = subprocess.Popen([os.path.join(self.fakes.bin, fake), *args], env=self.env(self.daemon_env()),
                                    stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        finally:
            signal.pthread_sigmask(signal.SIG_UNBLOCK, {signal.SIGTERM})
        self.spawned.append(proc)
        proc.send_signal(signal.SIGTERM)
        try:
            return proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            self.fail(f"the fake {fake} outlived a TERM that landed before its wait")

    def test_the_fake_mongosh_ends_on_a_term_that_landed_before_its_wait(self) -> None:
        self.assertEqual(143, self.termed_before_it_waits("mongosh", ["--file", "tail.js"]))

    def test_the_fake_ssh_ends_on_a_term_that_landed_before_its_wait(self) -> None:
        self.assertEqual(143, self.termed_before_it_waits("ssh", ["-L", f"{self.tunnel_port}:prod:27017"]))


class TearDownTest(MirrorCase):
    def assert_still_running(self, process: "subprocess.Popen[bytes]") -> None:
        """Run after tearDown: a KILL it sent is delivered a moment later, so the process gets a second to show it."""
        try:
            process.wait(timeout=1)
        except subprocess.TimeoutExpired:
            return
        self.fail("tearDown KILLed a recorded pid that is not its own")

    def test_a_recorded_pid_that_is_no_child_of_the_daemon_is_left_alone(self) -> None:
        self.start()
        self.until_tailing()
        stranger = subprocess.Popen(["sleep", "300"], start_new_session=True)  # a pid number reused since, as far as the case knows
        self.addCleanup(stranger.wait)
        self.addCleanup(stranger.kill)
        self.addCleanup(self.assert_still_running, stranger)
        with open(self.path("ssh.pids"), "a") as recorded:
            recorded.write(f"{stranger.pid}\n")


class SurvivorDiagnosticsTest(MirrorCase):
    def test_a_pid_that_outlives_the_wait_is_named_with_its_role_and_command(self) -> None:
        survivor = subprocess.Popen(["sleep", "300"])
        self.addCleanup(survivor.wait)
        self.addCleanup(survivor.kill)
        with self.assertRaises(AssertionError) as raised:
            self.until_gone(survivor.pid, "tailer", bound=0.2)
        message = str(raised.exception)
        self.assertIn(f"tailer pid {survivor.pid} outlived the wait", message)
        self.assertIn("sleep 300", message)


if __name__ == "__main__":
    unittest.main()
