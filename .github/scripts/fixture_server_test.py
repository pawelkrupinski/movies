#!/usr/bin/env python3
"""fixture-server.sh, black-box (cli_harness): boot FixtureServerMain in the background, wait for the port it writes and
RELAUNCH it when it exits before writing one -- against a stand-in server that dies on command. The same cases hold the
shell tool and its Python rewrite; worker/src/it/scala/deploy/FixtureServerBootSpec.scala drives the same script from
the JVM. Run: python3 .github/scripts/fixture_server_test.py"""
from __future__ import annotations

import os
import sys
import time
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from harness import cli_harness  # noqa: E402

# A stand-in for `sbt runMain FixtureServerMain <port-file>`: exits non-zero for its first $FAILURES launches, then writes a
# port and stays up like a server would (`exec`, so the recorded pid IS the long-lived process).
SERVER = """n=$(cat "$STATE/launches" 2>/dev/null || echo 0)
n=$((n + 1))
echo $n >"$STATE/launches"
if [ $n -le "$FAILURES" ]; then echo "boom on launch $n"; exit 1; fi
echo 4321 >"$1"
exec sleep 60
"""


class FixtureServerTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path(".github/scripts/fixture_server.py", ".github/scripts/fixture-server.sh")

    def setUp(self) -> None:
        super().setUp()
        self.state = self.path("state")
        self.server = self.fakes.script("fake-server", SERVER, shell="/usr/bin/env bash")
        self.addCleanup(lambda: self.run_tool("stop", self.state))

    def tool_env(self, failures: int, **env: str) -> dict[str, str]:
        return {"STATE": self.state, "FAILURES": str(failures), "FIXTURE_POLL_SECONDS": "0.2", **env}

    def launch(self, failures: int) -> cli_harness.Done:
        return self.run_tool("launch", self.state, self.server, os.path.join(self.state, "port"),
                             env=self.tool_env(failures))

    def pid_alive(self) -> bool:
        with open(os.path.join(self.state, "pid")) as f:
            return cli_harness.alive(int(f.read().strip()))

    def test_a_launch_that_exits_before_writing_its_port_is_started_again(self) -> None:
        self.assertEqual((0, ""), (lambda d: (d.code, d.output))(self.launch(1)))
        started = time.monotonic()
        done = self.run_tool("await", self.state, env=self.tool_env(1))
        self.assertEqual(0, done.code, done.output)
        self.assertIn("relaunching (2 of 3)", done.stdout)
        self.assertIn("fixture server listening on port 4321 (launch 2)", done.stdout)
        self.assertEqual("2", self.read("state/launches").strip())
        self.assertLess(time.monotonic() - started, 30, "the relaunch waited out the ceiling instead of noticing the exit")

    def test_stop_points_at_the_relaunched_server_not_the_dead_first_launch(self) -> None:
        self.launch(1)
        self.assertEqual(0, self.run_tool("await", self.state, env=self.tool_env(1)).code)
        self.assertTrue(self.pid_alive())
        self.assertEqual(0, self.run_tool("stop", self.state).code)
        self.assertTrue(cli_harness.wait_until(lambda: not self.pid_alive()))

    def test_a_server_that_never_starts_fails_after_the_configured_launches_with_every_attempts_log(self) -> None:
        self.launch(99)
        started = time.monotonic()
        done = self.run_tool("await", self.state, env=self.tool_env(99, FIXTURE_BOOT_CEILING_SECONDS="600"))
        self.assertEqual(1, done.code, done.output)
        for expected in ("exited before writing a port on all 3 launches", "boom on launch 1", "boom on launch 3"):
            self.assertIn(expected, done.stdout)
        self.assertEqual("3", self.read("state/launches").strip())
        self.assertLess(time.monotonic() - started, 30, "a dead process should be noticed on the next poll")

    def test_a_server_that_is_alive_but_never_writes_a_port_still_fails_at_the_ceiling(self) -> None:
        hung = self.fakes.script("hung-server", "exec sleep 60", shell="/usr/bin/env bash")
        self.run_tool("launch", self.state, hung, os.path.join(self.state, "port"), env=self.tool_env(0))
        done = self.run_tool("await", self.state, env=self.tool_env(0, FIXTURE_BOOT_CEILING_SECONDS="1"))
        self.assertEqual(1, done.code, done.output)
        self.assertIn("didn't write a port within 1s", done.stdout)
        self.assertNotIn("relaunching", done.stdout)
        self.assertTrue(self.pid_alive())

    def test_the_command_line_is_checked(self) -> None:
        self.assertEqual(2, self.run_tool("launch", self.state).code)
        self.assertEqual(2, self.run_tool("await", self.state).code)
        self.assertEqual(2, self.run_tool("bogus", self.state).code)
        self.assertEqual(0, self.run_tool("stop", self.state).code)

    def test_the_tool_is_executable_as_the_workflows_run_it(self) -> None:
        self.assertTrue(os.access(self.TOOL, os.X_OK))


if __name__ == "__main__":
    unittest.main()
