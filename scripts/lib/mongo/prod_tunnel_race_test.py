#!/usr/bin/env python3
"""prod_tunnel.py's `run`, two callers at once, black-box: both start their port scan at ONE slot (the pid each sees is
pinned to 5, as two real pids 800 apart would be), and the first's forward is still coming up when the second picks.
Before THE PORT LOCKS the second picked the same port, opened a second forward on it and ran over whichever answered;
the first closing then took the port away from the second. Now each ends on a port of its own, and the first closing
leaves the second's forward answering. Fake ssh, nc and mongosh on the PATH: no network, no prod."""
from __future__ import annotations

import os
import stat
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from typing import Callable, List

TOOL = os.path.join(os.path.dirname(os.path.abspath(__file__)), "prod_tunnel.py")
PROD = "mongodb://u:p@10.20.0.13:27017/kinowo?authSource=admin"
PINNED_PID = ("import os, runpy, sys; os.getpid = lambda: 5; sys.argv = sys.argv[1:]; "
              "runpy.run_path(sys.argv[0], run_name='__main__')")
DEADLINE = 30.0


class TwoCallersTest(unittest.TestCase):
    def setUp(self) -> None:
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.bin = os.path.join(self.dir.name, "bin")
        os.mkdir(self.bin)
        d = self.dir.name
        # ssh: says it started, holds its forward back until the test releases it, then "listens" (open-<port>) until
        # TERMed, when the port stops answering
        self.stub("ssh", f'while [ "$1" != -L ]; do shift; done; port="${{2%%:*}}"; touch {d}/ssh-$$-$port\n'
                         f'trap \'rm -f {d}/open-$port; exit 0\' TERM\n'
                         f'while [ ! -e {d}/release ]; do sleep 0.05; done\ntouch {d}/open-$port\nsleep 60 & wait')
        self.stub("nc", f'for last; do :; done; [ -e {d}/open-$last ]')
        self.stub("mongosh", "exit 0")
        self.env = {k: v for k, v in os.environ.items() if k != "PROD_TUNNEL_PORT"}
        self.env.update(PATH=self.bin + os.pathsep + os.environ["PATH"], KINOWO_PROD_TUNNEL_URI=PROD,
                        KINOWO_PROD_TUNNEL_LOCKS=os.path.join(d, "locks"))

    def stub(self, name: str, body: str) -> None:
        path = os.path.join(self.bin, name)
        with open(path, "w") as f:
            f.write("#!/bin/sh\n" + body + "\n")
        os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)

    def path(self, name: str) -> str:
        return os.path.join(self.dir.name, name)

    def caller(self, name: str) -> "subprocess.Popen[bytes]":
        """`run` with a command that says the port it got, waits for its turn to end, then asks whether its forward
        still answers (its exit status)."""
        command = (f'echo "$PROD_TUNNEL_PORT" > {self.path("port-" + name)}; '
                   f'while [ ! -e {self.path("done-" + name)} ]; do sleep 0.05; done; nc -z 127.0.0.1 "$PROD_TUNNEL_PORT"')
        child = subprocess.Popen([sys.executable, "-B", "-c", PINNED_PID, TOOL, "run", name, "V", "sh", "-c", command],
                                 env=self.env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        self.addCleanup(lambda: child.poll() is None and child.kill())
        return child

    def until(self, what: str, done: Callable[[], bool]) -> None:
        deadline = time.monotonic() + DEADLINE
        while not done():
            if time.monotonic() > deadline:
                self.fail(f"not within {DEADLINE:g}s: {what}")
            threading.Event().wait(0.05)

    def sshs(self) -> List[str]:
        return [name for name in os.listdir(self.dir.name) if name.startswith("ssh-")]

    def read(self, name: str) -> str:
        with open(self.path(name)) as f:
            return f.read().strip()

    def test_two_callers_of_one_slot_take_different_ports_and_one_closing_leaves_the_other_up(self) -> None:
        first = self.caller("a")
        self.until("the first caller's ssh started", lambda: len(self.sshs()) == 1)
        second = self.caller("b")
        self.until("the second caller's ssh started", lambda: len(self.sshs()) == 2 or second.poll() is not None)
        open(self.path("release"), "w").close()
        self.until("both commands ran", lambda: all(os.path.exists(self.path("port-" + n)) for n in "ab"))
        self.assertNotEqual(self.read("port-a"), self.read("port-b"), "both callers ran over one port's forward")
        open(self.path("done-a"), "w").close()
        self.assertEqual(0, first.wait(timeout=DEADLINE))
        open(self.path("done-b"), "w").close()
        self.assertEqual(0, second.wait(timeout=DEADLINE), "the first caller's close broke the second's forward")


if __name__ == "__main__":
    unittest.main()
