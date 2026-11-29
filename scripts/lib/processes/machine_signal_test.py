#!/usr/bin/env python3
"""machine.py's waits under a signal: a handler that raises (identity_tools.py's SystemExit on TERM) interrupts a
command's wait, and the exception must reach the caller. Popen's own cleanup wait blocks for ever when the signal
landed between `_waitpid_lock.acquire(False)` and its `try`, which left the lock held: 2026-11-29,
identity_slice_cli_modes_test's TERM then left a download's directory and kernel lock behind on ci-runner."""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import threading
import unittest
from typing import Any, List
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from processes import machine  # noqa: E402

REAL_POPEN = subprocess.Popen
BOUND = float(os.environ.get("SPEC_WAIT_BOUND", "120"))


class InterruptedInTheWindow(REAL_POPEN):  # type: ignore[type-arg,misc]
    """A Popen whose wait is interrupted as the signal did: its wait lock taken and never released, then the raise."""

    def communicate(self, *args: Any, **kwargs: Any) -> Any:
        self._waitpid_lock.acquire(False)
        raise SystemExit(143)


def interrupted(call: Any) -> List[Any]:
    """What `call` ended with, in a thread of its own so that a wait that never ends is told from one that did."""
    ended: List[Any] = []
    done = threading.Event()

    def target() -> None:
        try:
            call()
        except SystemExit as stop:
            ended.append(stop.code)
        finally:
            done.set()
    threading.Thread(target=target, daemon=True).start()
    if not done.wait(BOUND):
        ended.append("blocked")
    return ended


class SignalTest(unittest.TestCase):
    def test_an_interrupted_wait_reaches_the_caller_whichever_helper_ran_the_command(self) -> None:
        for helper in (machine.errors, machine.both, machine.output, machine.status):
            with self.subTest(helper.__name__):
                with mock.patch.object(machine.subprocess, "Popen", InterruptedInTheWindow):
                    self.assertEqual([143], interrupted(lambda: helper(["sleep", "30"])))

    def test_the_command_of_an_interrupted_wait_is_ended(self) -> None:
        started: List[Any] = []

        class Recording(InterruptedInTheWindow):
            def __init__(self, *args: Any, **kwargs: Any) -> None:
                super().__init__(*args, **kwargs)
                started.append(self)
        with mock.patch.object(machine.subprocess, "Popen", Recording):
            interrupted(lambda: machine.errors(["sleep", "30"]))
        self.assertEqual(signal.SIGKILL, os.waitstatus_to_exitcode(os.waitpid(started[0].pid, 0)[1]) * -1)


if __name__ == "__main__":
    unittest.main()
