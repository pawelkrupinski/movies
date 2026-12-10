#!/usr/bin/env python3
"""machine.py's starts: a command refused for want of a resource (fork's EAGAIN, a full file table's ENFILE / EMFILE,
ENOMEM) is started again, a few times, and its own status is the answer; any other refusal, or one that never clears,
is 127 at once / after the tries -- what agentctl read as a NONZERO EXIT from the hook's `--plan` under load."""
from __future__ import annotations

import errno
import os
import signal
import subprocess
import sys
import tempfile
import unittest
from typing import Any, List
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from processes import machine  # noqa: E402

REAL_POPEN = subprocess.Popen


def refusing(refusals: List[int]) -> Any:
    """subprocess.Popen raising OSError(errno) for each of `refusals` in turn, then running the command."""
    left = list(refusals)

    def run(*args: Any, **kwargs: Any) -> Any:
        if left:
            raise OSError(left.pop(0), "refused")
        return REAL_POPEN(*args, **kwargs)
    return run


class StartTest(unittest.TestCase):
    def setUp(self) -> None:
        paused = mock.patch.object(machine.time, "sleep")
        self.sleeps = paused.start()
        self.addCleanup(paused.stop)

    def refused(self, refusals: List[int]) -> Any:
        patched = mock.patch.object(machine.subprocess, "Popen", side_effect=refusing(refusals))
        self.addCleanup(patched.stop)
        return patched.start()

    def test_each_transient_refusal_is_started_again(self) -> None:
        for refusal in (errno.EAGAIN, errno.ENFILE, errno.EMFILE, errno.ENOMEM):
            with self.subTest(errno.errorcode[refusal]):
                with mock.patch.object(machine.subprocess, "Popen", side_effect=refusing([refusal, refusal])):
                    self.assertEqual((0, "toplevel\n"), machine.output(["echo", "toplevel"]))
                with mock.patch.object(machine.subprocess, "Popen", side_effect=refusing([refusal])):
                    self.assertEqual(3, machine.status(["sh", "-c", "exit 3"]))
                with mock.patch.object(machine.subprocess, "Popen", side_effect=refusing([refusal])):
                    self.assertEqual((0, "out\n", "err\n"), machine.both(["sh", "-c", "echo out; echo err >&2"]))

    def test_a_refusal_that_never_clears_is_127_after_the_tries(self) -> None:
        run = self.refused([errno.EAGAIN] * 10)
        self.assertEqual((127, ""), machine.output(["true"]))
        self.assertEqual(machine.START_TRIES, run.call_count)
        self.assertEqual(machine.START_TRIES - 1, self.sleeps.call_count)

    def test_any_other_refusal_is_127_at_once(self) -> None:
        run = self.refused([errno.ENOENT])
        self.assertEqual((127, ""), machine.output(["no-such-command"]))
        self.assertEqual(1, run.call_count)
        self.sleeps.assert_not_called()

    def test_a_timeout_is_still_124(self) -> None:
        self.assertEqual(124, machine.status(["sleep", "5"], timeout=0.2))


class LoggedCommandTest(unittest.TestCase):
    def setUp(self) -> None:
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.log = os.path.join(self.directory.name, "log")

    def test_stdout_and_stderr_are_appended_to_the_log_and_the_status_is_the_commands(self) -> None:
        script = "import sys; print('out'); print('err', file=sys.stderr); sys.exit(3)"
        self.assertEqual(3, machine.appended_to([sys.executable, "-c", script], self.log))
        self.assertEqual(0, machine.appended_to([sys.executable, "-c", "print('more')"], self.log))
        with open(self.log) as f:
            self.assertEqual({"out", "err", "more"}, set(f.read().split()))

    def test_it_runs_where_and_with_what_it_is_told_and_is_bounded(self) -> None:
        script = "import os; print(os.path.basename(os.getcwd()), os.environ['SPEC'])"
        env = {**os.environ, "SPEC": "set"}
        self.assertEqual(0, machine.appended_to([sys.executable, "-c", script], self.log, cwd=self.directory.name, env=env))
        with open(self.log) as f:
            self.assertEqual(f"{os.path.basename(self.directory.name)} set\n", f.read())
        self.assertEqual(124, machine.appended_to(["sleep", "5"], self.log, timeout=0.2))

    def test_executable_is_a_file_that_can_be_run(self) -> None:
        tool = os.path.join(self.directory.name, "tool")
        self.assertFalse(machine.is_executable(tool))
        with open(tool, "w") as f:
            f.write("#!/bin/sh\n")
        self.assertFalse(machine.is_executable(tool))
        os.chmod(tool, 0o755)
        self.assertTrue(machine.is_executable(tool))
        self.assertFalse(machine.is_executable(self.directory.name))

    def test_a_file_is_a_regular_file_and_nothing_else(self) -> None:
        tool = os.path.join(self.directory.name, "plain")
        self.assertFalse(machine.is_file(tool))
        with open(tool, "w"):
            pass
        self.assertTrue(machine.is_file(tool))
        self.assertFalse(machine.is_file(self.directory.name))

    def test_the_parent_pid_is_the_parents(self) -> None:
        self.assertEqual(os.getppid(), machine.parent_pid())


class ProcessTableTest(unittest.TestCase):
    def test_a_process_group_is_alive_while_it_has_a_member(self) -> None:
        self.assertTrue(machine.group_alive(os.getpgrp()))
        self.assertFalse(machine.group_alive(2 ** 22 + 12345))

    def test_a_processs_group_is_found_and_a_missing_process_has_none(self) -> None:
        self.assertEqual(os.getpgrp(), machine.group_of(os.getpid()))
        self.assertIsNone(machine.group_of(2 ** 22 + 12345))

    def test_the_environments_hold_this_processs_own_where_proc_exists_and_nothing_elsewhere(self) -> None:
        found = machine.environments()
        if os.path.exists("/proc/self/environ"):
            self.assertIn(b"PATH=", found[os.getpid()])
        else:
            self.assertEqual({}, found)

    def test_a_signal_this_process_gets_is_put_on_the_queue(self) -> None:
        before = signal.getsignal(signal.SIGUSR1)
        self.addCleanup(signal.signal, signal.SIGUSR1, before)
        received = machine.signals_into([signal.SIGUSR1])
        self.assertTrue(received.empty())
        os.kill(os.getpid(), signal.SIGUSR1)
        self.assertEqual(signal.SIGUSR1, received.get(timeout=5))


if __name__ == "__main__":
    unittest.main()
