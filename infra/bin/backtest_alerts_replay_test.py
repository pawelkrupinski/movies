#!/usr/bin/env python3
"""infra/bin/backtest-alerts-replay's decisions over values: the scope a revision's tool takes, the verdict of an exit
status and the host's command -- no ssh, no git (backtest-alerts-replay-test.sh runs the whole tool against a stub).

    python3 infra/bin/backtest_alerts_replay_test.py
"""
import importlib.machinery
import importlib.util
import os
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
_LOADER = importlib.machinery.SourceFileLoader("backtest_alerts_replay", os.path.join(HERE, "backtest-alerts-replay"))
_SPEC = importlib.util.spec_from_loader(_LOADER.name, _LOADER)
assert _SPEC is not None  # a SourceFileLoader always yields a spec
replay = importlib.util.module_from_spec(_SPEC)
_LOADER.exec_module(replay)

LOG = "  - IdentityFilmListingsLost should not fire\n  - MemoryAvailableLow (fired)\n"


class ScopedTest(unittest.TestCase):
    def test_a_scope_without_from_log_is_left_as_it_is(self) -> None:
        self.assertEqual(["--alert", "A"], replay.scoped(["--alert", "A"], True, "red-run.log", lambda: LOG))

    def test_a_tool_that_reads_from_log_gets_it_pointing_at_the_log(self) -> None:
        self.assertEqual(["--group", "g", "--from-log", "red-run.log"],
                         replay.scoped(["--from-log", "x", "--group", "g"], True, "red-run.log", lambda: LOG))

    def test_a_tool_that_predates_from_log_gets_the_logs_alerts_by_name(self) -> None:
        self.assertEqual(["--group", "g", "--alert", "IdentityFilmListingsLost", "--alert", "MemoryAvailableLow"],
                         replay.scoped(["--from-log", "x", "--group", "g"], False, "red-run.log", lambda: LOG))


class LogReadTest(unittest.TestCase):
    def test_the_log_is_read_only_when_the_alerts_are_taken_from_it(self) -> None:
        reads: list = []

        def read() -> str:
            reads.append(1)
            return LOG

        replay.scoped(["--from-log", "x"], True, "red-run.log", read)
        self.assertEqual(0, len(reads))
        replay.scoped(["--from-log", "x"], False, "red-run.log", read)
        self.assertEqual(1, len(reads))


class VerdictTest(unittest.TestCase):
    def test_zero_passes_one_fails_anything_else_is_an_error(self) -> None:
        self.assertEqual(["PASS", "FAIL", "ERROR", "ERROR"], [replay.verdict_of(c) for c in (0, 1, 2, -9)])


class RemoteCommandTest(unittest.TestCase):
    def test_the_flags_are_quoted_and_a_binary_already_on_the_host_is_named(self) -> None:
        plain = replay.remote_command("/tmp/d", ["--alert", "A B"], None)
        self.assertEqual("bash -s -- /tmp/d %s --alert 'A B'" % replay.SNAPSHOT, plain)
        self.assertEqual("BACKTEST_REPLAY_PROMETHEUS_BINARY=/x/p " + plain, replay.remote_command("/tmp/d", ["--alert", "A B"], "/x/p"))


if __name__ == "__main__":
    unittest.main()
