#!/usr/bin/env python3
"""infra/bin/backtest-alerts-replay's decisions over values: the scope a revision's tool takes, the verdict of an exit
status and the host's command -- no ssh, no git (backtest-alerts-replay-test.sh runs the whole tool against a stub).

    python3 infra/bin/backtest_alerts_replay_test.py
"""
import contextlib
import importlib.machinery
import io
import importlib.util
import os
import sys
import tempfile
import unittest
from typing import Dict, List

HERE = os.path.dirname(os.path.abspath(__file__))
_LOADER = importlib.machinery.SourceFileLoader("backtest_alerts_replay", os.path.join(HERE, "backtest-alerts-replay"))
_SPEC = importlib.util.spec_from_loader(_LOADER.name, _LOADER)
assert _SPEC is not None  # a SourceFileLoader always yields a spec
replay = importlib.util.module_from_spec(_SPEC)
_LOADER.exec_module(replay)

sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from seams.tool_clock import SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_http import Http  # noqa: E402
from tool_process import Captured, Command, RecordingRunner  # noqa: E402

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


class ShippingRunner(RecordingRunner):
    """git answers a tar stream, the host's unpack a directory name; `failing` lists program or subcommand names that exit 1."""

    def __init__(self, failing: List[str]) -> None:
        super().__init__()
        self.failing = failing

    def captured(self, command: Command) -> Captured:
        code = 1 if self.fails(command) else 0
        return Captured(code, "/srv/backtest-replay.AbC\n" if command.argv[0] == "ssh" else "tar-bytes\xff", "",
                        None if command.argv[0] == "ssh" else b"tar-bytes\xff")

    def ran(self, command: Command) -> int:
        return 1 if self.fails(command) else 0

    def fails(self, command: Command) -> bool:
        """Whether the program or its subcommand (argv[1]) is one of `failing`."""
        return command.argv[0] in self.failing or command.argv[1] in self.failing


class LogRefusingRunner(ShippingRunner):
    """The host unpacks, then refuses the red run's log."""

    def fails(self, command: Command) -> bool:
        return command.argv[2].startswith("cat >")


class ReplayShipsTheArchiveTest(unittest.TestCase):
    def replay(self, runner: RecordingRunner, scope: List[str]) -> str:
        with tempfile.TemporaryDirectory() as scratch:
            log = os.path.join(scratch, "red-run.log")
            Files.here().write_text(log, LOG)
            return replay.replay("host", "base", "a" * 40, log, scope, Files.here(), None, runner, {"PATH": "/bin"})

    def test_the_tar_stream_goes_to_the_host_as_binary_input_and_the_directory_is_removed(self) -> None:
        runner = ShippingRunner([])
        self.assertEqual("PASS", self.replay(runner, []))
        by_argv: Dict[str, Command] = {" ".join(c.argv[:3]): c for c in runner.commands}
        self.assertEqual(["archive", "a" * 40, "infra", "scripts"], list(runner.commands[0].argv[1:]))
        self.assertEqual(b"tar-bytes\xff", runner.commands[1].input)
        self.assertEqual(replay.UNPACK, runner.commands[1].argv[2])
        self.assertEqual("ssh host rm -rf /srv/backtest-replay.AbC", " ".join(runner.commands[-1].argv))
        self.assertIn("ssh host cat > /srv/backtest-replay.AbC/red-run.log", by_argv)

    def test_a_failed_archive_is_an_error_and_nothing_reaches_the_host(self) -> None:
        runner = ShippingRunner(["archive"])
        self.assertEqual("ERROR", self.replay(runner, []))
        self.assertEqual(["archive"], [c.argv[1] for c in runner.commands])

    def test_a_failed_unpack_is_an_error(self) -> None:
        self.assertEqual("ERROR", self.replay(ShippingRunner(["ssh"]), []))

    def test_a_log_that_cannot_be_shipped_is_an_error_and_the_directory_is_still_removed(self) -> None:
        runner = LogRefusingRunner([])
        self.assertEqual("ERROR", self.replay(runner, []))
        self.assertEqual("ssh host rm -rf /srv/backtest-replay.AbC", " ".join(runner.commands[-1].argv))


class UnpackTest(unittest.TestCase):
    def test_an_unpack_that_exits_0_and_names_its_directory_is_done(self) -> None:
        self.assertEqual(([True, False, False], "/srv/d"),
                         ([replay.unpacked(Captured(0, "/srv/d\n", "")), replay.unpacked(Captured(1, "/srv/d\n", "")),
                           replay.unpacked(Captured(0, "\n", ""))], replay.remote_directory(Captured(1, "/srv/d\n", ""))))


class LocalReplayValuesTest(unittest.TestCase):
    def test_the_scope_takes_the_window_and_offline_only_when_asked(self) -> None:
        self.assertEqual([["--alert", "A", "--days", "0.2"], ["--alert", "A", "--days", "14", "--offline"]],
                         [replay.local_flags(["--alert", "A"], 0.2, False), replay.local_flags(["--alert", "A"], 14, True)])

    def test_each_revision_runs_its_own_unpacked_tool(self) -> None:
        self.assertEqual({"base": os.path.join("/s/base", "infra", "bin", "backtest-alerts")}, replay.tool_paths({"base": "/s/base"}))

    def test_a_revision_git_cannot_archive_stops_the_unpack(self) -> None:
        with tempfile.TemporaryDirectory() as scratch:
            with self.assertRaises(replay.StepFailed):
                replay.unpacked_trees([("base", "a" * 40)], scratch, Files.here(), ShippingRunner(["archive"]), {"PATH": "/bin"})


class HeadArchiveRefusingRunner(ShippingRunner):
    """git names each revision as its own commit but cannot archive the head's (`b` * 40); every other command succeeds."""

    def captured(self, command: Command) -> Captured:
        if command.argv[1] == "rev-parse":
            return Captured(0, command.argv[-1].split("^")[0] + "\n", "")
        return super().captured(command)

    def fails(self, command: Command) -> bool:
        return command.argv[:3] == ["git", "archive", "b" * 40]


class LocalStepFailedTest(unittest.TestCase):
    def test_a_local_step_failing_for_the_head_names_the_head(self) -> None:
        args = replay.argparse.Namespace(from_run=None, alert=["A"], group=[], local=True, base="a" * 40, head="b" * 40,
                                         days=14.0, offline=False, host="host")
        runner = HeadArchiveRefusingRunner([])
        err = io.StringIO()
        with tempfile.TemporaryDirectory() as scratch, contextlib.redirect_stderr(err):
            status = replay.verdict(args, ["x"], scratch, Files.here(), Http.here(), SystemClock(), {"PATH": "/bin"}, runner)
        self.assertEqual((2, "replay failed (harness error, exit 2) for: head\n"), (status, err.getvalue()))


class VerdictTextTest(unittest.TestCase):
    def test_the_log_loses_each_lines_timestamp(self) -> None:
        self.assertEqual("a\nb\n", replay.without_timestamps("2026-12-21T10:00:00.1234567Z a\n2026-12-21T10:00:01.0000000Z b\n"))

    def test_a_harness_error_is_said_so_beside_its_label(self) -> None:
        self.assertEqual("-- base: FAIL", replay.verdict_line("base", "FAIL"))
        self.assertEqual("-- head: ERROR (harness error: exit 2 or a failed ssh/step)", replay.verdict_line("head", "ERROR"))

    def test_a_base_that_fails_and_a_head_that_passes_is_the_fix_replay_and_exits_0(self) -> None:
        line, status = replay.fix_replay_result(["x"], {"base": "FAIL", "head": "PASS"})
        self.assertEqual((0, True), (status, "base=FAIL head=PASS" in (line or "")))

    def test_any_other_pair_exits_1_with_its_line(self) -> None:
        line, status = replay.fix_replay_result(["x"], {"base": "PASS", "head": "PASS"})
        self.assertEqual((1, True), (status, "base=PASS head=PASS" in (line or "")))

    def test_a_harness_error_exits_2_with_no_line(self) -> None:
        self.assertEqual((None, 2), replay.fix_replay_result(["x"], {"base": "ERROR", "head": "PASS"}))

    def test_the_revisions_that_hit_a_harness_error_are_named(self) -> None:
        self.assertEqual("replay failed (harness error, exit 2) for: base", replay.failed_line({"base": "ERROR"}))
        self.assertEqual("replay failed (harness error, exit 2) for: base, head",
                         replay.failed_line({"head": "ERROR", "base": "ERROR"}))
        self.assertIsNone(replay.failed_line({"base": "FAIL", "head": "PASS"}))

    def test_a_failed_step_exits_non_zero_and_names_the_revision_on_stderr(self) -> None:
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            status = replay.reported(["x"], {"base": "ERROR"})
        self.assertEqual((2, "replay failed (harness error, exit 2) for: base\n"), (status, err.getvalue()))


if __name__ == "__main__":
    unittest.main()
