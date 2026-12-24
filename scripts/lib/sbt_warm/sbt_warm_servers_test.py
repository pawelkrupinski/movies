"""sbt-warm's server lookup (sbt_warm_servers.Servers.pids over Procs), on canned `ps` and `lsof` text: no process runs,
so the cases cost milliseconds where the black-box ones (sbt_warm_server_test.py) pay a real ps and lsof a lookup.
Run: python3 scripts/lib/sbt_warm/sbt_warm_servers_test.py"""
from __future__ import annotations

import datetime
import os
import tempfile
import unittest
import sys
from typing import Dict, List, Tuple

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from sbt_warm.sbt_warm_servers import (STOPS_CUT, STOPS_KEPT, Mark, Procs, Servers, kept_lines, reaped,  # noqa: E402
                                       shell_args, stale, stop_said, vanished_why)
from seams.tool_files import Files  # noqa: E402

PS = """\
  100     1 java -jar /x/sbt-launch.jar --detach-stdio
  101     1 java -cp xsbt.boot.Boot --detach-stdio
  102     1 java -jar /x/sbt-launch.jar
  103     1 sleep 300
  104     1 java -jar /y/sbt-launch.jar --detach-stdio
"""


class Machine:
    """What the canned commands answer, and the commands run."""

    def __init__(self, cwds: Dict[int, str]) -> None:
        self.cwds = cwds
        self.ran: List[List[str]] = []

    def __call__(self, argv: List[str]) -> str:
        self.ran.append(argv)
        if argv[0] == "ps":
            return PS
        wanted = [int(p) for p in argv[argv.index("-p") + 1].split(",")]
        return "".join(f"p{pid}\nfcwd\nn{self.cwds[pid]}\n" for pid in wanted if pid in self.cwds)


class ServersTest(unittest.TestCase):
    def servers(self, cwds: Dict[int, str]) -> "tuple[Servers, Machine]":
        machine = Machine(cwds)
        state = tempfile.mkdtemp()
        self.addCleanup(os.rmdir, state)
        return Servers(Procs(machine), state, lambda line: None, lambda seconds: None, datetime.datetime.now,
                       Files.here(), lambda path: False, "/home"), machine

    def test_the_servers_of_a_checkout_are_the_detached_sbt_jvms_working_there_oldest_first(self) -> None:
        root = os.path.realpath(tempfile.gettempdir())
        servers, machine = self.servers({100: root, 101: root, 104: "/elsewhere"})
        self.assertEqual([100, 101], servers.pids(root))
        # one ps for the table and one lsof for every candidate, however many servers run
        self.assertEqual(["ps", "lsof"], [argv[0] for argv in machine.ran])
        self.assertEqual("100,101,104", machine.ran[1][machine.ran[1].index("-p") + 1])

    def test_a_server_whose_directory_lsof_cannot_read_belongs_to_no_checkout(self) -> None:
        servers, _ = self.servers({})
        self.assertEqual([], servers.pids("/anywhere"))
        self.assertIsNone(servers.pid("/anywhere"))

    def test_with_no_detached_sbt_running_lsof_is_never_run(self) -> None:
        ran: List[List[str]] = []

        def only_sleep(argv: List[str]) -> str:
            ran.append(argv)
            return "  7     1 sleep 1\n"
        state = tempfile.mkdtemp()
        self.addCleanup(os.rmdir, state)
        servers = Servers(Procs(only_sleep), state, lambda line: None, lambda seconds: None, datetime.datetime.now,
                          Files.here(), lambda path: False, "/home")
        self.assertEqual([], servers.pids("/anywhere"))
        self.assertEqual(["ps"], [argv[0] for argv in ran])


class InMemoryServers:
    """A Servers over an in-memory disk, canned processes and a lock probe: what its records and stops do, no process, no file."""

    def __init__(self, cwds: Dict[int, str], busy: bool = False) -> None:
        self.files = Files.in_memory("/", now=lambda: 1000.0)
        self.said: List[str] = []
        self.slept: List[float] = []
        self.signals: List[Tuple[int, int, bool]] = []
        self.live = dict(cwds)
        self.busy = busy

        def capture(argv: List[str]) -> str:
            if argv[0] == "ps":
                return "".join(f"  {pid}     1 java -jar /x/sbt-launch.jar --detach-stdio\n" for pid in self.live)
            return "".join(f"p{pid}\nfcwd\nn{cwd}\n" for pid, cwd in self.live.items())
        procs = Procs(capture)
        procs.signal = self.signal  # type: ignore[method-assign]
        self.servers = Servers(procs, "/state", self.said.append, self.slept.append,
                               lambda: datetime.datetime(2026, 12, 16, 10, 0, 0), self.files, lambda path: self.busy, "/home")

    def signal(self, pid: int, signum: int, group: bool = False) -> bool:
        self.signals.append((pid, signum, group))
        self.live.pop(pid, None)
        return True


class RecordsTest(unittest.TestCase):
    def test_the_stoppers_command_keeps_its_arguments_however_deep_its_checkout_is(self) -> None:
        """2026-12-24: a checkout copied under /private/var/folders/.../tmp.X/tree/scripts left the stops log's 100 characters
        spent on the script's path, and `sbt-warm compile` never reached the log."""
        deep = "/private/var/folders/2c/y8g8mtk53g55ncr72z0vcwn80000gn/T/tmp.pL0oHMdEK7/tree/scripts/sbt-warm"
        said = shell_args("/opt/homebrew/Cellar/python@3.15/bin/python3.15", [deep, "compile"])
        self.assertEqual("python3.15 sbt-warm compile", said)

    def test_a_stop_is_logged_with_its_why_and_said(self) -> None:
        m = InMemoryServers({7: "/r"})
        m.files.make_directories("/r")
        self.assertTrue(m.servers.stop(7, "/r", "idle"))
        self.assertEqual([(7, 15, False)], m.signals)
        self.assertIn('2026-12-16 10:00:00 server pid=7 checkout=/r why="idle (SIGTERM)" by=', m.files.read_text("/state/stops.log"))
        self.assertEqual(["stopped the server of /r (pid 7): idle (SIGTERM)"], m.said)

    def test_several_servers_in_one_checkout_are_all_stopped_and_active_json_removed(self) -> None:
        m = InMemoryServers({7: "/r", 8: "/r"})
        m.files.write_text("/r/project/target/active.json", "{}")
        m.servers.dedupe("/r")
        self.assertEqual([7, 8], [pid for pid, _, _ in m.signals])
        self.assertFalse(m.files.exists("/r/project/target/active.json"))

    def test_a_reaped_gone_checkout_loses_its_records_and_its_server(self) -> None:
        m = InMemoryServers({9: "/gone"})
        for suffix, text in ((".root", "/gone"), (".pid", "9"), (".used", ""), (".keep.flock", "")):
            m.files.write_text("/state/k1" + suffix, text)
        m.files.write_text("/state/k2.root", "/r")
        m.files.make_directories("/r")
        m.servers.reap(None)
        self.assertEqual(["k2.root", "stops.log"], m.files.list("/state", ""))
        self.assertEqual([9], [pid for pid, _, _ in m.signals])

    def test_an_idle_checkout_is_reaped_past_the_limit_and_a_used_one_is_not(self) -> None:
        m = InMemoryServers({})
        m.files.make_directories("/idle")
        m.files.make_directories("/busy")
        m.files.write_text("/state/old.root", "/idle")
        m.files.write_text("/state/old.used", "")
        m.files.write_text("/state/new.root", "/busy")
        m.files.write_text("/state/new.used", "")
        m.files.disk.stamps[m.files.path("/state/old.used")] = 0.0  # type: ignore[attr-defined]
        m.files.disk.stamps[m.files.path("/state/new.used")] = datetime.datetime(2026, 12, 16, 10, 0, 0).timestamp() - 5  # type: ignore[attr-defined]
        m.servers.reap(10)
        self.assertEqual(["new.root", "new.used"], m.files.list("/state", ""))

    def test_a_keeper_whose_lock_is_free_is_none_and_one_held_by_no_keeper_is_left_alone(self) -> None:
        free = InMemoryServers({})
        self.assertIsNone(free.servers.keeper_pid("/state/k.keep.flock"))
        held = InMemoryServers({}, busy=True)
        held.files.write_text("/state/k.keep.flock", "123")
        self.assertIsNone(held.servers.keeper_pid("/state/k.keep.flock"))
        self.assertEqual(100, len(held.slept))
        self.assertIn("held, but by no keeper in 10 s (pid 123)", held.said[0])

    def test_a_vanished_server_is_recorded_with_the_crash_files_found(self) -> None:
        m = InMemoryServers({})
        m.files.write_text("/r/hs_err_pid7.log", "x")
        m.files.write_text("/r/target/oom-1.hprof", "x")
        m.servers.vanished(7, "/r", [])
        log = m.files.read_text("/state/stops.log")
        self.assertIn("vanished pid=7 checkout=/r", log)
        self.assertIn("/r/hs_err_pid7.log /r/target/oom-1.hprof", log)

    def test_the_stops_log_is_cut_once_past_its_limit(self) -> None:
        m = InMemoryServers({})
        m.files.write_text("/state/stops.log", "x\n" * STOPS_KEPT)
        m.servers.append_kept("one more\n")
        self.assertEqual(STOPS_CUT, len(m.files.read_text("/state/stops.log").splitlines()))


class RecordFilesTest(unittest.TestCase):
    def test_a_record_is_written_whole_with_a_newline_read_stripped_and_a_line_appended(self) -> None:
        m = InMemoryServers({})
        m.servers.write("/state/k.env", "a=b")
        m.servers.append("/state/stall.log", "one")
        m.servers.append("/state/stall.log", "two")
        self.assertEqual(("a=b\n", "a=b", "one\ntwo\n"), (m.files.read_text("/state/k.env"), m.servers.text("/state/k.env"),
                                                         m.files.read_text("/state/stall.log")))

    def test_touching_makes_the_file_when_there_is_none_and_renews_the_time_of_one_there(self) -> None:
        m = InMemoryServers({})
        m.servers.touch("/state/k.used")
        self.assertEqual("", m.files.read_text("/state/k.used"))
        m.files.disk.stamps[m.files.path("/state/k.used")] = 5.0  # type: ignore[attr-defined]
        self.assertTrue(m.servers.older_than("/state/k.used", 10))
        m.servers.touch("/state/k.used")  # the disk's own clock reads 1000.0
        self.assertEqual(1000.0, m.files.mtime("/state/k.used"))
        self.assertFalse(m.servers.older_than("/state/none", 10))


class DecisionsTest(unittest.TestCase):
    """What sbt-warm decides from what it read: no process, no file."""

    def test_a_stop_the_stops_log_names_is_no_vanishing(self) -> None:
        stops = ['2026-11-30 10:00:00 server pid=7 checkout=/r why="x" by=1:sbt-warm']
        self.assertIsNone(vanished_why(7, "/r", stops, [], []))

    def test_a_vanishing_names_the_reapers_last_two_kills_and_the_crash_files(self) -> None:
        reaper = ["killed idle jvm pid 7 a", "unrelated pid=70 b", "c pid=7 one", "d pid=7 two"]
        why = vanished_why(7, "/r", ["server pid=7 checkout=/elsewhere "], reaper, ["/r/hs_err_pid7.log"])
        self.assertEqual("ended without sbt-warm stopping it; c pid=7 one d pid=7 two /r/hs_err_pid7.log ", why)

    def test_a_vanishing_nothing_names_says_so(self) -> None:
        self.assertEqual("ended without sbt-warm stopping it; no reaper kill, crash file or heap dump names it",
                         vanished_why(7, "/r", [], [], []))

    def test_only_the_stops_logs_last_200_lines_count(self) -> None:
        stops = [" pid=7 checkout=/r "] + ["other"] * 200
        self.assertIsNotNone(vanished_why(7, "/r", stops, [], []))

    def test_the_stops_log_is_cut_to_its_last_lines_only_past_its_limit(self) -> None:
        self.assertIsNone(kept_lines(["x"] * STOPS_KEPT))
        lines = [str(i) for i in range(STOPS_KEPT + 1)]
        self.assertEqual(lines[-STOPS_CUT:], kept_lines(lines))

    def test_a_stop_and_a_vanishing_are_said_apart(self) -> None:
        self.assertEqual("stopped the keeper of /r (pid 7): idle", stop_said("keeper", 7, "/r", "idle"))
        self.assertEqual("server pid 7 of /r vanished: why", stop_said("vanished", 7, "/r", "why"))

    def test_an_age_is_stale_past_whole_minutes_rounded_up(self) -> None:
        self.assertFalse(stale(None, 10))
        self.assertFalse(stale(600, 10))
        self.assertTrue(stale(600.5, 10))

    def test_gone_checkouts_are_reaped_and_idle_ones_only_with_an_idle_limit(self) -> None:
        gone = Mark("/s/a", "/gone", "", 7, None)
        idle = Mark("/s/b", "/b", "/b", None, 3600.0)
        used = Mark("/s/c", "/c", "/c", None, 5.0)
        never = Mark("/s/d", "/d", "/d", None, None)
        self.assertEqual(([gone], [idle]), reaped([gone, idle, used, never], 10))
        self.assertEqual(([gone], []), reaped([gone, idle, used, never], None))


if __name__ == "__main__":
    unittest.main()
