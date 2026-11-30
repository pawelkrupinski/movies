"""sbt-warm's server lookup (sbt_warm_servers.Servers.pids over Procs), on canned `ps` and `lsof` text: no process runs,
so the cases cost milliseconds where the black-box ones (sbt_warm_server_test.py) pay a real ps and lsof a lookup.
Run: python3 scripts/lib/sbt_warm/sbt_warm_servers_test.py"""
from __future__ import annotations

import datetime
import os
import tempfile
import unittest
import sys
from typing import Dict, List

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from sbt_warm.sbt_warm_servers import (STOPS_CUT, STOPS_KEPT, Mark, Procs, Servers, kept_lines, reaped,  # noqa: E402
                                       stale, stop_said, vanished_why)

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
        return Servers(Procs(machine), state, lambda line: None, lambda seconds: None, datetime.datetime.now), machine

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
        servers = Servers(Procs(only_sleep), state, lambda line: None, lambda seconds: None, datetime.datetime.now)
        self.assertEqual([], servers.pids("/anywhere"))
        self.assertEqual(["ps"], [argv[0] for argv in ran])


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
