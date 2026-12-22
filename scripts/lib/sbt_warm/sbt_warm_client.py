"""scripts/sbt-warm's sbt client and its watch (its header: ONE BUILD PATH, NO PROGRESS and SERVER LIVENESS): the client
runs through scripts/ci/sbt-guard/sbt with every lock descriptor closed, and the call watches it -- a client whose server
and own processes make no progress for KINOWO_SBT_WARM_STALL_SECONDS, or whose server is gone, is ended (status 75),
the server's thread dump written and the server stopped."""
from __future__ import annotations

import datetime
import os
import re
import signal
import subprocess
import time
from dataclasses import dataclass
from typing import IO, Callable, Dict, List, Mapping, Optional

from processes import machine
from processes.cpu_progress import cpu_moved
from sbt_warm.sbt_warm_servers import Checkout, Servers, command_out

STALLED = 75


@dataclass
class WatchSettings:
    poll: float
    need: int
    live: float
    start: float
    stall: float

    @classmethod
    def read(cls, env: Mapping[str, str]) -> "WatchSettings":
        return cls(float(env.get("KINOWO_STALL_POLL_SECONDS") or 30), int(env.get("KINOWO_STALL_CPU_CENTIS") or 100),
                   float(env.get("KINOWO_SBT_WARM_LIVENESS_SECONDS") or 15),
                   float(env.get("KINOWO_SBT_WARM_START_SECONDS") or 240),
                   float(env.get("KINOWO_SBT_WARM_STALL_SECONDS") or 600))


@dataclass
class Ended:
    """How a watched client ended: its status, and for a stall (75) why and its thread dump."""
    code: int
    why: str = ""
    dump: str = ""


class Client:
    def __init__(self, checkout: Checkout, servers: Servers, command: str, sbt: str, env: Mapping[str, str],
                 say: Callable[[str], None], now: Callable[[], datetime.datetime],
                 pause: Callable[[float], None]) -> None:
        self.checkout, self.servers, self.command, self.sbt, self.env = checkout, servers, command, sbt, env
        self.say, self.now, self.pause = say, now, pause
        self.proc: Optional["subprocess.Popen[bytes]"] = None

    @property
    def root(self) -> str:
        return self.checkout.root

    def start(self, sbt_opts: str) -> None:
        env = dict(self.env)
        env["SBT_OPTS"] = f"{env.get('SBT_OPTS', '')} {sbt_opts}"
        self.proc = machine.spawn([self.sbt, "--client", self.command], machine.Ran(self.root, env))

    def running(self) -> bool:
        """Whether the client still runs: an ended one not yet waited for (a zombie) does not."""
        return self.proc is not None and self.proc.poll() is None

    def own_tree(self) -> List[int]:
        """The client's own process tree (none before it started)."""
        return machine.tree_pids(self.proc.pid) if self.proc is not None else []

    def signal_own(self, signum: int) -> None:
        signal_all(self.own_tree(), signum)

    def tree(self) -> List[int]:
        """The client's and the server's process trees."""
        server = self.servers.pid(self.root)
        return self.own_tree() + (machine.tree_pids(server) if server is not None else [])

    def tree_state(self) -> str:
        """The client's and server's processes as one line (pid, state, CPU time, command)."""
        out = command_out(["ps", "-o", "pid=,stat=,time=,args=", "-p", machine.pid_list(self.tree())])
        return ";".join(re.sub(" +", " ", line[:160]) for line in out.splitlines())

    def end(self) -> None:
        """The client's tree ended: TERM, then KILL 5 s later; one surviving even KILL is abandoned, never waited for."""
        if self.proc is None:
            return
        pids = machine.tree_pids(self.proc.pid)
        signal_all(pids, signal.SIGTERM)
        for _ in range(10):
            if not tree_running(pids):
                break
            self.pause(0.5)
        if tree_running(pids):
            signal_all(pids, signal.SIGKILL)
        for _ in range(4):
            if not self.running():
                break
            self.pause(0.5)
        if self.running():
            self.say(f"client pid {self.proc.pid} survives KILL: abandoned")

    def wait(self) -> int:
        """The client's status, as a shell gives it (128 + a signal's number)."""
        if self.proc is None:
            return 0
        code = self.proc.wait()
        return 128 - code if code < 0 else code

    def gone_ended(self) -> Ended:
        self.say(f"the server of {self.root} is gone, and the client of `{self.command}` waits on it: ending the client")
        self.say(f"...its processes: {self.tree_state()}")
        self.end()
        self.servers.remove(os.path.join(self.root, "project/target/active.json"))
        return Ended(STALLED, "its server vanished")

    def stalled(self, quiet: float, stall: float) -> Ended:
        """No progress for `quiet` s: the server's thread dump, the client ended, the server stopped."""
        server = self.servers.pid(self.root)
        dump = self.checkout.file(f".stall-{self.now().strftime('%Y%m%d-%H%M%S')}.txt")
        dumped = ""
        if server is not None:
            self.thread_dump(server, dump, quiet)
            dumped = dump
        else:
            self.say(f"no progress for {quiet:g}s on `{self.command}`, and no server of {self.root} runs: the client "
                     "waits on nothing")
        self.say(f"...its processes: {self.tree_state()}")
        self.end()
        self.servers.stop_all(self.root, f"no progress for {quiet:g}s on `{self.command}` (thread dump: "
                                         f"{dumped})", "stalled, alive 10 s after SIGTERM")
        self.servers.remove(os.path.join(self.root, "project/target/active.json"))
        return Ended(STALLED, f"no progress for {stall:g}s", dump)

    def thread_dump(self, server: int, dump: str, quiet: float) -> None:
        jcmd = jcmd_of(self.env.get("JAVA_HOME", ""))
        files = self.servers.files
        with files.writer(dump) as f:
            f.write(f"# server pid {server} of {self.root}, `{self.command}`: no progress for {quiet:g}s\n".encode())
            f.flush()
            if run_into([jcmd, str(server), "Thread.print"], f) != 0:
                run_into(["jstack", str(server)], f)
        self.say(f"no progress for {quiet:g}s on `{self.command}` (server pid {server} and client at 0% CPU); thread "
                 f"dump: {dump}")
        written = files.read_text(dump, errors="replace")
        queued = queued_note(written)
        if queued:
            self.say(queued)


def jcmd_of(java_home: str) -> str:
    """The JDK's jcmd when JAVA_HOME names one, else whichever jcmd the PATH has."""
    return os.path.join(java_home, "bin/jcmd") if java_home else "jcmd"


def queued_note(thread_dump: str) -> str:
    """What to say of a thread dump whose main thread is running a command ("" when it is not)."""
    queued = queued_behind(thread_dump)
    return "" if queued is None else "...its main thread is running a command: this one was queued behind it " + queued


def queued_behind(thread_dump: str) -> Optional[str]:
    """What a thread dump says of a client queued behind a running command ("(at <frame>)", the frame empty when none
    shows); None when the main thread runs no command."""
    main = re.search(r'^"main".*(?:\n.*){0,14}', thread_dump, re.M)
    if not main or "sbt.Execute.runKeep" not in main.group(0):
        return None
    frame = re.search(r"^[ \t]+at ((?:tools|services|controllers)\..*)$", thread_dump, re.M)
    return f"({'at ' + frame.group(1) if frame else ''})"


def run_into(argv: List[str], sink: IO[bytes]) -> int:
    return machine.status(argv, out=sink, err=subprocess.STDOUT)


def signal_all(pids: List[int], signum: int) -> None:
    for pid in pids:
        machine.send(pid, signum)


def live_states(ps_stat: str) -> bool:
    """Whether `ps -o stat=` shows a process that is not a zombie."""
    return any(line.strip() and not line.startswith("Z") for line in ps_stat.splitlines())


def tree_running(pids: List[int]) -> bool:
    """Whether one of `pids` runs (an ended one not yet waited for, a zombie, does not)."""
    if not pids:
        return False
    return live_states(command_out(["ps", "-o", "stat=", "-p", machine.pid_list(pids)]))


def stall_reached(polled: bool, quiet: float, stall: float) -> bool:
    """A poll that found the client running, quiet for the whole stall bound."""
    return polled and quiet >= stall


class Watch:
    """The poll loop over a running client (sbt-warm's watch_client): its status, or a stall's Ended."""

    def __init__(self, client: Client, settings: WatchSettings, progress: Optional[str],
                 clock: Callable[[], float] = time.monotonic, sleep: Callable[[float], None] = time.sleep) -> None:
        self.client, self.settings, self.progress, self.clock, self.sleep = client, settings, progress, clock, sleep
        self.flag = machine.children_flag()
        self.server_seen, self.gone_checks = False, 0
        self.before: List[int] = []
        self.last: Dict[int, int] = {}
        self.quiet = 0.0
        self.started = self.due = self.live = 0.0

    def server_gone(self, waited: float) -> bool:
        if self.client.servers.pid(self.client.root) is not None:
            self.server_seen, self.gone_checks = True, 0
            return False
        self.gone_checks += 1
        return self.gone_checks >= 2 if self.server_seen else waited >= self.settings.start

    def progressed(self, last: Dict[int, int], now: Dict[int, int], before: List[int], pids: List[int]) -> bool:
        """Progress: CPU used since the last poll, else a runnable process, else a tree winding down (each asked only when
        the one before found none)."""
        return cpu_moved(last, now, self.settings.need) or self.moving(before, pids)

    def moving(self, before: List[int], pids: List[int]) -> bool:
        return machine.any_runnable(pids) or self.winding_down(before, pids)

    @staticmethod
    def winding_down(before: List[int], pids: List[int]) -> bool:
        """The tree shrank since the last poll, or one of the processes it kept has ended."""
        return machine.tree_shrank(before, pids) or machine.any_gone(machine.kept_pids(before, pids))

    def run(self) -> Ended:
        self.started = self.clock()
        self.due, self.live = self.started + self.settings.poll, self.started + self.settings.live
        self.before = self.client.tree()
        self.last, self.quiet = machine.cpu_each(self.before, self.flag), 0.0
        while self.client.running():
            self.sleep(0.5)
            ended = self.tick()
            if ended is not None:
                return ended
        return Ended(self.client.wait())

    def tick(self) -> Optional[Ended]:
        """Half a second's look: the server's liveness when due, a progress poll when due; a stall's Ended."""
        gone = self.liveness_check()
        if gone is not None:
            return gone
        return self.progress_check()

    def liveness_check(self) -> Optional[Ended]:
        if self.clock() < self.live:
            return None
        return self.liveness()

    def liveness(self) -> Optional[Ended]:
        self.live = self.clock() + self.settings.live
        if self.server_gone(self.clock() - self.started):
            return self.client.gone_ended()
        return None

    def progress_check(self) -> Optional[Ended]:
        if self.clock() < self.due:
            return None
        return self.polled()

    def polled(self) -> Optional[Ended]:
        s = self.settings
        self.due = self.clock() + s.poll
        found = self.poll()
        if stall_reached(found, self.quiet, s.stall):
            return self.client.stalled(self.quiet, s.stall)
        return None

    def poll(self) -> bool:
        """One progress poll; false when the client ended meanwhile (a poll that finds it ended judges nothing)."""
        pids = self.client.tree()
        now = machine.cpu_each(pids, self.flag)
        if not self.client.running():
            return False
        if self.progressed(self.last, now, self.before, pids):
            self.quiet = 0.0
            self.touch_progress()
        else:
            self.quiet += self.settings.poll
        self.last, self.before = now, pids
        return True

    def touch_progress(self) -> None:
        if self.progress:
            self.client.servers.touch(self.progress)
