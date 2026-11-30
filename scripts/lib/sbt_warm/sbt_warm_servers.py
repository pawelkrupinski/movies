"""scripts/sbt-warm's servers and keepers (its header: ONE SERVER, THE STOPS LOG, ONE KEEPER PER CHECKOUT): finding a
checkout's sbt servers by their working directory, stopping them and their keeper by pid -- never `sbt --client
shutdown`, which reaches whatever server active.json names --, and recording every stop in $State/stops.log."""
from __future__ import annotations

import contextlib
import datetime
import glob
import os
import re
import signal
import sys
from dataclasses import dataclass
from typing import Callable, Dict, List, Optional, Protocol, Tuple

import atomic

from processes import machine
import ps_table
from governor.jvm_gate import lock_busy

STOPS_KEPT, STOPS_CUT = 5000, 2000


def command_out(argv: List[str]) -> str:
    return machine.output(argv)[1]


class ProcessTable(Protocol):
    """What sbt-warm reads of the machine's processes, and the signals it sends them."""

    def args(self, pid: int) -> str: ...

    def parent(self, pid: int) -> int: ...

    def cwds(self, pids: List[int]) -> Dict[int, str]: ...

    def matching(self, pattern: str) -> Dict[int, str]: ...

    def alive(self, pid: int) -> bool: ...

    def signal(self, pid: int, signum: int, group: bool = False) -> bool: ...


class Procs:
    """The process table, through ps and lsof on the PATH (a case shims them), and signals. `capture` runs a command and
    returns its output: the seam a unit test hands canned `ps` / `lsof` text."""

    def __init__(self, capture: Callable[[List[str]], str] = command_out) -> None:
        self.capture = capture

    def args(self, pid: int) -> str:
        return self.capture(["ps", "-o", "args=", "-p", str(pid)]).strip()

    def parent(self, pid: int) -> int:
        out = self.capture(["ps", "-o", "ppid=", "-p", str(pid)]).strip()
        return int(out) if out.isdigit() else 0

    def cwds(self, pids: List[int]) -> Dict[int, str]:
        """The working directory of each of `pids`, ONE lsof for all (a pid it cannot read is left out)."""
        if not pids:
            return {}
        found: Dict[int, str] = {}
        pid = 0
        for line in self.capture(["lsof", "-a", "-p", ",".join(map(str, pids)), "-d", "cwd", "-Fpn"]).splitlines():
            if line.startswith("p") and line[1:].isdigit():
                pid = int(line[1:])
            elif line.startswith("n") and pid:
                found.setdefault(pid, line[1:])
        return found

    def matching(self, pattern: str) -> Dict[int, str]:
        """pid -> command line of every other process whose command line matches `pattern`: ONE ps for the table
        (pgrep, then a ps a pid, was four processes a lookup)."""
        table = ps_table.parse(self.capture(["ps", "-Ao", "pid=,ppid=,args="]))
        return {p.pid: p.args for p in table.values() if p.pid != os.getpid() and re.search(pattern, p.args)}

    def alive(self, pid: int) -> bool:
        return machine.alive(pid)

    def signal(self, pid: int, signum: int, group: bool = False) -> bool:
        return machine.send(pid, signum, group)


def own_args() -> str:
    """This process's command line as a shell tool's reads ("python3 <script> <args>"): ps names a framework Python by
    its long executable path, which the stops log's 100 characters would keep alone."""
    return " ".join([os.path.basename(sys.executable), *sys.argv])


def physical(path: str) -> str:
    """The directory's real path; "" when `path` is no directory (gone, or never one)."""
    return os.path.realpath(path) if os.path.isdir(path) else ""


@dataclass(frozen=True)
class Checkout:
    """A checkout and where its records live: <state>/<key>.*"""
    root: str
    key: str
    state: str

    @property
    def prefix(self) -> str:
        return os.path.join(self.state, self.key)

    def file(self, suffix: str) -> str:
        return self.prefix + suffix


def read(path: str) -> str:
    try:
        with open(path) as f:
            return f.read().strip()
    except OSError:
        return ""


def remove(*paths: str) -> None:
    for path in paths:
        with contextlib.suppress(OSError):
            os.remove(path)


def write(path: str, text: str) -> None:
    with open(path, "w") as f:
        f.write(text + "\n")


def append(path: str, line: str) -> None:
    with open(path, "a") as f:
        f.write(line + "\n")


def runnable(path: str) -> bool:
    return os.access(path, os.X_OK)


def touch(path: str) -> None:
    with open(path, "a"):
        pass
    os.utime(path)


def read_lines(paths: List[str]) -> List[str]:
    return [line for path in paths for line in read(path).splitlines()]


def records(prefix: str) -> List[str]:
    """Every record of a checkout: <state>/<key>.*"""
    return glob.glob(glob.escape(prefix) + ".*")


def existing(paths: List[str]) -> List[str]:
    return list(filter(os.path.exists, paths))


def append_kept(path: str, line: str) -> None:
    """`line` appended to the log `path`, cut to its last STOPS_CUT lines once past STOPS_KEPT."""
    with open(path, "a") as f:
        f.write(line)
    cut = kept_lines(read(path).splitlines())
    if cut is not None:
        atomic.write_text(path, "\n".join(cut) + "\n")


def kept_lines(lines: List[str]) -> Optional[List[str]]:
    """The stops log's lines once cut (its last STOPS_CUT, past STOPS_KEPT); None when it is kept whole."""
    return lines[-STOPS_CUT:] if len(lines) > STOPS_KEPT else None


def stop_said(what: str, pid: int, checkout: str, why: str) -> str:
    said = f"server pid {pid} of {checkout} vanished" if what == "vanished" else f"stopped the {what} of {checkout} (pid {pid})"
    return f"{said}: {why}"


def vanished_why(pid: int, root: str, stops: List[str], reaper: List[str], crashes: List[str]) -> Optional[str]:
    """Why the server `pid` of `root` ended, said from the stops log's last 200 lines (one naming it: None, its stop is
    recorded), the reaper logs' last two lines naming it, and the crash files and heap dumps found."""
    if any(f" pid={pid} checkout={root} " in line for line in stops[-200:]):
        return None
    hits = [line for line in reaper if re.search(r" pid=%d |killed [a-z -]+ pid %d " % (pid, pid), line)]
    found = "".join(line + " " for line in hits[-2:]) + "".join(path + " " for path in crashes)
    return "ended without sbt-warm stopping it; " + (found or "no reaper kill, crash file or heap dump names it")


def crash_files(pid: int, root: str) -> List[str]:
    """What a crashed server `pid` of `root` leaves: its hs_err files and the heap dumps under target/."""
    return existing([os.path.join(root, f"hs_err_pid{pid}.log"), *sorted(glob.glob(os.path.join(root, "target/oom-*"))),
                     os.path.join(os.path.expanduser("~"), f"hs_err_pid{pid}.log")])


@dataclass(frozen=True)
class Mark:
    """A registered checkout ($State/<key>.root): its prefix, the root it names, that root's real path ("" when gone),
    the server pid its .pid names, and how long ago it was last used (None: never)."""
    prefix: str
    root: str
    physical: str
    pid: Optional[int]
    unused: Optional[float]


def reaped(marks: List[Mark], idle_minutes: Optional[float]) -> Tuple[List[Mark], List[Mark]]:
    """The marks to reap: those whose checkout is gone, and (with `idle_minutes`) those unused for longer."""
    gone = [m for m in marks if not m.physical]
    idle = [m for m in marks if m.physical and idle_minutes is not None and stale(m.unused, idle_minutes)]
    return gone, idle


class Servers:
    def __init__(self, procs: ProcessTable, state: str, say: Callable[[str], None], sleep: Callable[[float], None],
                 now: Callable[[], datetime.datetime]) -> None:
        self.procs, self.state, self.say, self.sleep, self.now = procs, state, say, sleep, now
        self.stops_log = os.path.join(state, "stops.log")

    def pids(self, root: str) -> List[int]:
        """Every sbt server (sbt --client's: --detach-stdio) whose working directory is `root`, oldest first."""
        servers = [pid for pid, args in self.procs.matching(r"xsbt\.boot\.Boot|sbt-launch").items() if "--detach-stdio" in args]
        return sorted(pid for pid, cwd in self.procs.cwds(servers).items() if physical(cwd) == root)

    def pid(self, root: str) -> Optional[int]:
        pids = self.pids(root)
        return pids[-1] if pids else None

    def stopper(self) -> str:
        """This process and two parents, "pid:args <- ppid:args <- ..." (the stops log's by=)."""
        pid = os.getpid()
        out: List[str] = []
        for _ in range(3):
            out.append(f"{pid}:{(own_args() if pid == os.getpid() else self.procs.args(pid))[:100]}")
            pid = self.procs.parent(pid)
            if pid <= 1:
                break
        return " <- ".join(out)

    def record(self, what: str, pid: int, checkout: str, why: str) -> None:
        stamp = self.now().strftime("%Y-%m-%d %H:%M:%S")
        append_kept(self.stops_log, f'{stamp} {what} pid={pid} checkout={checkout} why="{why}" by={self.stopper()}\n')
        self.say(stop_said(what, pid, checkout, why))

    def stop(self, pid: int, checkout: str, why: str, kill: bool = False) -> bool:
        """The server `pid` of `checkout` signalled (TERM, or KILL), recorded; false when it could not be."""
        signum, name = (signal.SIGKILL, "SIGKILL") if kill else (signal.SIGTERM, "SIGTERM")
        if not self.procs.signal(pid, signum):
            return False
        self.record("server", pid, checkout, f"{why} ({name})")
        return True

    def await_none(self, root: str, seconds: int) -> None:
        for _ in range(seconds):
            if not self.pids(root):
                return
            self.sleep(1)

    def stop_all(self, root: str, why: str, killed_why: str, seconds: int = 10) -> bool:
        """Every server of `root` stopped (TERM, then KILL `seconds` later); whether one was."""
        stopped = self.stop_servers_of(root, why)
        self.await_none(root, seconds)
        for pid in self.pids(root):
            self.stop(pid, root, killed_why, kill=True)
        return stopped

    def dedupe(self, root: str) -> None:
        """At most ONE server per checkout: several are all stopped (2026-10-15: 69 leaked servers)."""
        pids = self.pids(root)
        if len(pids) <= 1:
            return
        self.say(f"{len(pids)} servers run in {root} ({' '.join(map(str, pids))}): stopping all, starting one")
        for pid in pids:
            self.stop(pid, root, f"one of {len(pids)} servers in one checkout")
        self.await_none(root, 10)
        for pid in self.pids(root):
            self.stop(pid, root, "one of several servers in one checkout, alive 10 s after SIGTERM", kill=True)
        remove(os.path.join(root, "project/target/active.json"))

    def stop_servers_of(self, root: str, why: str) -> bool:
        stopped = False
        for pid in self.pids(root):
            stopped = self.stop(pid, root, why) or stopped
        return stopped

    def keeper_pid(self, keep: str) -> Optional[int]:
        """The keeper `keep` names while its lock is held, once that pid is a keeper (up to 10 s: one just forked
        carries the call's command line until it has exec'd, Main #1259); None when the lock is free."""
        for _ in range(100):
            if not lock_busy(keep):
                return None
            pid = read(keep)
            if pid.isdigit() and "sbt-warm --keep" in self.procs.args(int(pid)):
                return int(pid)
            self.sleep(0.1)
        self.say(f"{keep} is held, but by no keeper in 10 s (pid {read(keep)}): left alone")
        return None

    def await_free(self, keep: str, tenths: int) -> bool:
        for _ in range(tenths):
            if not lock_busy(keep):
                return True
            self.sleep(0.1)
        return not lock_busy(keep)

    def stop_keeper(self, checkout: Checkout, why: str) -> None:
        """The checkout's keeper stopped with its process group, waiting for its lock: its JVM slot free on return."""
        keep = checkout.file(".keep.flock")
        pid = self.keeper_pid(keep)
        if pid is None:
            return
        if not self.procs.signal(pid, signal.SIGTERM, group=True):
            self.procs.signal(pid, signal.SIGTERM)
        where = read(checkout.file(".root")) or "?"
        if self.await_free(keep, 100):
            self.record("keeper", pid, where, why)
            return
        if not self.procs.signal(pid, signal.SIGKILL, group=True):
            self.procs.signal(pid, signal.SIGKILL)
        self.await_free(keep, 20)
        self.record("keeper", pid, where, f"{why} (SIGKILL: alive 10 s after SIGTERM)")

    def stop_checkout(self, checkout: Checkout, root: str, why: str) -> bool:
        """The checkout forgotten: its keeper and servers stopped, its records removed -- never its lock files."""
        self.stop_keeper(checkout, why)
        stopped = self.stop_servers_of(root, why)
        remove(*(checkout.file(s) for s in (".root", ".pid", ".used", ".env", ".build", ".serving")))
        return stopped

    def of_removed_checkout(self, pid: int) -> bool:
        """Whether `pid` is an sbt server whose checkout directory is gone (a pid file outlives its process)."""
        if "--detach-stdio" not in self.procs.args(pid):
            return False
        return not physical(self.procs.cwds([pid]).get(pid, ""))

    def reap(self, idle_minutes: Optional[float]) -> None:
        """The server of every registered checkout that is gone stopped (with `idle_minutes`, every one unused that
        long too)."""
        gone, idle = reaped(self.marks(), idle_minutes)
        for mark in gone:
            self.forget(mark)
        for mark in idle:
            checkout = Checkout(mark.physical, os.path.basename(mark.prefix), self.state)
            self.stop_checkout(checkout, checkout.root, f"idle past {idle_minutes:g} minutes (--reap)")

    def marks(self) -> List[Mark]:
        return [self.mark(path[: -len(".root")]) for path in sorted(glob.glob(os.path.join(self.state, "*.root")))]

    def mark(self, prefix: str) -> Mark:
        root, pid = read(prefix + ".root"), read(prefix + ".pid")
        return Mark(prefix, root, physical(root), int(pid) if pid.isdigit() else None, unused(prefix + ".used", self.now))

    def forget(self, mark: Mark) -> None:
        """A gone checkout's records removed, its server stopped first when one still runs there."""
        if mark.pid is not None and self.of_removed_checkout(mark.pid):
            self.stop(mark.pid, mark.root, "its checkout was removed (reap)")
        remove(*records(mark.prefix))

    def vanished(self, pid: int, root: str, reaper_logs: List[str]) -> None:
        """The server `pid` its keeper watched has ended: unless the stops log names its stop, a "vanished" line with
        what else might know (the JVM reaper's kill, a crash file, a heap dump)."""
        why = vanished_why(pid, root, read(self.stops_log).splitlines(), read_lines(reaper_logs), crash_files(pid, root))
        if why is not None:
            self.record("vanished", pid, root, why)


def unused(path: str, now: Callable[[], datetime.datetime]) -> Optional[float]:
    """Seconds since `path` was last modified; None when it cannot be read."""
    try:
        return now().timestamp() - os.stat(path).st_mtime
    except OSError:
        return None


def stale(age: Optional[float], minutes: float) -> bool:
    """Whether an age (seconds; None: unknown) is past `minutes` (`find -mmin +N`: whole minutes, rounded up)."""
    return age is not None and -(-age // 60) > minutes


def older_than(path: str, minutes: float, now: Callable[[], datetime.datetime]) -> bool:
    """Whether `path` was last modified more than `minutes` ago."""
    return stale(unused(path, now), minutes)
