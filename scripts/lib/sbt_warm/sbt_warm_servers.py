"""scripts/sbt-warm's servers and keepers (its header: ONE SERVER, THE STOPS LOG, ONE KEEPER PER CHECKOUT): finding a
checkout's sbt servers by their working directory, stopping them and their keeper by pid -- never `sbt --client
shutdown`, which reaches whatever server active.json names --, and recording every stop in $State/stops.log."""
from __future__ import annotations

import contextlib
import datetime
import os
import re
import signal
import sys
from dataclasses import dataclass
from typing import Callable, Dict, List, Optional, Protocol, Tuple

from processes import machine
import ps_table
from seams.tool_files import Files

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
    its long executable path, which the stops log's 100 characters would keep alone; the script's path is as long in a
    checkout deep in a temp directory (2026-12-24: the cut ended it before its arguments), so both are named by their file."""
    return shell_args(sys.executable, sys.argv)


def shell_args(executable: str, argv: List[str]) -> str:
    """"<interpreter> <script> <args>" with the interpreter and the script named by their file, not their path."""
    return " ".join([os.path.basename(executable), *(os.path.basename(a) if i == 0 else a for i, a in enumerate(argv))])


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


def crash_candidates(pid: int, root: str, heap_dumps: List[str], home: str) -> List[str]:
    """Where a crashed server `pid` of `root` may leave its hs_err file and heap dumps (`heap_dumps`: target/oom-*)."""
    return [os.path.join(root, f"hs_err_pid{pid}.log"), *sorted(os.path.join(root, "target", n) for n in heap_dumps),
            os.path.join(home, f"hs_err_pid{pid}.log")]


def is_heap_dump(name: str) -> bool:
    return name.startswith("oom-")


def record_names(names: List[str], key: str) -> List[str]:
    """The files of a checkout among a state directory's names: <key>.*"""
    return [n for n in names if n.startswith(key + ".")]


def root_keys(names: List[str]) -> List[str]:
    """The checkout keys a state directory registers: <key>.root, sorted."""
    return sorted(n[: -len(".root")] for n in names if n.endswith(".root"))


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
                 now: Callable[[], datetime.datetime], files: Files, lock_busy: Callable[[str], bool], home: str) -> None:
        self.procs, self.state, self.say, self.sleep, self.now = procs, state, say, sleep, now
        self.files, self.lock_busy, self.home = files, lock_busy, home  # the disk, the kernel-lock probe, where hs_err lands
        self.stops_log = os.path.join(state, "stops.log")

    def text(self, path: str) -> str:
        """A record's text, stripped; "" when it cannot be read."""
        try:
            return self.files.read_text(path).strip()
        except OSError:
            return ""

    def physical(self, path: str) -> str:
        return self.files.physical(path)

    def write(self, path: str, text: str) -> None:
        """A record made whole: `text` and a newline."""
        self.files.write_text(path, text + "\n")

    def append(self, path: str, line: str) -> None:
        self.files.append_text(path, line + "\n")

    def touch(self, path: str) -> None:
        """The file made when there is none, its modification time now."""
        self.files.append_text(path, "")
        self.files.touch(path)

    def runnable(self, path: str) -> bool:
        return machine.is_executable(path)

    def older_than(self, path: str, minutes: float) -> bool:
        """Whether `path` was last modified more than `minutes` ago."""
        return stale(self.unused(path), minutes)

    def append_kept(self, line: str) -> None:
        """`line` appended to the stops log, which is cut to its last STOPS_CUT lines once past STOPS_KEPT."""
        self.files.append_text(self.stops_log, line)
        cut = kept_lines(self.text(self.stops_log).splitlines())
        if cut is not None:
            self.files.replace_text(self.stops_log, "\n".join(cut) + "\n")

    def pids(self, root: str) -> List[int]:
        """Every sbt server (sbt --client's: --detach-stdio) whose working directory is `root`, oldest first."""
        servers = [pid for pid, args in self.procs.matching(r"xsbt\.boot\.Boot|sbt-launch").items() if "--detach-stdio" in args]
        return sorted(pid for pid, cwd in self.procs.cwds(servers).items() if self.physical(cwd) == root)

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
        self.append_kept(f'{stamp} {what} pid={pid} checkout={checkout} why="{why}" by={self.stopper()}\n')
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
        self.files.remove(os.path.join(root, "project/target/active.json"))

    def stop_servers_of(self, root: str, why: str) -> bool:
        stopped = False
        for pid in self.pids(root):
            stopped = self.stop(pid, root, why) or stopped
        return stopped

    def keeper_pid(self, keep: str) -> Optional[int]:
        """The keeper `keep` names while its lock is held, once that pid is a keeper (up to 10 s: one just forked
        carries the call's command line until it has exec'd, Main #1259); None when the lock is free."""
        for _ in range(100):
            if not self.lock_busy(keep):
                return None
            pid = self.text(keep)
            if pid.isdigit() and "sbt-warm --keep" in self.procs.args(int(pid)):
                return int(pid)
            self.sleep(0.1)
        self.say(f"{keep} is held, but by no keeper in 10 s (pid {self.text(keep)}): left alone")
        return None

    def await_free(self, keep: str, tenths: int) -> bool:
        for _ in range(tenths):
            if not self.lock_busy(keep):
                return True
            self.sleep(0.1)
        return not self.lock_busy(keep)

    def stop_keeper(self, checkout: Checkout, why: str) -> None:
        """The checkout's keeper stopped with its process group, waiting for its lock: its JVM slot free on return."""
        keep = checkout.file(".keep.flock")
        pid = self.keeper_pid(keep)
        if pid is None:
            return
        if not self.procs.signal(pid, signal.SIGTERM, group=True):
            self.procs.signal(pid, signal.SIGTERM)
        where = self.text(checkout.file(".root")) or "?"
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
        self.remove(*(checkout.file(s) for s in (".root", ".pid", ".used", ".env", ".build", ".serving")))
        return stopped

    def remove(self, *paths: str) -> None:
        for path in paths:
            with contextlib.suppress(OSError):
                self.files.remove(path)

    def of_removed_checkout(self, pid: int) -> bool:
        """Whether `pid` is an sbt server whose checkout directory is gone (a pid file outlives its process)."""
        if "--detach-stdio" not in self.procs.args(pid):
            return False
        return not self.physical(self.procs.cwds([pid]).get(pid, ""))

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
        return [self.mark(os.path.join(self.state, key)) for key in root_keys(self.files.list(self.state))]

    def mark(self, prefix: str) -> Mark:
        root, pid = self.text(prefix + ".root"), self.text(prefix + ".pid")
        return Mark(prefix, root, self.physical(root), int(pid) if pid.isdigit() else None, self.unused(prefix + ".used"))

    def forget(self, mark: Mark) -> None:
        """A gone checkout's records removed, its server stopped first when one still runs there."""
        if mark.pid is not None and self.of_removed_checkout(mark.pid):
            self.stop(mark.pid, mark.root, "its checkout was removed (reap)")
        self.remove(*(os.path.join(self.state, n) for n in record_names(self.files.list(self.state), os.path.basename(mark.prefix))))

    def vanished(self, pid: int, root: str, reaper_logs: List[str]) -> None:
        """The server `pid` its keeper watched has ended: unless the stops log names its stop, a "vanished" line with
        what else might know (the JVM reaper's kill, a crash file, a heap dump)."""
        reaper = [line for path in reaper_logs for line in self.text(path).splitlines()]
        why = vanished_why(pid, root, self.text(self.stops_log).splitlines(), reaper, self.crashes(pid, root))
        if why is not None:
            self.record("vanished", pid, root, why)


    def crashes(self, pid: int, root: str) -> List[str]:
        """What a crashed server `pid` of `root` left: its hs_err files and the heap dumps under target/."""
        try:
            dumps = list(filter(is_heap_dump, self.files.list(os.path.join(root, "target"))))
        except OSError:
            dumps = []
        return list(filter(self.files.exists, crash_candidates(pid, root, dumps, self.home)))

    def unused(self, path: str) -> Optional[float]:
        """Seconds since `path` was last modified; None when it cannot be read."""
        try:
            return self.now().timestamp() - self.files.mtime(path)
        except OSError:
            return None


def stale(age: Optional[float], minutes: float) -> bool:
    """Whether an age (seconds; None: unknown) is past `minutes` (`find -mmin +N`: whole minutes, rounded up)."""
    return age is not None and -(-age // 60) > minutes
