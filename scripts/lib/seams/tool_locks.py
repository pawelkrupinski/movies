"""LOCKS, INJECTED (scripts/lib; CLAUDE.md, "Design rules": side effects at the leaves): a named lock one holder at a
time owns across processes, free the moment its holder ends however it ends. `Locks` holds every rule (a name this
holder already owns is taken again at once, a busy name is one ANOTHER holder owns, giving back what is not held is
nothing); a `LockTable` is only the boundary: `KernelLockFiles` (a kernel flock on `<directory>/<name>.flock`, the
holder's pid written in) or `InMemoryLockTable` (a set; two `Locks` over one table are two processes), held alike by
tool_locks_test.py's contract suite.

  locks.take(name) -> bool     whether this holder now owns `name` (never waits)
  locks.give(name)             `name` given back, when held
  locks.busy(name) -> bool     whether another holder owns `name`

The kernel lock itself (the JVM gate's THE LOCKS, which governor/jvm_gate.py uses and re-exports):
  FileLock(path, fd).take(pid[, wait]) / .give()   a kernel lock on `path`, held on `fd` (any free one when None); `wait`: for a busy one
  lock_busy(path)                          whether some process holds `path`'s lock
  held_now(path)                           a `with` that says whether it now holds `path`'s lock, for the block
  flock_now(fd, mode) / write_pid(path, pid)"""
from __future__ import annotations

import contextlib
import fcntl
import os
import random
from typing import Callable, Dict, Generator, Optional, Protocol, Set, Tuple

Release = Callable[[], None]


def flock_now(fd: int, mode: int) -> bool:
    """Whether the open file description on `fd` now holds the lock `mode` (never waiting)."""
    try:
        fcntl.flock(fd, mode | fcntl.LOCK_NB)
    except OSError:
        return False
    return True


@contextlib.contextmanager
def held_now(path: str) -> Generator[bool]:
    """Whether this block holds `path`'s kernel lock exclusively (never waiting; the file made when absent, its mtime
    untouched by the probe). The lock's own descriptor lives and dies with the block."""
    with open(path, "a") as lock:
        yield flock_now(lock.fileno(), fcntl.LOCK_EX)


def flock_wait(fd: int) -> None:
    """The lock on `fd` held, however long another holder keeps it."""
    fcntl.flock(fd, fcntl.LOCK_EX)


def lock_busy(path: str) -> bool:
    """Whether some process holds `path`'s kernel lock (a probe on a description of its own, never kept)."""
    if not os.path.exists(path):
        return False
    try:
        fd = os.open(path, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o644)
    except OSError:
        return False
    try:
        return not flock_now(fd, fcntl.LOCK_EX)
    finally:
        os.close(fd)


def write_pid(path: str, pid: Optional[int]) -> None:
    with open(path, "w") as f:
        f.write(f"{pid}\n" if pid is not None else "")


class FileLock:
    """A kernel lock on a file (the JVM gate's THE LOCKS): free the moment every holder of its descriptor has ended."""

    def __init__(self, path: str, fd: Optional[int] = None) -> None:
        self.path, self.want, self.fd = path, fd, -1

    @property
    def held(self) -> bool:
        return self.fd >= 0

    def take(self, pid: int, wait: bool = False) -> bool:
        """Whether this process now holds the lock (`pid` written in); false at once when another does, unless `wait`
        (then it waits for that holder, and the answer is true)."""
        try:
            fd = os.open(self.path, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o644)
        except OSError:
            return False
        if self.want is not None and fd != self.want:
            os.dup2(fd, self.want)
            os.close(fd)
            fd = self.want
        os.set_inheritable(fd, True)
        if wait:
            flock_wait(fd)
        elif not flock_now(fd, fcntl.LOCK_EX):
            os.close(fd)
            return False
        self.fd = fd
        write_pid(self.path, pid)
        return True

    def give(self) -> None:
        """The lock given back: the pid cleared, the descriptor closed."""
        if self.held:
            write_pid(self.path, None)
            self.close()

    def close(self) -> None:
        if self.held:
            os.close(self.fd)
            self.fd = -1


class GateFiles:
    """The JVM gate's lock files (governor/jvm_gate.py): the leaf that opens a ticket or slot file, so the gate only
    decides which and when. Every method is one effect over values handed in."""

    def ticket_file(self, directory: str, pid: int) -> Tuple[int, str]:
        """A new ticket file in `directory` (made when absent), opened for a governor to lock: its descriptor and path."""
        os.makedirs(directory, exist_ok=True)
        path = os.path.join(directory, f"t-{pid}-{random.randrange(10 ** 9)}.lock")
        return os.open(path, os.O_WRONLY | os.O_APPEND | os.O_CREAT, 0o644), path

    def ticket_on(self, directory: str, pid: int, fd: int) -> FileLock:
        """A new ticket file, its descriptor moved onto `fd`: the lock a governor admits."""
        opened, path = self.ticket_file(directory, pid)
        os.dup2(opened, fd)
        os.close(opened)
        return self.adopted(path, fd)

    def adopted(self, path: str, fd: int) -> FileLock:
        """The lock on `path` that descriptor `fd` already holds open."""
        lock = FileLock(path, fd)
        lock.fd = fd
        return lock

    def first_free(self, directory: str, count: int, fd: int, pid: int) -> Optional[FileLock]:
        """The first of the slot files `1.flock` .. `<count>.flock` of `directory` this process now holds on `fd`
        (never waiting), None when every one is held."""
        os.makedirs(directory, exist_ok=True)
        for n in range(1, count + 1):
            lock = FileLock(os.path.join(directory, f"{n}.flock"), fd)
            if lock.take(pid):
                return lock
        return None


class LockTable(Protocol):
    def hold(self, name: str) -> Optional[Release]: ...

    def busy(self, name: str) -> bool: ...


class KernelLockFiles:
    """The real table: one kernel-locked file a name, in a directory made by the first hold (a busy() alone writes
    nothing)."""

    def __init__(self, directory: str, pid: int) -> None:
        self.directory, self.pid = directory, pid

    @staticmethod
    def at(directory: str) -> "KernelLockFiles":
        return KernelLockFiles(directory, os.getpid())

    def path(self, name: str) -> str:
        return os.path.join(self.directory, name + ".flock")

    def hold(self, name: str) -> Optional[Release]:
        os.makedirs(self.directory, exist_ok=True)
        lock = FileLock(self.path(name))
        return lock.give if lock.take(self.pid) else None

    def busy(self, name: str) -> bool:
        return lock_busy(self.path(name))


class InMemoryLockTable:
    def __init__(self) -> None:
        self.held: Set[str] = set()

    def hold(self, name: str) -> Optional[Release]:
        if name in self.held:
            return None
        self.held.add(name)
        return lambda: self.held.discard(name)

    def busy(self, name: str) -> bool:
        return name in self.held


class Locks:
    """One holder's locks over a table: what it owns, and the rules every table shares."""

    def __init__(self, table: LockTable) -> None:
        self.table = table
        self.mine: Dict[str, Release] = {}

    def take(self, name: str) -> bool:
        if name in self.mine:
            return True
        release = self.table.hold(name)
        if release is None:
            return False
        self.mine[name] = release
        return True

    def give(self, name: str) -> None:
        release = self.mine.pop(name, None)
        if release is not None:
            release()

    def busy(self, name: str) -> bool:
        return name not in self.mine and self.table.busy(name)
