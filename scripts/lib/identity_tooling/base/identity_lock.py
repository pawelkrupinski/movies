"""THE MACHINE-WIDE LOCK OF A DOWNLOAD, A LAYOUT OR A COMPILE (scripts/lib; scripts/identity-tools's identity_locked): one
agent at a time runs under a name in the shared cache, on the JVM gate's kernel lock (jvm_gate.FileLock), so it is free
the moment its holder has gone, killed or not. A live holder is waited for at most KINOWO_IDENTITY_LOCK_WAIT seconds
(3600), then this fails naming the lock and its holder.

  with Locks(ctx).held("tree-<sha>"):   the lock file is <cache>/locks/<name>.flock, naming this process while it is held"""
from __future__ import annotations

import contextlib
import os
from typing import Callable, Generator, NamedTuple

from processes import machine
from identity_tooling.base.identity_context import Context, Failed
from governor.jvm_gate import FileLock

POLL = 2          # seconds between two tries
REMINDER = 60     # seconds between two "waiting" lines


class WaitStep(NamedTuple):
    """What a failed try at a lock says (nothing between reminders) and whether the wait is over."""
    text: str
    give_up: bool


def holder_of(pid_file_text: str) -> str:
    """The pid a lock file names; ? when it names none."""
    return pid_file_text.strip() or "?"


def wait_step(waited: int, limit: int, name: str, holder: str, path: str) -> WaitStep:
    """The line for `waited` seconds into the wait, and whether it is past `limit`."""
    if waited >= limit:
        return WaitStep(f"gave up after {waited}s waiting for {name} (held by pid {holder}; {path})", True)
    if waited % REMINDER == 0:
        return WaitStep(f"waiting for another agent's {name} (pid {holder})", False)
    return WaitStep("", False)


class Locks:
    def __init__(self, ctx: Context, sleep: Callable[[float], None] = machine.sleep) -> None:
        self.ctx = ctx
        self.sleep = sleep

    @contextlib.contextmanager
    def held(self, name: str) -> Generator[None, None, None]:
        directory = os.path.join(self.ctx.cache, "locks")
        self.ctx.files.make_directories(directory)
        path = os.path.join(directory, name + ".flock")
        lock = FileLock(path)
        self.wait_for(lock, name)
        try:
            yield
        finally:
            lock.give()

    def wait_for(self, lock: FileLock, name: str) -> None:
        waited = 0
        while not lock.take(machine.own_pid()):
            waited = self.wait_round(lock, name, waited)

    def wait_round(self, lock: FileLock, name: str, waited: int) -> int:
        """One failed try: what to say of the wait (giving up past the bound), a pause; the seconds waited so far."""
        holder = holder_of(self.ctx.files.read_text_or(lock.path, ""))
        step = wait_step(waited, self.ctx.lock_wait, name, holder, lock.path)
        self.say(step.text)
        self.give_up_when(step.give_up)
        self.sleep(POLL)
        return waited + POLL

    def say(self, text: str) -> None:
        if text:
            self.ctx.log(text)

    def give_up_when(self, give_up: bool) -> None:
        if give_up:
            raise Failed(1)
