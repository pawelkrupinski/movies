"""THE KEEPER of a kept JVM (sbt-warm's server, identity-slice's and identity-what-if's --serve JVM): a process started
beside the JVM with the JVM slot's descriptor open (JvmGate.keeper_start hands the slot off to it), which holds that slot
for the JVM's whole life, idle or not -- taking one as soon as one is free when it started without -- and ends once the
JVM has (its idle exit, a stop, a crash), which frees the slot. Started the moment the JVM's process is, it may find it
still the shell about to exec java (no <pattern> in its command line yet), so that pid counts as the JVM until it has
been seen as one; after that, until it reads as another process. A poll that reads no command line of a live pid is
neither: mid-exec Linux shows it as `[comm]` (the new image has no arguments yet), macOS as `(comm)`, and a `ps` that
could not run says nothing (2026-12-10, and 11-28, 11-29: a poll inside the exec ended the keeper while its JVM ran).

  sight(args, pattern)                         what one poll's command line says: Sight
  keep(gate, pid, pattern, say, poll)          the loop: returns when the JVM `pid` is gone"""
from __future__ import annotations

import enum
import os
import re
from typing import Callable, Protocol

from processes import machine


class Slots(Protocol):
    """The gate a keeper polls (JvmGate): the slot it holds, and a free one taken."""
    slot: str

    def take_if_free(self) -> bool: ...


class Sight(enum.Enum):
    THE_JVM = "its command line names the JVM's pattern"
    ANOTHER = "a command line without it: the shell still starting it, a pid reused, or the JVM dead and unreaped"
    UNREADABLE = "no command line to read: the process mid-exec, or ps could not run"


def sight(args: str, pattern: str) -> Sight:
    if re.search(pattern, args):
        return Sight.THE_JVM
    bare = args.strip()
    if not bare or (bare[0], bare[-1]) in (("[", "]"), ("(", ")")):
        return Sight.UNREADABLE
    return Sight.ANOTHER


def command_line(pid: int) -> str:
    """The process's command line (`ps -o args=`), empty when it is gone."""
    return machine.ps("-o", "args=", "-p", str(pid)).strip()


def keep(gate: Slots, pid: int, pattern: str, say: Callable[[str], None], poll: float,
         sleep: Callable[[float], None] = machine.sleep, alive: Callable[[int], bool] = machine.alive,
         args_of: Callable[[int], str] = command_line) -> None:
    seen = False
    while alive(pid):
        seen_now = sight(args_of(pid), pattern)
        if seen and seen_now is Sight.ANOTHER:
            break
        seen = seen or seen_now is Sight.THE_JVM
        if gate.take_if_free():
            say(f"took JVM slot {os.path.basename(gate.slot)}")
        sleep(poll)
