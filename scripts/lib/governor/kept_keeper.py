"""THE KEEPER of a kept JVM (sbt-warm's server, identity-slice's and identity-what-if's --serve JVM): a process started
beside the JVM with the JVM slot's descriptor open (JvmGate.keeper_start hands the slot off to it), which holds that slot
for the JVM's whole life, idle or not -- taking one as soon as one is free when it started without -- and ends once the
JVM has (its idle exit, a stop, a crash), which frees the slot. Started the moment the JVM's process is, it may find it
still the shell about to exec java (no <pattern> in its command line yet), so that pid counts as the JVM until it has
been seen as one; after that, only while it still is.

  keep(gate, pid, pattern, tool, say, poll)    the loop: returns when the JVM `pid` is gone"""
from __future__ import annotations

import os
import re
from typing import Callable

from governor.jvm_gate import JvmGate
from processes import machine


def command_line(pid: int) -> str:
    """The process's command line (`ps -o args=`), empty when it is gone."""
    return machine.ps("-o", "args=", "-p", str(pid)).strip()


def keep(gate: JvmGate, pid: int, pattern: str, say: Callable[[str], None], poll: float,
         sleep: Callable[[float], None] = machine.sleep, alive: Callable[[int], bool] = machine.alive,
         args_of: Callable[[int], str] = command_line) -> None:
    seen = False
    while alive(pid):
        if re.search(pattern, args_of(pid)):
            seen = True
        elif seen:
            break
        if gate.take_if_free():
            say(f"took JVM slot {os.path.basename(gate.slot)}")
        sleep(poll)
