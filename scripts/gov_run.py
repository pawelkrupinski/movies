#!/usr/bin/env python3
"""The governor for one command: <command> run under a governor ticket (scripts/jvm-gate.sh gov_hold, `agentctl gov`,
~/bin/AGENTCTL.md "gov"), so a heavy job that is no tool's JVM waits while the laptop is starved and starts by itself
once there is room (the owner, 2026-11-19: "if cpu is starved then pause until we have enough resources and resume
when we have too much").

  scripts/gov-run [--class C] --job J [--cores N] [--mem GB] [--label L] -- <command...>

  --job J     what the ticket is charged as (script-tests, page-tests, backtest, mirror-seed, ...)
  --cores N   the cores it is charged (default: the governor's figure for J)
  --mem GB    the memory it is expected to take (default 1)
  --class C   red | check | agent | measure (default: the gate's gov_class -- KINOWO_GOV_CLASS, a red fixer's
              checkout red, else agent)
  --label L   the ticket's label in `agentctl gov status` (default: J)

The wait is the governor's own (`gov admit` blocks; nothing polls here). Then <command> runs holding the ticket on
descriptor 7 -- given back when it and every child still holding the descriptor have ended -- and a gated tool it runs
rides that ticket (KINOWO_JVM_SLOT_HELD), never waiting on its own parent. No ticket, <command> run at once: off the
Mac (Linux CI), with KINOWO_GOVERNOR=0, without ~/bin/agentctl ($KINOWO_GOVERNOR_BIN), riding a parent's ticket,
under KINOWO_GOV_CPU_HELD (a pre-commit check's hook: its ticket is charged its cores) -- and when the governor fails
(warned). THE TICKET'S MEASURED CPU: under a ticket of its own <command> is run as a child and its whole process tree's
CPU (node, npm, Docker's client, every pool worker) is recorded for <job> when it ends (`gov usage`), so the charge
follows what the job really used; no ticket of its own, it is exec'd. A process started to OUTLIVE <command> is started
with descriptor 7 closed (`7>&-`), or it holds the ticket.
Exit: <command>'s; 64 usage. The gate is scripts/lib/governor/jvm_gate.py (the Python side of scripts/jvm-gate.sh).
Tests: scripts/gov_run_test.py."""
from __future__ import annotations

import os
import platform
import signal
import sys
from dataclasses import dataclass, field
from typing import Dict, List, MutableMapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from governor.jvm_gate import SLOT_FD, Governor, Host, JvmGate, SubprocessCommands  # noqa: E402
from governor.jvm_memory import Clock, MemoryGate, SlotWait  # noqa: E402
from processes import machine  # noqa: E402
import tool_git  # noqa: E402

TOOL = "gov-run"
EX_USAGE, NOT_FOUND, NOT_EXECUTABLE = 64, 127, 126
VALUED = ("--class", "--job", "--cores", "--mem", "--label")


def usage() -> str:
    body = (__doc__ or "").split("\nThe wait is the governor's own")[0]
    return body.split("\n\n", 1)[1].lstrip("\n").rstrip("\n") + "\n"


@dataclass
class Call:
    job: str = ""
    cores: str = ""
    mem: str = "1"
    label: str = ""
    as_class: str = ""
    command: List[str] = field(default_factory=lambda: [])


def read_values(argv: Sequence[str]) -> Optional[Tuple[Dict[str, str], List[str]]]:
    """The valued options and the command after `--`; None for an option it does not know or one with no value."""
    values: Dict[str, str] = {}
    for i in range(0, len(argv), 2):
        if argv[i] == "--":
            return values, list(argv[i + 1:])
        if argv[i] not in VALUED:
            print(f"gov-run: unknown argument {argv[i]}" if argv[i] not in ("-h", "--help") else "", end="", file=sys.stderr)
            return None
        if i + 1 >= len(argv):
            return None
        values[argv[i]] = argv[i + 1]
    return values, []


def parse(argv: Sequence[str]) -> Optional[Call]:
    """The call, or None when the line is not one (its usage said on stderr)."""
    read = read_values(argv)
    if read is None:
        return None
    values, command = read
    call = Call(values.get("--job", ""), values.get("--cores", ""), values.get("--mem", "1"), values.get("--label", ""),
                values.get("--class", ""), command)
    return call if call.job and call.command else None


def toplevel(git: tool_git.Git, directory: str) -> str:
    """The checkout this runs in: the repository's top level, else the directory itself."""
    return git.line("rev-parse", "--show-toplevel") or directory


def compose_gate(env: MutableMapping[str, str]) -> JvmGate:
    """THE GOVERNOR's ticket and the JVM slots: the composition root's one gate (the same one every Python tool builds)."""
    home, directory, system = machine.home(), machine.working_directory(), platform.system()
    say = lambda text: print(text, file=sys.stderr, flush=True)  # noqa: E731
    git = tool_git.Git(tool_git.shared_runner(), env, directory)
    host = Host(env, machine.own_pid(), system, home, lambda: toplevel(git, directory), say)
    governor = Governor(host, SubprocessCommands())
    memory = MemoryGate(env, Clock(machine.sleep), say, lambda: governor.bin() is not None, system)
    slots = os.path.join(env.get("KINOWO_IDENTITY_CACHE") or os.path.join(home, ".cache/kinowo-identity"), "jvm-slots")
    return JvmGate(host, governor, memory, SlotWait(memory, slots), slots)


def not_run(command: Sequence[str], error: OSError) -> int:
    """A command that could not be started, as a shell says it: 127 not found, 126 not executable."""
    missing = isinstance(error, FileNotFoundError)
    print(f"gov-run: {command[0]}: {'command not found' if missing else 'Permission denied'}", file=sys.stderr)
    return NOT_FOUND if missing else NOT_EXECUTABLE


def exit_status(code: int) -> int:
    """A child's exit status as a shell reports it: 128 + the signal that ended it."""
    return 128 - code if code < 0 else code


def run_child(command: Sequence[str]) -> int:
    """The command as a child holding descriptor 7 and this process's stdin, a TERM, INT or HUP passed on to it."""
    try:
        child = machine.spawn(command, machine.Ran(pass_fds=(SLOT_FD,)), stdin=None)
    except OSError as error:
        return not_run(command, error)
    machine.forward_signals(child.pid, (signal.SIGTERM, signal.SIGINT, signal.SIGHUP))
    return exit_status(child.wait())


def exec_command(command: Sequence[str]) -> int:
    try:
        machine.replace(command)
    except OSError as error:
        return not_run(command, error)
    return 0


def main(argv: Sequence[str], env: MutableMapping[str, str]) -> int:
    call = parse(argv)
    if call is None:
        print(usage(), end="", file=sys.stderr)
        return EX_USAGE
    gate = compose_gate(env)
    if not gate.hold(call.label or call.job, call.job, call.cores, call.mem, call.as_class):
        return exec_command(call.command)
    try:
        return run_child(call.command)
    finally:
        gate.release()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
