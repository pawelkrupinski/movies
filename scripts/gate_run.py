"""THE GATE RUN AS A WRAPPER (scripts/gov-run, scripts/jvm-gate, scripts/gov-parallel; scripts/lib/governor holds the gate itself): the composition root's one gate
and a command run as a CHILD that holds the gate's descriptors while it lives. A ticket, slot or lock is held on a
descriptor by the wrapper and inherited by the command and everything it starts, so it is given back the moment they have
all ended -- killed or not -- and never by a shell that sourced a library. Every Python tool builds the gate here.

  compose_gate(env)               the JvmGate over the real machine: its governor, memory gate and slot directory
  run_child(tool, command, keep, env)  the command as a child holding descriptor 7 (when open) and the `keep` descriptors, this
                                  process's stdin, its `env` (default: this process's), a TERM, INT or HUP passed on to it: its status as a shell reports it
  exec_command(tool, command)     this process becomes the command (no ticket of its own to hold)
  exit_status(code)               a child's status as a shell reports it: 128 + the signal that ended it"""
from __future__ import annotations

import os
import platform
import signal
import sys
from typing import Dict, MutableMapping, NoReturn, Optional, Sequence

from governor.jvm_gate import SLOT_FD, Governor, Host, JvmGate, SubprocessCommands, descriptor_open
from governor.jvm_memory import Clock, MemoryGate, SlotWait
from processes import machine
import tool_git

NOT_FOUND, NOT_EXECUTABLE = 127, 126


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


def not_run(tool: str, command: Sequence[str], error: OSError) -> int:
    """A command that could not be started, as a shell says it: 127 not found, 126 not executable."""
    missing = isinstance(error, FileNotFoundError)
    print(f"{tool}: {command[0]}: {'command not found' if missing else 'Permission denied'}", file=sys.stderr)
    return NOT_FOUND if missing else NOT_EXECUTABLE


def exit_status(code: int) -> int:
    """A child's exit status as a shell reports it: 128 + the signal that ended it."""
    return 128 - code if code < 0 else code


def run_child(tool: str, command: Sequence[str], keep: Sequence[int] = (),
              env: Optional[MutableMapping[str, str]] = None) -> int:
    """The command as a child holding descriptor 7 (when this process has it open) and `keep`, and this process's stdin,
    a TERM, INT or HUP passed on to it; `env` its environment (this process's by default)."""
    held = tuple(fd for fd in (SLOT_FD, *keep) if descriptor_open(fd))
    try:
        child = machine.spawn(command, machine.Ran(env=env, pass_fds=held), stdin=None)
    except OSError as error:
        return not_run(tool, command, error)
    machine.forward_signals(child.pid, (signal.SIGTERM, signal.SIGINT, signal.SIGHUP))
    return exit_status(child.wait())


def exec_command(tool: str, command: Sequence[str]) -> int:
    try:
        machine.replace(command)
    except OSError as error:
        return not_run(tool, command, error)
    return 0


JVM_GATE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "jvm-gate")


def run_holding(tool: str, gate: JvmGate, held: bool, command: Sequence[str]) -> int:
    """The command under the ticket this process now `held`, given back after; with none, this process becomes it."""
    if not held:
        return exec_command(tool, command)
    try:
        return run_child(tool, command)
    finally:
        gate.release()


def become_keeper(pid: str, pattern: str, tool: str, env: Dict[str, str], says: bool = False) -> NoReturn:
    """THE KEEPER of the kept JVM `pid` (`--keep-served <pid>`, started with the JVM slot's descriptor open): this process
    becomes `jvm-gate keeper`, holding that slot for the JVM's whole life and ending once the JVM has. Its command line
    keeps `--keep-served <pid>`; `says`: its log names the JVM it keeps, the slot it holds and when that JVM is gone."""
    argv = [JVM_GATE, "keeper", pid, pattern, "--tool", tool, *(["--says"] if says else []), "--keep-served", pid]
    os.execvpe(argv[0], argv, env)


EX_USAGE = 64


def usage_text(doc: str, ends_before: str) -> str:
    """A tool's usage: its header after the first paragraph, up to the line starting `ends_before`."""
    return doc.split("\n\n", 1)[1].split(ends_before)[0].strip("\n") + "\n"


def refused(usage: str) -> int:
    """A line that is no call: the usage on stderr, the usage status."""
    print(usage, end="", file=sys.stderr)
    return EX_USAGE
