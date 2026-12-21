#!/usr/bin/env python3
# Purpose: Runs a workflow step's own script as a process group it can end, and reaps what a timed-out step left (scripts/ci/bounded-step.sh's logic)
"""THE LOGIC BEHIND scripts/ci/bounded-step.sh (read that file for what a step does and why): the sourced shell stub hands
its step to `run`, and the `if: always()` reap step runs `reap`. Standard library and scripts/lib only.

  bounded_step.py run [--errexit] [--pipefail] -- <script> [args...]
      Ends what an earlier bounded step left (`reap`), then runs <script> again, under bash with the options the step's
      shell had, in a process group of its own marked BOUNDED_STEP=<id> in its environment, and records the group under
      $RUNNER_TEMP/bounded-steps/<id>. A TERM, INT or HUP this process gets ends the whole group (TERM), and a group that
      ignores it is killed after $BOUNDED_STEP_GRACE seconds (30). The record is removed when the script ends; its exit
      status is this one's. Exit 1 when what an earlier step left survived KILL.
  bounded_step.py reap
      Ends every recorded group, and every process whose environment carries a recorded id (a daemon that left its group,
      e.g. an sbt server): TERM, then KILL after 10 s; prints each one. Exit 0 whether or not there was one; 1 when one
      survived KILL."""
from __future__ import annotations

import os
import queue
import random
import signal
import subprocess
import sys
from dataclasses import dataclass
from typing import Dict, List, Mapping, Optional, Protocol, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from processes import machine, tool_bounded  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402

TERM_PASSES = 100   # a tenth of a second each: ten seconds for TERM to do it
KILL_PASSES = 50
PASS_SECONDS = 0.1
CLEAN_LOOKS = 2     # gone only after two clean looks in a row, a pass apart: one can fall inside an exec
DEFAULT_GRACE = 30.0
ENDING = (signal.SIGTERM, signal.SIGINT, signal.SIGHUP)


@dataclass(frozen=True)
class Target:
    """What the reap watches for to be gone: a whole process group, or one process."""
    pid: int
    group: bool


class Processes(Protocol):
    def send(self, target: Target, signum: int) -> bool:
        ...

    def alive(self, target: Target) -> bool:
        ...

    def marked(self, step_id: str) -> List[int]:
        ...

    def group_of(self, pid: int) -> Optional[int]:
        ...

    def sleep(self, seconds: float) -> None:
        ...


class LiveProcesses:
    """The machine's processes: signals by pid or group, /proc's environments, the clock's sleep."""

    def __init__(self, own: int) -> None:
        self.own = own

    def send(self, target: Target, signum: int) -> bool:
        return machine.send(target.pid, signum, group=target.group)

    def alive(self, target: Target) -> bool:
        return machine.group_alive(target.pid) if target.group else machine.alive(target.pid)

    def marked(self, step_id: str) -> List[int]:
        return marked_pids(machine.environments(), step_id, self.own)

    def group_of(self, pid: int) -> Optional[int]:
        return machine.group_of(pid)

    def sleep(self, seconds: float) -> None:
        machine.sleep(seconds)


def steps_directory(env: Mapping[str, str]) -> str:
    return os.path.join(env.get("RUNNER_TEMP") or env.get("TMPDIR") or "/tmp", "bounded-steps")


def marked_pids(environments: Mapping[int, bytes], step_id: str, own: int) -> List[int]:
    """The pids (never `own`) whose environment carries BOUNDED_STEP=<id> as an entry of its own."""
    mark = f"BOUNDED_STEP={step_id}".encode()
    return sorted(pid for pid, block in environments.items() if pid != own and mark in block.split(b"\0"))


def parse_record(text: str) -> Tuple[str, str]:
    """(process group id, what ran) of a record's first line: `<pgid> <script>`."""
    parts = (text.splitlines() or [""])[0].split(None, 1)
    return (parts[0] if parts else "", parts[1].strip() if len(parts) > 1 else "")


def warning(what: str, pgid: str) -> str:
    return f"::warning::ending what a timed-out step left running ({what or 'a bounded step'}, process group {pgid})"


def new_id(now: float, pid: int, roll: int) -> str:
    return f"{int(now)}-{pid}-{roll}"


@dataclass(frozen=True)
class Ending:
    """Where the end of a running step has got: when its group is killed (None: nothing asked it to end yet), and whether it was."""
    deadline: Optional[float] = None
    killed: bool = False


def next_ending(state: Ending, signalled: bool, now: float, grace: float) -> Tuple[Ending, List[int]]:
    """The ending after a look, and the signals to send the group: TERM on a signal, KILL once the grace has run out."""
    sends: List[int] = [signal.SIGTERM] if signalled else []
    deadline = now + grace if signalled and state.deadline is None else state.deadline
    if deadline is not None and now >= deadline and not state.killed:
        return Ending(deadline, True), [*sends, signal.SIGKILL]
    return Ending(deadline, state.killed), sends


class Reaper:
    """Ends what the recorded steps left: their groups, and every process marked with their ids. A process is signalled
    with a signal once: a second TERM microseconds after the first reaches a shell before its trap has taken hold (bash
    dies of it), and what the group's TERM reached is not signalled again."""

    def __init__(self, processes: Processes, files: Files, directory: str) -> None:
        self.processes, self.files, self.directory = processes, files, directory
        self.ids: List[str] = []
        self.targets: List[Target] = []
        self.signalled: Dict[int, Set[int]] = {signal.SIGTERM: set(), signal.SIGKILL: set()}

    def records(self) -> List[str]:
        """The names of the recorded steps: the files of the directory, in order."""
        names = self.files.list(self.directory) if self.files.is_dir(self.directory) else []
        return [name for name in names if self.files.is_file(f"{self.directory}/{name}")]

    def mark_ended(self, step_id: str, signum: int, reached_by: Optional[int] = None) -> bool:
        """`signum` to each process marked with `step_id` that has not had it (those in group `reached_by` already did,
        with the group's), all watched from now on; whether there was one."""
        fresh = [pid for pid in self.processes.marked(step_id) if pid not in self.signalled[signum]]
        for pid in fresh:
            self.signalled[signum].add(pid)
            if reached_by is None or self.processes.group_of(pid) != reached_by:
                self.processes.send(Target(pid, False), signum)
            self.targets.append(Target(pid, False))
        return bool(fresh)

    def end_record(self, name: str) -> List[str]:
        """TERM to one record's group and marked processes; the warning lines it earns."""
        pgid, what = parse_record(self.files.read_text_or(f"{self.directory}/{name}", ""))
        self.ids.append(name)
        group = Target(int(pgid), True) if pgid.isdigit() else None
        ended = group is not None and self.processes.alive(group) and self.processes.send(group, signal.SIGTERM)
        ended = self.mark_ended(name, signal.SIGTERM, group.pid if ended and group is not None else None) or ended
        if group is not None:
            self.targets.append(group)
        return [warning(what, pgid)] if ended else []

    def anything_alive(self) -> bool:
        return any(self.processes.alive(target) for target in self.targets)

    def wait_gone(self, signum: int, passes: int) -> bool:
        """The marks are looked for again on every pass, not once: a process mid-exec reads an empty environ, and one the
        group starts as it ends (a TERM trap, a daemon's late fork) leaves it after the first look (Tool self-tests #2866)."""
        clean = 0
        for _ in range(passes):
            for step_id in self.ids:
                self.mark_ended(step_id, signum)
            clean = 0 if self.anything_alive() else clean + 1
            if clean >= CLEAN_LOOKS:
                return True
            self.processes.sleep(PASS_SECONDS)
        return False

    def reap(self) -> Tuple[List[str], bool]:
        """(the warning lines, whether everything is gone): TERM, then KILL for what is left."""
        names = self.records()
        lines = [line for name in names for line in self.end_record(name)]
        gone = True
        if self.targets and not self.wait_gone(signal.SIGTERM, TERM_PASSES):
            for target in self.targets:
                self.processes.send(target, signal.SIGKILL)
            gone = self.wait_gone(signal.SIGKILL, KILL_PASSES)
        for name in names:
            self.files.remove(f"{self.directory}/{name}")
        return lines, gone


def reaped(env: Mapping[str, str]) -> Tuple[List[str], bool]:
    """What the recorded steps left, ended: (the warning lines, whether everything is gone)."""
    return Reaper(LiveProcesses(machine.own_pid()), Files(LocalDisk(), "/"), steps_directory(env)).reap()


def joined_lines(lines: Sequence[str]) -> str:
    """Each line on a line of its own."""
    return "".join(f"{line}\n" for line in lines)


def reap_exit_code(gone: bool) -> int:
    """0 when everything a timed-out step left is gone."""
    return 0 if gone else 1


def grace_seconds(env: Mapping[str, str]) -> float:
    """The grace a step's end gets before KILL: BOUNDED_STEP_GRACE, else the default."""
    return float(env.get("BOUNDED_STEP_GRACE") or DEFAULT_GRACE)


def reap(env: Mapping[str, str]) -> int:
    lines, gone = reaped(env)
    sys.stdout.write(joined_lines(lines))
    sys.stdout.flush()
    if not gone:
        sys.stderr.write("::error::a process a timed-out step left survived KILL\n")
    return reap_exit_code(gone)


def bash_command(errexit: bool, pipefail: bool, script: str, args: Sequence[str]) -> List[str]:
    """The step's script again, under the options the runner gave it: `shell: bash` is `-eo pipefail`, the default shell
    `-e` alone, and a pipeline's exit status must not change by being bounded."""
    return ["bash", "--noprofile", "--norc", *(["-e"] if errexit else []), *(["-o", "pipefail"] if pipefail else []), script, *args]


def gated(command: Sequence[str], gate: int) -> List[str]:
    """`command`, run only once descriptor `gate` reads a line or its end: `exec` keeps the pid, so the group's leader is
    still the step's script."""
    return ["bash", "--noprofile", "--norc", "-c", f'read -r -u {gate} _; exec {gate}<&-; exec "$@"', "bounded-step", *command]


def started(command: Sequence[str], env: Mapping[str, str], step_id: str) -> Tuple["subprocess.Popen[bytes]", "queue.SimpleQueue[int]", int]:
    """The step's script as a group of its own, marked with `step_id`, held at its gate; the queue its signals land on;
    and the gate's write end, which `release` opens. The queue is first: a signal in between would end this process and
    leave the step running (Tool self-tests #989); one that lands first waits there until the step's group exists to be
    ended. The gate: the step runs only once its record is written, so a step reading it, or a timeout in between, never
    finds none (Tool self-tests #1149)."""
    received = machine.signals_into(ENDING)
    gate, release_end = os.pipe()
    try:
        child = machine.spawn(gated(command, gate), machine.Ran(env={**env, "BOUNDED_STEP": step_id}, pass_fds=(gate,)),
                              own_group=True, stdin=None)
    finally:
        os.close(gate)
    return child, received, release_end


def release(release_end: int) -> None:
    """Opens the step's gate."""
    os.write(release_end, b"\n")
    os.close(release_end)


def record(directory: str, step_id: str, child: "subprocess.Popen[bytes]", script: str) -> None:
    files = Files(LocalDisk(), "/")
    files.make_directories(directory)
    files.write_text(f"{directory}/{step_id}", f"{child.pid} {script}\n")


def forget(directory: str, step_id: str) -> None:
    Files(LocalDisk(), "/").remove(f"{directory}/{step_id}")


def drained(received: "queue.SimpleQueue[int]") -> bool:
    """Whether a signal came since the last look (all that came are taken off)."""
    came = not received.empty()
    while not received.empty():
        received.get()
    return came


def look(child: "subprocess.Popen[bytes]", received: "queue.SimpleQueue[int]", ending: Ending, grace: float) -> Ending:
    """One look at the running step: what a signal or the grace running out asks of its group is sent."""
    after, sends = next_ending(ending, drained(received), machine.monotonic(), grace)
    for signum in sends:
        machine.send(child.pid, signum, group=True)
    return after


def ended(child: "subprocess.Popen[bytes]") -> bool:
    return machine.waited(child, PASS_SECONDS)


def supervise(child: "subprocess.Popen[bytes]", received: "queue.SimpleQueue[int]", grace: float) -> int:
    """Waits for the step, passing a TERM, INT or HUP on to its group and a KILL after the grace to one that ignores it."""
    ending = Ending()
    while not ended(child):
        ending = look(child, received, ending, grace)
    return tool_bounded.status_of(child.returncode)


def new_step_id() -> str:
    return new_id(machine.wall(), machine.own_pid(), random.randint(0, 32767))


def run(errexit: bool, pipefail: bool, script: str, args: Sequence[str], env: Mapping[str, str]) -> int:
    """Ends what an earlier step left, runs the script as a group of its own and waits, then drops its record: a step that
    ENDS -- pass or fail -- leaves whatever it started in the background on purpose (a tunnel, mongod) to the job."""
    if reap(env) != 0:
        return 1
    step_id, directory = new_step_id(), steps_directory(env)
    child, received, release_end = started(bash_command(errexit, pipefail, script, args), env, step_id)
    try:
        record(directory, step_id, child, script)
    finally:
        release(release_end)
    code = supervise(child, received, grace_seconds(env))
    forget(directory, step_id)
    return code


def parse_run(argv: Sequence[str]) -> Tuple[bool, bool, str, List[str]]:
    """(errexit, pipefail, script, args) of `run`'s arguments: flags up to `--`, then the script and its arguments."""
    split = list(argv).index("--")
    flags, rest = list(argv[:split]), list(argv[split + 1:])
    return "--errexit" in flags, "--pipefail" in flags, rest[0], rest[1:]


def main(argv: Sequence[str]) -> int:
    env = machine.environment()
    if argv[:1] == ["reap"]:
        return reap(env)
    if argv[:1] == ["run"] and "--" in argv and argv.index("--") + 1 < len(argv):
        return run(*parse_run(argv[1:]), env)
    sys.stderr.write("usage: bounded_step.py run [--errexit] [--pipefail] -- <script> [args...] | reap\n")
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
