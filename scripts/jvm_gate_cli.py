#!/usr/bin/env python3
"""THE JVM GATE as a command: the slots, locks and governor tickets of scripts/lib/governor/jvm_gate.py (why they
exist and how they are accounted: that module's header, and ~/bin/AGENTCTL.md "gov") held by THIS process for a command
it runs as a child. The ticket, slot or lock is a kernel lock on a descriptor the child inherits, so it is given back
when the command and everything it started have ended -- killed or not (SIGKILL included: the kernel closes the
descriptors) -- and never held by a shell that sourced a library.

  scripts/jvm-gate slot <label> -- <command...>          the memory gate, then one of the machine's slots (or the
                                                          governor's ticket), the command run holding it
  scripts/jvm-gate cpu <label> <job> -- <command...>     a cores-only ticket for one call into a kept JVM
  scripts/jvm-gate hold [gov-run options] -- <command>   a ticket for a heavy job (scripts/gov-run)
  scripts/jvm-gate lock <file> [--name N] [--wait S] [--tool T] [-- <command...>]
                                                          one holder at a time of <file>'s kernel lock (the holder's pid
                                                          in it), waiting at most S seconds (3600), then failing; with no
                                                          command this process holds it until it is ended
  scripts/jvm-gate busy <file>                           `held` (exit 0) while some process holds <file>'s lock, else
                                                          `free` (exit 1)
  scripts/jvm-gate keep <label> --tree D --log L --pid-file P --keeper-log K --keeper C [--dir R] -- <java...>
                                                          a KEPT JVM started in D, its slot handed to `C --keep-served
                                                          <pid>` (the keeper), run in R
  scripts/jvm-gate keeper <pid> <pattern> [--tool T] [--says] [--keep-served <pid>]
                                                          THE KEEPER's loop (scripts/lib/governor/kept_keeper.py)
  scripts/jvm-gate width <label> <job> <want>            the width a pool may run, its ticket held until stdin ends
                                                          (a "<wall> <cpu>" line first is recorded for the job)
  scripts/jvm-gate route <job>                           `ci` or `local`
  scripts/jvm-gate cpu-options                           the JVM option sizing a tool's JVM for its share of the cores

Exit: the command's (128 + n when a signal ended it); 64 usage; 1 a lock not taken in time."""
from __future__ import annotations

import os
import subprocess
import sys
from typing import Dict, List, MutableMapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import gov_run  # noqa: E402
from governor import kept_keeper  # noqa: E402
from gate_run import compose_gate, run_child  # noqa: E402
from governor.jvm_gate import FileLock, JvmGate, lock_busy, write_pid  # noqa: E402
from processes import machine  # noqa: E402

TOOL = "jvm-gate"
EX_USAGE = 64


def split(argv: Sequence[str], valued: Sequence[str], flags: Sequence[str] = ()) -> Optional[Tuple[List[str], Dict[str, str], List[str]]]:
    """(the words before the options, the options, the command after `--`); None for an option it does not know."""
    words: List[str] = []
    options: Dict[str, str] = {}
    i = 0
    while i < len(argv):
        word = argv[i]
        if word == "--":
            return words, options, list(argv[i + 1:])
        if word in flags:
            options[word] = "1"
        elif word in valued and i + 1 < len(argv):
            options[word] = argv[i + 1]
            i += 1
        elif word.startswith("--"):
            return None
        else:
            words.append(word)
        i += 1
    return words, options, []


def usage() -> int:
    print("\n".join((__doc__ or "").split("\n\n")[1].splitlines()), file=sys.stderr)
    return EX_USAGE


def slot(argv: Sequence[str], gate: JvmGate) -> int:
    read = split(argv, ())
    if read is None or len(read[0]) != 1 or not read[2]:
        return usage()
    gate.slot_take(read[0][0])
    try:
        return run_child(TOOL, read[2])
    finally:
        gate.release()


def cpu(argv: Sequence[str], gate: JvmGate) -> int:
    read = split(argv, ())
    if read is None or len(read[0]) != 2 or not read[2]:
        return usage()
    gate.cpu_take(read[0][0], read[0][1])
    try:
        return run_child(TOOL, read[2])
    finally:
        gate.release()


def lock(argv: Sequence[str], env: MutableMapping[str, str]) -> int:
    read = split(argv, ("--name", "--wait", "--tool"))
    if read is None or len(read[0]) != 1:
        return usage()
    path, options = read[0][0], read[1]
    name, tool = options.get("--name", os.path.basename(path)), options.get("--tool", TOOL)
    held = FileLock(path)
    if not wait_for(held, name, tool, float(options.get("--wait", env.get("KINOWO_IDENTITY_LOCK_WAIT", "3600"))),
                    float(env.get("KINOWO_GATE_LOCK_POLL", "2"))):
        return 1
    try:
        return run_child(TOOL, read[2], (held.fd,)) if read[2] else hold_until_ended()
    finally:
        held.give()


def hold_until_ended() -> int:
    """No command: this process itself holds the lock until it is ended (a holder to test the others against)."""
    while True:
        machine.sleep(3600)


def wait_for(held: FileLock, name: str, tool: str, deadline: float, poll: float) -> bool:
    """Whether the lock is now held: waited for at most `deadline` seconds, saying so every minute."""
    waited = 0.0
    os.makedirs(os.path.dirname(os.path.abspath(held.path)), exist_ok=True)
    while not held.take(machine.own_pid()):
        holder = open_text(held.path).strip() or "?"
        if waited >= deadline:
            print(f"[{tool}] gave up after {int(waited)}s waiting for {name} (held by pid {holder}; {held.path})",
                  file=sys.stderr)
            return False
        if waited % 60 == 0:
            print(f"[{tool}] waiting for another agent's {name} (pid {holder})", file=sys.stderr, flush=True)
        machine.sleep(poll)
        waited += poll
    return True


def open_text(path: str) -> str:
    try:
        with open(path) as f:
            return f.read()
    except OSError:
        return ""


def busy(argv: Sequence[str]) -> int:
    if len(argv) != 1:
        return usage()
    held = lock_busy(argv[0])
    print("held" if held else "free")
    return 0 if held else 1


def keep(argv: Sequence[str], gate: JvmGate, env: MutableMapping[str, str]) -> int:
    read = split(argv, ("--tree", "--log", "--pid-file", "--keeper-log", "--keeper", "--dir"))
    if read is None or len(read[0]) != 1 or not read[2] or not {"--tree", "--log", "--pid-file", "--keeper-log",
                                                               "--keeper"} <= set(read[1]):
        return usage()
    label, o, java = read[0][0], read[1], read[2]
    env["KINOWO_GOV_JOB"] = "keeper"  # the kept JVM's memory; each request its cores
    gate.slot_take(label)
    with open(o["--log"], "w") as out:
        jvm = machine.spawn(["nohup", *java], machine.Ran(o["--tree"], None, out, subprocess.STDOUT), own_group=True)
    write_pid(o["--pid-file"], jvm.pid)
    gate.keeper_start(o.get("--dir", os.getcwd()), o["--keeper-log"], [o["--keeper"], "--keep-served", str(jvm.pid)], ())
    return 0


def keeper(argv: Sequence[str], gate: JvmGate, env: MutableMapping[str, str]) -> int:
    read = split(argv, ("--tool", "--keep-served"), ("--says",))  # --keep-served <pid>: the keeper's name in a process listing
    if read is None or len(read[0]) != 2 or not read[0][0].isdigit():
        return usage()
    pid, pattern, tool = int(read[0][0]), read[0][1], read[1].get("--tool", "identity")

    def say(text: str) -> None:
        print(f"[{tool}] {text}", file=sys.stderr, flush=True)
    if "--says" in read[1]:
        slot_name = os.path.basename(env.get("KINOWO_JVM_SLOT_HELD", ""))
        say(f"keeper of kept JVM {pid}: pid {machine.own_pid()}, "
            + (f"holding JVM slot {slot_name}" if gate.riding() else "no JVM slot yet"))
    kept_keeper.keep(gate, pid, pattern, say, float(env.get("KINOWO_IDENTITY_SLICE_KEEPER_POLL", "10")))
    if "--says" in read[1]:
        say(f"kept JVM {pid} gone: done")
    return 0


def width(argv: Sequence[str], gate: JvmGate) -> int:
    if len(argv) != 3 or not argv[2].isdigit():
        return usage()
    chosen = gate.width(argv[0], argv[1], int(argv[2]), "1")
    gate.metered = None  # the pool's own tree is metered by its caller: this helper only holds the ticket
    print(chosen, flush=True)
    line = sys.stdin.readline().split()
    if len(line) == 2 and gate.slot:
        gate.usage(argv[1], int(float(line[0])), int(float(line[1])), "tree")
    sys.stdin.read()
    gate.release()
    return 0


def route(argv: Sequence[str], gate: JvmGate) -> int:
    if len(argv) != 1:
        return usage()
    print(gate.route(argv[0]))
    return 0


def main(argv: Sequence[str], env: MutableMapping[str, str]) -> int:
    if not argv or argv[0] in ("-h", "--help"):
        return usage()
    command, rest = argv[0], argv[1:]
    if command == "hold":
        return gov_run.main(rest, env)
    if command == "busy":
        return busy(rest)
    if command == "lock":
        return lock(rest, env)
    gate = compose_gate(env)
    handlers = {"slot": lambda: slot(rest, gate), "cpu": lambda: cpu(rest, gate), "keep": lambda: keep(rest, gate, env),
                "keeper": lambda: keeper(rest, gate, env), "width": lambda: width(rest, gate),
                "route": lambda: route(rest, gate)}
    if command == "cpu-options":
        options = gate.cpu_options()
        if options:  # none is no line at all: a caller makes each line one JVM argument
            print(options)
        return 0
    return handlers[command]() if command in handlers else usage()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
