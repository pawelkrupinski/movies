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
from typing import Dict, List, Mapping, MutableMapping, NamedTuple, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import gov_run  # noqa: E402
from governor import kept_keeper  # noqa: E402
from gate_run import compose_gate, run_child  # noqa: E402
from governor.jvm_gate import FileLock, JvmGate, lock_busy, write_pid  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402

TOOL = "jvm-gate"
EX_USAGE = 64
ANNOUNCE_EVERY = 60  # seconds between "waiting for another agent's lock" lines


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


class Parsed(NamedTuple):
    words: List[str]
    options: Dict[str, str]
    command: List[str]


def parsed(argv: Sequence[str], words: int, valued: Sequence[str] = (), flags: Sequence[str] = (),
           command: bool = True, required: Sequence[str] = ()) -> Optional[Parsed]:
    """`argv` read as exactly `words` words, the `valued` options and `flags`, a command after `--` unless `command` is
    False and every `required` option; None when it is anything else."""
    read = split(argv, valued, flags)
    if read is None or len(read[0]) != words or (command and not read[2]) or not set(required) <= set(read[1]):
        return None
    return Parsed(*read)


def usage() -> int:
    print("\n".join((__doc__ or "").split("\n\n")[1].splitlines()), file=sys.stderr)
    return EX_USAGE


def slot(argv: Sequence[str], gate: JvmGate) -> int:
    read = parsed(argv, 1)
    if read is None:
        return usage()
    gate.slot_take(read.words[0])
    try:
        return run_child(TOOL, read.command)
    finally:
        gate.release()


def cpu(argv: Sequence[str], gate: JvmGate) -> int:
    read = parsed(argv, 2)
    if read is None:
        return usage()
    gate.cpu_take(read.words[0], read.words[1])
    try:
        return run_child(TOOL, read.command)
    finally:
        gate.release()


class LockRequest(NamedTuple):
    path: str
    name: str
    tool: str
    wait: float  # seconds to wait for it at most
    poll: float
    command: List[str]  # none: this process holds the lock until it is ended


def lock_request(argv: Sequence[str], env: Mapping[str, str]) -> Optional[LockRequest]:
    read = parsed(argv, 1, ("--name", "--wait", "--tool"), command=False)
    if read is None:
        return None
    path, options = read.words[0], read.options
    return LockRequest(path, options.get("--name", os.path.basename(path)), options.get("--tool", TOOL),
                       float(options.get("--wait", env.get("KINOWO_IDENTITY_LOCK_WAIT", "3600"))),
                       float(env.get("KINOWO_GATE_LOCK_POLL", "2")), read.command)


def lock(argv: Sequence[str], env: Mapping[str, str], files: tool_files.Files) -> int:
    request = lock_request(argv, env)
    return usage() if request is None else locked(request, files)


def locked(request: LockRequest, files: tool_files.Files) -> int:
    """The command run holding the lock, once taken; 1 when it was not taken in time."""
    held = FileLock(request.path)
    files.make_directories(os.path.dirname(os.path.abspath(request.path)))
    if not wait_for(held, request, files):
        return 1
    try:
        return run_holding(held, request.command)
    finally:
        held.give()


def run_holding(held: FileLock, command: Sequence[str]) -> int:
    """The command run with the lock's descriptor inherited; with none, this process holds the lock until it is ended
    (a holder to test the others against)."""
    return run_child(TOOL, command, (held.fd,)) if command else hold_until_ended()


def hold_until_ended() -> int:
    while True:
        machine.sleep(3600)


class WaitStep(NamedTuple):
    message: Optional[str]  # what to say to the waiter, if anything
    pause: float  # seconds to wait before the next try; none after the last


def wait_rounds(request: LockRequest) -> List[float]:
    """The seconds waited at each try: none, then one poll more each time, the last the first at or past the deadline."""
    rounds = [0.0]
    while rounds[-1] < request.wait:
        rounds.append(rounds[-1] + request.poll)
    return rounds


def wait_step(request: LockRequest, waited: float, holder_text: str) -> WaitStep:
    """What a waiter does after `waited` seconds with the lock held by the pid in `holder_text` (`?` when none): give up
    past the deadline, say so every minute."""
    holder = holder_text.strip() or "?"
    if waited >= request.wait:
        return WaitStep(f"[{request.tool}] gave up after {int(waited)}s waiting for {request.name} (held by pid {holder}; "
                        f"{request.path})", 0.0)
    announce = waited % ANNOUNCE_EVERY == 0
    return WaitStep(f"[{request.tool}] waiting for another agent's {request.name} (pid {holder})" if announce else None,
                    request.poll)


def say(message: Optional[str]) -> None:
    if message is not None:
        print(message, file=sys.stderr, flush=True)


def wait_for(held: FileLock, request: LockRequest, files: tool_files.Files) -> bool:
    """Whether the lock is now held: tried at each of `wait_rounds`, waited for at most `request.wait` seconds."""
    for waited in wait_rounds(request):
        if try_once(held, request, files, waited):
            return True
    return False


def try_once(held: FileLock, request: LockRequest, files: tool_files.Files, waited: float) -> bool:
    """One try at the lock; when it is not taken, what the waiter says and the pause it takes."""
    if held.take(machine.own_pid()):
        return True
    step = wait_step(request, waited, files.read_text_or(held.path, ""))
    say(step.message)
    machine.sleep(step.pause)
    return False


def busy(argv: Sequence[str]) -> int:
    if len(argv) != 1:
        return usage()
    held = lock_busy(argv[0])
    print("held" if held else "free")
    return 0 if held else 1


KEEP_OPTIONS = ("--tree", "--log", "--pid-file", "--keeper-log", "--keeper", "--dir")


def keep(argv: Sequence[str], gate: JvmGate, env: MutableMapping[str, str], files: tool_files.Files) -> int:
    read = parsed(argv, 1, KEEP_OPTIONS, required=KEEP_OPTIONS[:5])
    if read is None:
        return usage()
    label, o, java = read.words[0], read.options, read.command
    env["KINOWO_GOV_JOB"] = "keeper"  # the kept JVM's memory; each request its cores
    gate.slot_take(label)
    with files.disk.writer(o["--log"]) as out:
        jvm = machine.spawn(["nohup", *java], machine.Ran(o["--tree"], None, out, subprocess.STDOUT), own_group=True)
    write_pid(o["--pid-file"], jvm.pid)
    gate.keeper_start(o.get("--dir", os.getcwd()), o["--keeper-log"], [o["--keeper"], "--keep-served", str(jvm.pid)], ())
    return 0


class KeeperRequest(NamedTuple):
    pid: int
    pattern: str
    tool: str
    says: bool  # --says: the keeper reports its start and its end


def keeper_request(argv: Sequence[str]) -> Optional[KeeperRequest]:
    # --keep-served <pid>: the keeper's name in a process listing
    read = parsed(argv, 2, ("--tool", "--keep-served"), ("--says",), command=False)
    if read is None or not read.words[0].isdigit():
        return None
    return KeeperRequest(int(read.words[0]), read.words[1], read.options.get("--tool", "identity"), "--says" in read.options)


def keeper_greeting(request: KeeperRequest, own_pid: int, slot_held: str, riding: bool) -> Optional[str]:
    """What the keeper says as it starts (nothing without --says)."""
    holding = f"holding JVM slot {os.path.basename(slot_held)}" if riding else "no JVM slot yet"
    return f"[{request.tool}] keeper of kept JVM {request.pid}: pid {own_pid}, {holding}" if request.says else None


def keeper_farewell(request: KeeperRequest) -> Optional[str]:
    return f"[{request.tool}] kept JVM {request.pid} gone: done" if request.says else None


def keeper(argv: Sequence[str], gate: JvmGate, env: MutableMapping[str, str]) -> int:
    request = keeper_request(argv)
    if request is None:
        return usage()
    say(keeper_greeting(request, machine.own_pid(), env.get("KINOWO_JVM_SLOT_HELD", ""), gate.riding()))
    kept_keeper.keep(gate, request.pid, request.pattern, lambda text: say(f"[{request.tool}] {text}"),
                     float(env.get("KINOWO_IDENTITY_SLICE_KEEPER_POLL", "10")))
    say(keeper_farewell(request))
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
    files = tool_files.Files(tool_files.LocalDisk(), os.sep)
    if command == "hold":
        return gov_run.main(rest, env)
    if command == "busy":
        return busy(rest)
    if command == "lock":
        return lock(rest, env, files)
    gate = compose_gate(env)
    handlers = {"slot": lambda: slot(rest, gate), "cpu": lambda: cpu(rest, gate), "keep": lambda: keep(rest, gate, env, files),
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
