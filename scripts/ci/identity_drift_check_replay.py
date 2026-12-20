"""ONE REPLAY of the drift harness (identity_drift_check.py): scripts.IdentityDrift by sbt in a checkout, over the HEAD's
recording, beside THE MEMORY GUARD (scripts/ci/memory-guard.sh: a heartbeat every 5 minutes, and the replay ended with
its cause named before the runner runs out of memory -- Identity takes #40's US replay starved its runner and lost the
job's whole log) -- and, for a JVM that died in HotSpot, its crash report and compiler-replay data kept beside the
replay's output and named (Identity takes #17: SIGSEGV in C2, its hs_err file lost with the base's worktree)."""
from __future__ import annotations

import fnmatch
import io
import os
import signal
import sys
from typing import List, Mapping, Optional, Protocol, Sequence

from identity_tooling.ci import identity_jvm
from processes import machine
from seams.tool_files import Files


class Handle(Protocol):
    pid: int

    def wait(self) -> int: ...

    def poll(self) -> Optional[int]: ...

    def send_signal(self, sig: int) -> None: ...


class Processes(Protocol):
    def start(self, argv: Sequence[str], env: Mapping[str, str], cwd: str, log: Optional[str]) -> Handle: ...


class SubprocessProcesses:
    """The real one: a child process, its output into `log` (both streams), or inherited."""

    def __init__(self, files: Files) -> None:
        self.files = files

    def start(self, argv: Sequence[str], env: Mapping[str, str], cwd: str, log: Optional[str]) -> Handle:
        sys.stdout.flush()
        sys.stderr.flush()
        if log is None:
            return machine.spawn(argv, machine.Ran(cwd=cwd, env=dict(env)), stdin=None)
        with self.files.writer(log) as sink:
            return machine.spawn(argv, machine.Ran(cwd=cwd, env=dict(env), out=sink, err=machine.STDOUT), stdin=None)


class Stop(Exception):
    """The check ends here with no verdict (exit 2); `said` went to the verdict and stdout already."""


def tail(files: Files, path: str, n: int = 40) -> str:
    try:
        return "".join(io.StringIO(files.read_text(path, errors="replace"), newline=None).readlines()[-n:])
    except OSError:
        return ""


class Replayer:
    def __init__(self, root: str, cc: str, heap: str, out: str, env: Mapping[str, str], processes: Processes,
                 files: Files) -> None:
        self.files = files
        self.root = root
        self.cc = cc
        self.heap = heap
        self.out = out
        self.env = env
        self.processes = processes
        self.fixtures = os.path.join(root, "test/resources/fixtures")
        self.code = 0

    def command(self, seeds: str, to: str, options: Sequence[str]) -> List[str]:
        fixtures, cc = self.fixtures, self.cc
        main = (f"worker/Test/runMain scripts.IdentityDrift {cc} --recording {fixtures} --families "
                f"{fixtures}/identity-unmatched/{cc}.json.gz {' '.join(options)} --seed {seeds} --out {to}")
        return ["sbt", f"-J-Xmx{self.heap}", "set worker / Test / run / fork := false", main]

    def replay(self, checkout: str, to: str, seeds: str, options: Sequence[str] = ()) -> int:
        """One replay into `to`; its sbt exit. A replay the guard ended stops the check (Stop)."""
        self.files.make_directories(to)
        log, reason = os.path.join(to, "sbt.log"), os.path.join(to, "memory-guard.txt")
        sbt = self.processes.start(self.command(seeds, to, options), self.env, checkout, log)
        self.files.remove(reason)
        guard_env = dict(self.env, MEMORY_GUARD_LABEL=f"identity drift ({self.cc}) memory guard")
        guard = self.processes.start([os.path.join(self.root, "scripts/ci/memory-guard.sh"), str(sbt.pid), reason, log],
                                     guard_env, self.root, None)
        self.code = sbt.wait()
        stop_guard(self.files, guard, reason)
        if has_reason(self.files, reason):
            sys.stderr.write(tail(self.files, log))
            said = (f"identity drift ({self.cc}): the replay was ended before the runner ran out of memory, so nothing"
                    f" was judged: {self.files.read_text(reason).rstrip()}")
            self.say_verdict(said)
            raise Stop(said)
        if self.code != 0:
            self.jvm_crash(checkout, to)
        return self.code

    def say_verdict(self, said: str) -> None:
        print(said, flush=True)
        self.files.write_text(os.path.join(self.out, "verdict.txt"), said + "\n")

    def matching(self, directory: str, pattern: str) -> List[str]:
        """The names in `directory` matching the glob `pattern`, sorted (a missing directory lists none)."""
        return sorted(fnmatch.filter(self.files.list(directory), pattern)) if self.files.is_dir(directory) else []

    def jvm_crash(self, checkout: str, to: str) -> None:
        kept = ""
        for pattern in ("hs_err_pid*.log", "replay_pid*.log"):
            for name in self.matching(checkout, pattern):
                # shutil.move, not a rename: the checkout (RUNNER_TEMP) may be on another device than `to`
                self.files.move(os.path.join(checkout, name), os.path.join(to, name))
                kept += " " + name
        if not kept:
            return
        for report in self.matching(to, "hs_err_pid*.log"):
            died = identity_jvm.crash_summary(self.files.read_text(os.path.join(to, report), errors="replace"))
            print(f"identity drift ({self.cc}): the JVM crashed (exit {self.code}) {died or 'in an unnamed frame'}; "
                  f"kept:{kept} in {to}", file=sys.stderr, flush=True)


def has_reason(files: Files, reason: str) -> bool:
    return files.is_file(reason) and files.size(reason) > 0


def guard_idle(reason_written: bool, still_running: bool) -> bool:
    """An idle guard (no reason written, still running) is stopped; one that wrote its reason finishes its KILL pass."""
    return not reason_written and still_running


def stop_guard(files: Files, guard: Handle, reason: str) -> None:
    """An idle guard is stopped now; one ending the tree (its reason written)
    finishes its KILL pass. Either way this succeeds."""
    if guard_idle(has_reason(files, reason), guard.poll() is None):
        try:
            guard.send_signal(signal.SIGTERM)
        except OSError:
            pass
    guard.wait()
