"""THE CHECKS, RUN (scripts/hooks/pre-push's header: NO STEP HANGS, THE KNOWN-RED BASELINE). Every check is Python's
(pre_push_registry): `Processes` starts each as `scripts/pre_push.py <hook> --check <name> <state>`, a process of its
own at the checked tree after the run's state as JSON (the changed paths, ranges, shas, temp dir, ...), so the
watchdog's marks and the known-red output capture work for it. Each runs under the stall watchdog
(scripts/stall-watch) and is said as the shell hook said it: `▸ pre-push <c> ok (Ns)`, `! pre-push <c> FAILED
(Ns)`, `pre-push STALLED: <c> ...` (agentctl land parses them). Each step is also bracketed by `▸ pre-push STEP <c> START
<epoch>` and `▸ pre-push STEP <c> END <epoch> <ok|FAILED|STALLED>`: agentctl's check sync reads a step's own start and end
from them (STATS QUALITY (b), the owner 2026-12-03), so a step's time is measured from the log, never placed."""
from __future__ import annotations

import json
import os
import subprocess
import threading
from dataclasses import dataclass, field, replace
from enum import Enum
from typing import Dict, List, Mapping, MutableMapping, Optional, Protocol, Sequence, Union

from processes import machine
from pre_push_hook.plan import pre_push_known_red as known_red
from pre_push_hook.checks import pre_push_registry as registry
from processes import tool_python
from pre_push_hook.plan.pre_push_repo import Recorded, Repo, Say, into
from pre_push_hook import pre_push_steps as steps
from pre_push_hook import pre_push_streams as streams
from seams.tool_files import Files

Value = Union[str, List[str]]  # a state value: a string, or a list of them
STOP_GRACE_SECONDS = 10.0  # TERM to KILL for the checks of a run that ended
UNKNOWN = 127  # a check no module holds: a command not found, as the shell hook's missing function was


def keep_measures(repo: Repo) -> None:
    """THE CHECKS' SHARED PER-FILE MEASURES: the ratchets library keeps a measure keyed by the file's text and its own code
    (`RATCHETS_MEASURE_CACHE`, ratchets.measure_cache), so a check reading a file another one (or an earlier push) already measured
    reads the answer: naming_lint and design_check each measured every Python module again (7-9 s of CPU apiece). Named once, in the
    git dir every worktree shares, for every check the run starts; entries a fortnight old go."""
    kept = steps.measure_cache_dir(repo.git_out("rev-parse", "--path-format=absolute", "--git-common-dir").strip(), repo.env)
    if kept:
        repo.env[steps.MEASURE_CACHE] = kept
        drop_stale(repo, kept)


def drop_stale(repo: Repo, kept: str) -> None:
    if repo.files.is_dir(kept):
        machine.status(["find", kept, "-type", "f", "-mtime", f"+{steps.STALE_MEASURE_DAYS}", "-delete"], cwd=repo.cwd, env=repo.env)


def no_state() -> Dict[str, Value]:
    return {}


def no_names() -> List[str]:
    return []


def no_variables() -> Dict[str, str]:
    return {}


def no_processes() -> List["subprocess.Popen[bytes]"]:
    return []


class Starter(Protocol):
    """What the check loop calls: a check by name, its status."""
    state: Dict[str, Value]

    def begin(self, check: str, env: Optional[Mapping[str, str]] = None,
              output: Optional[str] = None) -> "Optional[subprocess.Popen[bytes]]": ...

    def stop_all(self) -> None: ...


@dataclass
class Processes:
    """Each check (`names`: pre_push_registry.CHECKS) a `scripts/pre_push.py <hook> --check <name> <state>` process at
    `cwd` with `env`, after `state` written as JSON to `state_file`."""
    hook: str
    files: Files
    env: MutableMapping[str, str]
    cwd: str
    state_file: str
    names: Sequence[str] = tuple(registry.CHECKS)
    state: Dict[str, Value] = field(default_factory=no_state)
    spawned: List["subprocess.Popen[bytes]"] = field(default_factory=no_processes)

    def begin(self, check: str, env: Optional[Mapping[str, str]] = None,
              output: Optional[str] = None) -> "Optional[subprocess.Popen[bytes]]":
        """The check started, its stdout and stderr this process's, or both into `output`; None for a name no check holds.
        The state is written whole, the same text every time, before each (checks side by side never see it half written)."""
        if check not in self.names:
            return None
        self.files.replace_text(self.state_file, json.dumps(self.state))
        process = self.started(self.argv(check, output), dict(self.env, **(env or {})))  # the check's own variables over the run's
        self.spawned.append(process)
        return process

    def stop_all(self) -> None:
        """Every check this run started and that still lives ended: the run is over."""
        machine.ended(self.spawned, STOP_GRACE_SECONDS)

    def argv(self, check: str, output: Optional[str]) -> List[str]:
        script = f"{os.path.dirname(self.hook)}/../pre_push.py"
        argv = tool_python.isolated(script, self.hook, "--check", check, self.state_file)
        return into(output, argv) if output else list(argv)

    def started(self, argv: Sequence[str], env: MutableMapping[str, str]) -> "subprocess.Popen[bytes]":
        return machine.spawn(argv, machine.Ran(self.cwd, env))


@dataclass
class Loop:
    """What the check loop needs beside the checks."""
    checks: Starter
    say: Say
    files: Files
    cwd: str
    env: MutableMapping[str, str]
    tmp: str
    stall_watch: str
    stall_seconds: str
    baseline: str = ""         # the known-red baseline's text, "" for none
    base_commit: str = ""
    temp_roots: List[str] = field(default_factory=no_names)
    captured: bool = False     # every check's output kept and said whole when it ends: this loop runs beside another
    extra_env: Dict[str, str] = field(default_factory=no_variables)  # what each check of this loop gets beside the run's own
    failed: List[str] = field(default_factory=no_names)
    stalled: List[str] = field(default_factory=no_names)
    known: List[str] = field(default_factory=no_names)


def watchdog(loop: Loop, check: str, stall: str, progress: str, root: int) -> Optional["machine.Process[bytes]"]:
    """The stall watchdog over `root`'s descendants: the check's own process, so a check running beside another is judged by
    its own CPU and a stall ends its own tree alone."""
    if not loop.files.is_file(loop.stall_watch):
        return None
    return machine.spawn(["bash", loop.stall_watch, "watch", str(root), loop.stall_seconds, check,
                          stall, progress, loop.tmp], machine.Ran(loop.cwd, loop.env, None, machine.QUIET))


def stop_watchdog(dog: "machine.Process[bytes]") -> None:
    """TERM, again every second while it lives (one TERM sent within microseconds of the fork can be lost), KILL
    after ten."""
    for _ in range(10):
        machine.send(dog.pid, 15)
        if machine.waited(dog, 1.0):
            return
    machine.send(dog.pid, 9)
    machine.waited(dog, None)


def admit_bound(loop: Loop) -> str:
    """How long a governor ticket's wait may last inside a check: 90% of the stall bound, so the wait itself says
    `governor busy: waited Ns` (exit 75) before the watchdog ends the step as a silent no-progress stall."""
    return str(int(float(loop.stall_seconds) * 0.9)) if loop.stall_seconds.replace(".", "", 1).isdigit() else ""


def step_mark(loop: Loop, check: str, edge: str, epoch: float, verdict: str = "") -> None:
    """`STEP <check> START <epoch>` / `STEP <check> END <epoch> <verdict>` (the step markers of the module's header)."""
    loop.say.log(f"STEP {check} {edge} {epoch:.1f}" + (f" {verdict}" if verdict else ""))


def replayed(loop: Loop, output: Optional[str]) -> None:
    """The captured output said as the check printed it."""
    if output:
        loop.say.raw(loop.files.read_text_or(output, ""))


class Outcome(Enum):
    """How a check's process ended."""
    OK = "status 0"
    STALLED = "the watchdog left a stall note"
    FAILED = "any other status"


def outcome_of(code: int, stall_note: str) -> Outcome:
    if code == 0:
        return Outcome.OK
    return Outcome.STALLED if stall_note else Outcome.FAILED


def settle(loop: Loop, check: str, code: int, took: int, ended: float, stall: str, output: Optional[str]) -> None:
    """The check's end said and marked, a failure kept in the loop's lists."""
    note = loop.files.read_text_or(stall, "")
    outcome = outcome_of(code, note)
    if outcome is Outcome.OK:
        ok(loop, check, took, ended)
    elif outcome is Outcome.STALLED:
        stalled(loop, check, took, ended, note)
    else:
        failed_end(loop, check, took, ended, output)


def ok(loop: Loop, check: str, took: int, ended: float) -> None:
    loop.say.log(f"{check} ok ({took}s)")
    step_mark(loop, check, "END", ended, "ok")


def failed_end(loop: Loop, check: str, took: int, ended: float, output: Optional[str]) -> None:
    failed(loop, check, took, output)
    step_mark(loop, check, "END", ended, "FAILED")


def stalled(loop: Loop, check: str, took: int, ended: float, note: str) -> None:
    said = ";".join(note.rstrip("\n").split("\n"))
    loop.say.raw(f"pre-push STALLED: {check} (no progress for {loop.stall_seconds}s: {said}; ended after {took}s)\n")
    loop.failed.append(check)
    loop.stalled.append(check)
    step_mark(loop, check, "END", ended, "STALLED")


def finished(process: "Optional[subprocess.Popen[bytes]]") -> int:
    """The check's status once it ends; UNKNOWN for a name no module holds (no process)."""
    if process is None:
        return UNKNOWN
    machine.waited(process, None)
    return process.returncode


def output_of(loop: Loop, check: str) -> Optional[str]:
    """Where a check's output is kept: under a known-red baseline, which reads it, and beside another loop, whose lines must not
    interleave; None for a check that writes to the terminal."""
    return f"{loop.tmp}/output.{check}" if loop.baseline or loop.captured else None


def watched(loop: Loop, check: str, stall: str, progress: str, process: "Optional[subprocess.Popen[bytes]]"
            ) -> Optional["machine.Process[bytes]"]:
    return None if process is None else watchdog(loop, check, stall, progress, process.pid)


def run_one(loop: Loop, check: str) -> None:
    started = machine.monotonic()
    step_mark(loop, check, "START", machine.wall())
    stall, progress = f"{loop.tmp}/stalled.{check}", f"{loop.tmp}/progress.{check}"
    marks = {"KINOWO_PROGRESS_FILE": progress, "KINOWO_STALL_FILE": stall, "KINOWO_GOV_ADMIT_SECONDS": admit_bound(loop),
             **loop.extra_env}
    output = output_of(loop, check)
    loop.say.flush()
    process = loop.checks.begin(check, env=marks, output=output)
    dog = watched(loop, check, stall, progress, process)
    code = finished(process)
    replayed(loop, output)
    took = int(machine.monotonic() - started)
    settle(loop, check, code, took, machine.wall(), stall, output)
    if dog is not None:
        stop_watchdog(dog)


def failed(loop: Loop, check: str, took: int, output: Optional[str]) -> None:
    loop.say.warn(f"{check} FAILED ({took}s)")
    text = loop.files.read_text_or(output, "") if output else ""
    if loop.baseline and known_red.known_red(check, text, loop.baseline, loop.temp_roots):
        loop.say.warn(f"KNOWN RED: {check} fails the same way on the base {loop.base_commit[:10]} (the known-red "
                      "baseline): not held against this push")
        loop.known.append(check)
    else:
        loop.failed.append(check)


def run_unless_skipped(loop: Loop, check: str, skipped: Sequence[str]) -> None:
    if check in skipped:
        loop.say.warn(f"{check} SKIPPED (PREPUSH_SKIP)")
    else:
        run_one(loop, check)


def run_all(loop: Loop, checks: Sequence[str], skipped: Sequence[str]) -> None:
    for check in checks:
        run_unless_skipped(loop, check, skipped)


# ── the streams of streams.streams_of side by side: each a serial `run_all`, the later ones on a thread, their lines held ──
def beside(loop: Loop, stream: Sequence[str]) -> Loop:
    """The loop a stream runs under: its lines held, its checks' output captured, the self-tests' tree check off."""
    return replace(loop, say=Recorded(), captured=True, extra_env=dict(loop.extra_env, **streams.extra_env(stream)))


def crashed(loop: Loop, stream: Sequence[str], error: BaseException) -> None:
    """A stream that raised: its checks fail, said, so the push is refused and names them."""
    loop.say.warn(f"{' '.join(stream)}: the stream crashed ({error!r}): its checks count as FAILED")
    loop.failed.extend(c for c in stream if c not in loop.failed)


def drive(loop: Loop, stream: Sequence[str], skipped: Sequence[str]) -> None:
    try:
        run_all(loop, stream, skipped)
    except Exception as error:  # noqa: BLE001  (the thread's end: said, and its checks fail)
        crashed(loop, stream, error)


def started(threads: Sequence[threading.Thread]) -> None:
    for thread in threads:
        thread.start()


def joined(threads: Sequence[threading.Thread]) -> None:
    for thread in threads:
        thread.join()


def said_held(held: Sequence[Loop], loop: Loop) -> None:
    """The held streams' lines, whole, in stream order."""
    loop.say.flush()
    for own in held:
        if isinstance(own.say, Recorded):
            own.say.replay(loop.say)


def threads_for(rest: Sequence[Sequence[str]], held: Sequence[Loop], skipped: Sequence[str]) -> List[threading.Thread]:
    """A thread for each later stream, running its checks under its own held loop."""
    return [threading.Thread(target=drive, args=(own, stream, skipped), daemon=True, name=f"checks-{stream[0]}")
            for stream, own in zip(rest, held)]


def side_by_side(loop: Loop, streams_to_run: Sequence[Sequence[str]], skipped: Sequence[str]) -> None:
    """The first stream on this thread (it keeps the terminal), each later one on a thread of its own, then theirs said."""
    loop.say.log(streams.announcement(streams_to_run))
    held = [beside(loop, stream) for stream in streams_to_run[1:]]
    threads = threads_for(streams_to_run[1:], held, skipped)
    try:
        started(threads)
        run_all(loop, streams_to_run[0], skipped)
        joined(threads)
    except BaseException:
        loop.checks.stop_all()
        raise
    said_held(held, loop)


def run_checks(loop: Loop, checks: Sequence[str], skipped: Sequence[str], serial: bool) -> None:
    """Every check run: the streams side by side, unless `serial` (PREPUSH_SERIAL) or one stream is all there is."""
    side = streams.side_by_side(checks, serial)
    if side:
        side_by_side(loop, side, skipped)
    else:
        run_all(loop, checks, skipped)
