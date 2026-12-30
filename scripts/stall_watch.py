#!/usr/bin/env python3
# Purpose: A no-progress bound: a step is ended once it has made no progress for N seconds
"""A NO-PROGRESS bound: a step is ended once it has made no progress for N seconds -- no CPU in its process tree, no
progress mark touched, no log written -- however long it legitimately runs while it does make some. A wall-clock
budget fails a compile under a load of 100; this fails only a step that waits on nothing that moves.

  scripts/stall-watch.sh watch <root pid> <seconds> <label> <stalled file> [<progress file>] [<dir>]
      the watchdog: polls every $KINOWO_STALL_POLL_SECONDS (30) and counts as progress (a) the CPU of <root pid>'s
      descendants (less the watchdog's own, with what their exited children used) growing by >= $KINOWO_STALL_CPU_CENTIS
      (100: one second) in a poll, (b) one of them runnable at the poll (state R: running, or waiting for a CPU), (a') counting the CPU of children that were born or ended since
      the last poll (a newborn's at first sight, an ended one's at its last sample; a `sleep 1` loop's have none), (c)
      <progress file> touched, (d) a file directly in <dir> written (its logs). (b) keeps a busy step alive on a loaded
      machine: under a load of 90 a shell loop forking `date` was granted 5 centiseconds a second, most of them in
      children gone before the poll (2026-10-27: pre-push-test's busy case judged STALLED). A step that waits on nothing
      sleeps.
      <seconds> without any: it appends <label> to
      <stalled file>, prints `STALLED: <label> (no progress for <seconds>s)` on stderr, and ends the descendants (TERM,
      KILL 10 s later, or at once if the watchdog is ended first). It ends itself when <root pid> does; its caller kills it once the step is done.
      KINOWO_STALL_GROUPS=1: the step runs in process groups of its own, under the root's (run-script-tests: each test
      under tool-conventions.sh's `bounded`): a stall first says what each of those groups was stuck on
      (scripts/stall-report.sh, on stderr), then ends their processes alone, never the root's own group -- whose
      `bounded` then returns the step's status as for any other end.

THE STALL SIGNAL, for any caller (agentctl land among them): a stalled step's tool exits 75 (EX_TEMPFAIL) with a
line `<tool> STALLED: <step> ...` on stderr -- scripts/sbt-warm (`sbt-warm STALLED: <sbt command> ...`) and the
pre-push hook (`pre-push STALLED: <check> ...`). KINOWO_STALL_FILE names a file each appends the stalled step to, and
KINOWO_PROGRESS_FILE one sbt-warm touches while its server makes progress: the work of a detached sbt server is no
CPU of the hook's own process tree, so the hook's watchdog would otherwise see a long compile as a stall.

Why (2026-10-27): a land's pre-push hook sat 2.5 h in `scripts/sbt-warm "common/Test/compile; ..."`, its sbtn client
and the server at 0% CPU, holding the landing lock while five lands queued behind it: the worktree's ONE sbt server was
still running an earlier `web/PageTest/runMain tools.FixtureServerMain` (a serving command, from a page-tests-local
whose shell had died without its clean-up), and sbt runs one command at a time -- the compile queued behind a server
that never ends. Nothing in sbt-warm, the hook or land had a bound.

The watchdog ends at once on TERM, INT or HUP and removes its mark (stall-mark.<pid> in $TMPDIR, the file whose mtime
is the previous poll): a caller ends it the moment a quick step is done, and run-script-tests appends its stderr to the
test's own log, which must stay empty."""
from __future__ import annotations

import os
import signal
import sys
from dataclasses import dataclass
from types import FrameType
from typing import Callable, Dict, List, Mapping, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes.cpu_progress import cpu_moved  # noqa: E402
from processes.machine import (alive, any_runnable, children_flag, cpu_each, environment, own_pid, pid_list, ps,  # noqa: E402
                               send, tree_pids)
from seams.tool_clock import Clock, SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

USAGE = ("usage: stall-watch.sh watch <root pid> <seconds> <label> <stalled file> [<progress file>] [<dir>]")
REPORT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "stall-report.sh")
KILL_AFTER = 20  # half-second checks between TERM and KILL: ten seconds
ENDING_SIGNALS = (signal.SIGTERM, signal.SIGINT, signal.SIGHUP, signal.SIGALRM)  # what its caller ends it with, and `stop_again`
STOP_AGAIN_AFTER = 0.01  # seconds: past the deallocator that swallowed the stop


def newer_than(files: Files, path: str, mark: float) -> bool:
    try:
        return files.mtime(path) > mark
    except OSError:
        return False


def log_written(files: Files, directory: str, mark: float) -> bool:
    """Whether a file directly in `directory` was written since the mark (a symlink or a subdirectory is none)."""
    try:
        return any(files.is_file(path) and not files.is_link(path) and newer_than(files, path, mark)
                   for path in (os.path.join(directory, name) for name in files.list(directory)))
    except OSError:
        return False


def stop(signum: int, frame: Optional[FrameType]) -> None:
    raise SystemExit(0)


def stop_again(ignored: "sys.UnraisableHookArgs") -> None:
    """A stop that landed while Python deallocated an object is ignored there, and the watchdog would watch on: it is
    delivered once more, as SIGALRM. Any other ignored exception is reported as always."""
    if issubclass(ignored.exc_type, SystemExit):
        signal.setitimer(signal.ITIMER_REAL, STOP_AGAIN_AFTER)
    else:
        sys.__unraisablehook__(ignored)


@dataclass(frozen=True)
class Watch:
    root: int
    bound: float
    label: str
    stalled: str
    progress: str
    directory: str
    poll: float
    need: int
    groups: bool
    tmpdir: str  # where the watcher keeps its progress mark, read once by main
    files: Files
    clock: Clock
    runner: Runner
    env: Mapping[str, str]  # handed to the stall report, read once by main


def other_groups(root: int, pids: Sequence[int]) -> Tuple[List[int], List[int]]:
    """The groups of `pids` other than the root's own, and the `pids` in them (none for no pids)."""
    if not pids:
        return [], []
    return groups_apart(ps("-o", "pgid=", "-p", str(root)).strip(), ps("-o", "pid=,pgid=", "-p", pid_list(pids)))


def groups_apart(own: str, listed: str) -> Tuple[List[int], List[int]]:
    """From `ps -o pid=,pgid=` lines: the process groups other than `own`, and the pids in them."""
    rows = [fields for fields in map(str.split, listed.splitlines()) if len(fields) == 2 and fields[1] != own]
    return sorted({int(group) for _, group in rows}), [int(pid) for pid, _ in rows]


def send_all(pids: Sequence[int], signum: int) -> None:
    """`signum` to each of `pids`, the watchdog's own ending held until the last is sent (Tool self-tests #663: the
    hook ends it the moment the check returns, which the first TERM brings about, and the sweep stopped half-way)."""
    signal.pthread_sigmask(signal.SIG_BLOCK, ENDING_SIGNALS)
    try:
        for pid in pids:
            send(pid, signum)
    finally:
        signal.pthread_sigmask(signal.SIG_UNBLOCK, ENDING_SIGNALS)


def still_there(pids: Sequence[int]) -> List[int]:
    return alive_of(pids, [alive(pid) for pid in pids])


def alive_of(pids: Sequence[int], flags: Sequence[bool]) -> List[int]:
    """The pids whose flag says they are still there."""
    return [pid for pid, up in zip(pids, flags) if up]


def end_all(pids: Sequence[int], clock: Clock) -> None:
    """TERM to `pids`, then KILL to those still there ten seconds later -- or at once, should the watchdog be ended
    meanwhile: no descendant outlives it."""
    left = list(pids)
    try:
        send_all(left, signal.SIGTERM)
        for _ in range(KILL_AFTER):
            left = still_there(left)
            if not left:
                return
            clock.sleep(0.5)
    finally:
        send_all(still_there(left), signal.SIGKILL)


def report_groups(groups: Sequence[int], runner: Runner, env: Mapping[str, str]) -> None:
    """Each process group's report (stall-report.sh): what its processes were doing."""
    for group in groups:
        runner.run(Command(["bash", REPORT, str(group)], env))


def declare_stalled(w: Watch, quiet: int, pids: List[int]) -> None:
    """Say it, and end the descendants (in groups of their own only, with KINOWO_STALL_GROUPS)."""
    w.files.append_text(w.stalled, w.label + "\n")
    print(f"STALLED: {w.label} (no progress for {quiet}s: no CPU in its processes, no output, no progress mark)",
          file=sys.stderr, flush=True)
    groups, ended = other_groups(w.root, pids) if w.groups else ([], pids)
    report_groups(groups, w.runner, w.env)
    end_all(ended, w.clock)


def progressed(last: Optional[Dict[int, int]], now: Dict[int, int], need: int, runnable: bool, written: bool) -> bool:
    """Whether a step moved since the last poll: its first poll (no baseline yet), CPU of `need` centiseconds or more
    in the tree (children that came and went included: `cpu_window`), a runnable process, or a progress mark or log written
    (coupling-ratchet-mutation-test passed alone in 670 s and was STALLED in a pre-push run, 2026-12-24)."""
    return last is None or cpu_moved(last, now, need) or runnable or written


def written_since(path: str, mark: float, written: Callable[[str, float], bool]) -> bool:
    """Whether the path, when one is named, was written since the mark."""
    return bool(path) and written(path, mark)


def made_progress(w: Watch, pids: Sequence[int], last: Optional[Dict[int, int]], now: Dict[int, int], mark: float) -> bool:
    """Whether the step moved since the last poll (the first poll, with no baseline yet, counts)."""
    written = (written_since(w.progress, mark, lambda path, at: newer_than(w.files, path, at))
               or written_since(w.directory, mark, lambda path, at: log_written(w.files, path, at)))
    return progressed(last, now, w.need, any_runnable(pids), written)


def quiet_after(quiet: int, poll: float, moved: bool) -> int:
    """The seconds without progress after a poll: none once it moved."""
    return 0 if moved else int(quiet + poll + 0.5)


def watched_pids(tree: Sequence[int], own: Set[int]) -> List[int]:
    """The root's descendants (the root itself leads `tree`), less the watchdog's own."""
    return [p for p in tree[1:] if p not in own]


def stalled(moved: bool, quiet: int, bound: float) -> bool:
    """Whether the step is declared stalled: it did not move this poll and has been quiet for the bound."""
    return not moved and quiet >= bound


def watch_loop(w: Watch, mark: str) -> None:
    flag = children_flag()
    last, quiet = None, 0
    while alive(w.root):
        w.clock.sleep(w.poll)
        pids = watched_pids(tree_pids(w.root), set(tree_pids(own_pid())))
        now = cpu_each(pids, flag)
        moved = made_progress(w, pids, last, now, w.files.mtime(mark))
        quiet = quiet_after(quiet, w.poll, moved)
        w.files.touch(mark)
        last = now
        if stalled(moved, quiet, w.bound):
            declare_stalled(w, quiet, pids)
            return


def end_on_signals() -> None:
    """The watchdog ends (through its finally clauses) on each of ENDING_SIGNALS."""
    sys.unraisablehook = stop_again
    for signum in ENDING_SIGNALS:
        signal.signal(signum, stop)


def watch(w: Watch) -> int:
    end_on_signals()
    mark = os.path.join(w.tmpdir, f"stall-mark.{own_pid()}")
    try:
        w.files.write_text(mark, "")
        watch_loop(w, mark)
    except SystemExit:
        pass
    finally:
        w.files.remove(mark)
    return 0


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    if list(argv[:1]) != ["watch"]:
        print((__doc__ or "").rstrip("\n"))
        return 2
    args = list(argv[1:])
    if len(args) < 4:
        print(USAGE, file=sys.stderr)
        return 2
    args += [""] * (6 - len(args))
    return watch(Watch(int(args[0]), float(args[1]), args[2], args[3], args[4], args[5],
                       float(env.get("KINOWO_STALL_POLL_SECONDS", "30")), int(env.get("KINOWO_STALL_CPU_CENTIS", "100")),
                       env.get("KINOWO_STALL_GROUPS", "") == "1", env.get("TMPDIR", "/tmp"), Files.here(),
                       SystemClock(), SubprocessRunner(), env))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], environment()))
