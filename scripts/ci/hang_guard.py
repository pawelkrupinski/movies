#!/usr/bin/env python3
# Purpose: End a suite that has stopped doing anything (no CPU for 20 minutes), after writing its threads down
"""END A HUNG SUITE, WITH ITS THREADS (beside scripts/ci/memory-guard.sh; scripts/ci/run_convergence_suite.py starts both).

Record scrape fixtures #247: two threads waited for each other 14 minutes into the US recording, its JVM used no CPU for
the next five hours, and all the step's 315-minute ceiling could say was "infra, rerun it". A process tree that used
less than 3% of one core over QUIET seconds is hung: no suite waits that long on one answer (the fetch deadlines and
throttle pauses are minutes). Its JVMs' threads, virtual ones included (jstack leaves those out), go to
<dump directory>/threads-<pid>.txt, the stacks inside our own code are printed, one line naming the cause goes to
<reason file>, and the tree is ended (TERM, then KILL).

  hang_guard.py <pid> <reason file> <dump directory>     runs until <pid> is gone"""
from __future__ import annotations

import os
import signal
import sys
from typing import Callable, Dict, List, Protocol, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(os.path.dirname(HERE), "lib")]
from processes import machine  # noqa: E402
from seams.tool_clock import Clock, SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402

SAMPLE, QUIET = 60.0, 20 * 60.0  # seconds
IDLE_CORES = 0.03
OUR_CODE = (" at services.", " at tools.", " at clients.", " at scripts.")
SHOWN = 40  # stacks printed in the job log; the file has every one
Sample = Tuple[float, int]  # when, the tree's CPU so far in centiseconds


class Suite(Protocol):
    """The watched process tree."""

    def alive(self) -> bool: ...

    def cpu_centis(self) -> int: ...

    def dump_threads(self, directory: str) -> List[str]: ...

    def end(self) -> None: ...


def hung(samples: Sequence[Sample]) -> bool:
    """Whether the tree has been idle for QUIET seconds up to the last sample. A fall (a child gone, its CPU with it) is
    activity."""
    now, used = samples[-1]
    before = [sample for sample in samples if now - sample[0] >= QUIET]
    if not before:
        return False
    then, used_then = before[-1]
    return 0 <= used - used_then < IDLE_CORES * 100 * (now - then)


def our_stacks(dump: str) -> List[str]:
    """The threads of a dump (blocks apart by a blank line) with a frame of our own code."""
    return [block for block in dump.split("\n\n") if any(frame in block for frame in OUR_CODE)]


def dump_targets(tree: Sequence[int], listed: str, directory: str) -> Dict[str, str]:
    """Where each JVM of the tree writes its threads, by pid. Only what `jcmd -l` lists: jcmd signals any pid it is given."""
    jvms = {line.split()[0] for line in listed.splitlines() if line.strip()}
    return {str(pid): os.path.join(directory, f"threads-{pid}.txt") for pid in tree if str(pid) in jvms}


def watch(suite: Suite, clock: Clock) -> bool:
    """Waits until the suite is gone (False) or hung (True)."""
    samples: List[Sample] = []
    while suite.alive():
        samples.append((clock.monotonic(), suite.cpu_centis()))
        if hung(samples):
            return True
        clock.sleep(SAMPLE)
    return False


def report(files: Files, dumps: Sequence[str], say: Callable[[str], None]) -> None:
    for path in dumps:
        stacks = our_stacks(files.read_text_or(path, ""))  # none: the JVM did not answer jcmd
        say(f"hang guard: {path}: {len(stacks)} thread(s) in our code, {min(len(stacks), SHOWN)} shown")
        for stack in stacks[:SHOWN]:
            say(stack)


def guard(suite: Suite, files: Files, clock: Clock, reason: str, directory: str, say: Callable[[str], None]) -> None:
    if not watch(suite, clock):
        return
    why = f"HUNG, not slow: it used no CPU for {QUIET / 60:.0f} minutes; its threads are in {directory}/threads-*.txt and above"
    report(files, suite.dump_threads(directory), say)
    files.write_text(reason, why + "\n")
    suite.end()


class ProcessTree:
    """The real one: `pid` and everything under it."""

    def __init__(self, pid: int, clock: Clock) -> None:
        self.pid, self.clock = pid, clock

    def alive(self) -> bool:
        return machine.alive(self.pid)

    def cpu_centis(self) -> int:
        return machine.cpu_centis(machine.tree_pids(self.pid), [])

    def dump_threads(self, directory: str) -> List[str]:
        listed = machine.captured(["jcmd", "-l"], timeout=60)[1]
        targets = dump_targets(machine.tree_pids(self.pid), listed, os.path.abspath(directory))
        for pid, path in targets.items():
            machine.captured(["jcmd", pid, "Thread.dump_to_file", "-overwrite", path], timeout=60)
        return list(targets.values())

    def end(self) -> None:
        pids = machine.tree_pids(self.pid)
        signal_all(pids, signal.SIGTERM)
        self.clock.sleep(10)
        signal_all(pids, signal.SIGKILL)


def signal_all(pids: Sequence[int], signum: int) -> None:
    for pid in pids:
        machine.send(pid, signum)


def main(argv: Sequence[str]) -> int:
    if len(argv) != 4 or not argv[1].isdigit():
        print(__doc__, file=sys.stderr)
        return 2
    clock, files = SystemClock(), Files.here()
    files.make_directories(argv[3])
    guard(ProcessTree(int(argv[1]), clock), files, clock, argv[2], argv[3], lambda line: print(line, flush=True))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
