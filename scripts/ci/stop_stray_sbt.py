#!/usr/bin/env python3
"""stop-stray-sbt.sh: end every JVM an earlier step left running in this build, so the step about to compile (or the
cache save about to read target/) is the build's only writer.

Why: a runner may go on to the next step when a step outlives its `timeout-minutes` while the step's processes run on
in the job container. Convergence run #1880 (germany row, 2026-10-26): the pre-suite fill's sbt passed the fill step's
5 minutes mid-compile (identity's second cycle, no "done compiling"), went on compiling -- the suite's sbt found
identity already compiled, which only the abandoned one could have done -- and reached worker while the suite's sbt
compiled worker into the same classes directory. Two zincs moving and rewriting one module's class files: the suite
failed on "value forCountry is not a member of services.metrics.IdentityModelGauges", a member both the tree and the
restored cache have. Main saves the build cache at the job's end, so a stray writer there poisons every restore.

  scripts/ci/stop-stray-sbt.sh [build root]   # default: the current directory

Ends each `java` (its command line's program) whose working directory is the build root or under it (sbt, and any
JVM it forked), TERM then KILL after 10 s, and prints each one it ended. JVMs of other builds (another job's, another
checkout's) are left alone. Exit 0 whether or not there was one; 1 when one survived KILL.
Tests: scripts/ci/stop_stray_sbt_test.py."""
from __future__ import annotations

import os
import signal
import sys
from typing import Callable, List, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from processes import machine  # noqa: E402

Listing = Callable[[], List[Tuple[int, str, str]]]
POLLS_AFTER_TERM, POLLS_AFTER_KILL, POLL_SECONDS = 100, 50, 0.1


def strays(rows: Sequence[Tuple[int, str, str]], root: str) -> List[int]:
    """The JVMs (a program named java) whose working directory is the build root or under it."""
    return [pid for pid, program, cwd in rows
            if os.path.basename(program) == "java" and (cwd == root or cwd.startswith(root + "/"))]


def gone_within(pids: Sequence[int], polls: int, alive: Callable[[int], bool], pause: Callable[[float], None]) -> bool:
    """Whether every pid has ended within `polls` looks, `pause`d between them."""
    for _ in range(polls):
        if not any(alive(p) for p in pids):
            return True
        pause(POLL_SECONDS)
    return not any(alive(p) for p in pids)


def main(argv: Sequence[str], listing: Listing, alive: Callable[[int], bool], pause: Callable[[float], None],
         send: Callable[[int, int], bool]) -> int:
    root = os.path.realpath(argv[0] if argv else ".")
    found = strays(listing(), root)
    for pid in found:
        print(f"::warning::ending a JVM an earlier step left running in this build (pid {pid})")
        send(pid, signal.SIGTERM)
    if not found or gone_within(found, POLLS_AFTER_TERM, alive, pause):
        return 0
    for pid in found:
        send(pid, signal.SIGKILL)
    if gone_within(found, POLLS_AFTER_KILL, alive, pause):
        return 0
    print(f"::error::a stray JVM in {root} survived KILL", file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.listing, machine.alive, machine.sleep, machine.send))
