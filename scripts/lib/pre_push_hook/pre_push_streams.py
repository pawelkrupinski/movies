"""THE CHECKS SIDE BY SIDE (scripts/hooks/pre-push's header: `PREPUSH_SERIAL`): the selected checks in THREE STREAMS that share
nothing, each serial inside -- the JVM checks (sbt, the identity area, the heavy rows: one sbt server and one set of target/
directories, and `concepts`, which asks sbt-warm for the Scala units), the script self-tests (bash and Python, their own pool
under the run's governor ticket), and every other check (the light Python and JS ratchets, read-only over the checkout).
A hook run was the sum of them (2026-12-30: 55 s light + 97 s scripttests + 308 s sbt + the identity area, serial); side by
side it is the longest stream. The CI job has run scripttests beside the rest since 2026-11-18 (scripts/ci/hook_beside.py).

- The stream holding the first JVM check (else the first) keeps the terminal; the others' lines are held whole, each check with
  its own duration and step marks (real epochs), and said in the list's order once the first ends -- no two streams interleave.
- A check failing in any stream refuses the push, named, as serially: the streams share the loop's `failed` / `stalled` /
  `known` lists, every check runs, and the verdict reads them. A stream that crashes fails every check it still owed, said.
- Each check's stall watchdog judges its own process tree (pre_push_checks.run_one), so a busy stream never hides another's stall.
- The script self-tests' TREE CHECK (run-script-tests: the checkout's state before and after, a new path put on a test) is off
  beside the others, as hook_beside.py turns it off in CI: another stream's check writes the checkout (the GitOps manifests
  `infra/bin/fetch-gitops` puts in infra/kubernetes, node_modules), and the check moves each new path aside while it re-runs the
  candidates. Main's `Tool self-tests` keep it on, over every test.
- PREPUSH_SERIAL=1 runs them one after another, as before (the measure's baseline, a bisect of an order-dependent test)."""
from __future__ import annotations

import threading
from dataclasses import replace
from typing import List, Sequence

from pre_push_hook import pre_push_checks as running
from pre_push_hook.plan.pre_push_repo import Recorded

JVM = ("concepts", "sbt", "identity", "flipbacklog", "identitydrift", "itrest", "itidentity", "e2ecorpus")
SCRIPT_TESTS = ("scripttests",)
NO_TREE_CHECK = {"RUN_SCRIPT_TESTS_TREE_CHECK": "0"}


def kind_of(check: str) -> str:
    """The stream a check belongs to."""
    if check in JVM:
        return "jvm"
    return "scripts" if check in SCRIPT_TESTS else "light"


def streams_of(checks: Sequence[str]) -> List[List[str]]:
    """The selected checks as streams, the JVM one (which keeps the terminal) first, each in the selection's order; none empty."""
    kinds = [kind_of(c) for c in checks]
    return [[c for c, k in zip(checks, kinds) if k == kind] for kind in ("jvm", "light", "scripts") if kind in kinds]


def beside(loop: running.Loop, stream: Sequence[str]) -> running.Loop:
    """The loop a stream runs under: its lines held, its checks' output captured, the self-tests' tree check off."""
    extra = NO_TREE_CHECK if any(c in SCRIPT_TESTS for c in stream) else {}
    return replace(loop, say=Recorded(), captured=True, extra_env=dict(loop.extra_env, **extra))


def crashed(loop: running.Loop, stream: Sequence[str], error: BaseException) -> None:
    """A stream that raised: its checks fail, said, so the push is refused and names them."""
    loop.say.warn(f"{' '.join(stream)}: the stream crashed ({error!r}): its checks count as FAILED")
    loop.failed.extend(c for c in stream if c not in loop.failed)


def drive(loop: running.Loop, stream: Sequence[str], skipped: Sequence[str]) -> None:
    try:
        running.run_all(loop, stream, skipped)
    except Exception as error:  # noqa: BLE001  (the thread's end: said, and its checks fail)
        crashed(loop, stream, error)


def run_checks(loop: running.Loop, checks: Sequence[str], skipped: Sequence[str], serial: bool) -> None:
    """Every check run, the streams side by side unless `serial` (or one stream is all there is)."""
    streams = [] if serial else streams_of(checks)
    if len(streams) < 2:
        running.run_all(loop, checks, skipped)
        return
    loop.say.log("checks side by side, " + " | ".join(" ".join(s) for s in streams)
                 + ": the later streams' lines come whole once the first has ended (PREPUSH_SERIAL=1 runs them in turn)")
    held = [(stream, beside(loop, stream)) for stream in streams[1:]]
    threads = [threading.Thread(target=drive, args=(own, stream, skipped), daemon=True, name=f"checks-{stream[0]}")
               for stream, own in held]
    try:
        for thread in threads:
            thread.start()
        running.run_all(loop, streams[0], skipped)
        for thread in threads:
            thread.join()
    except BaseException:
        loop.checks.stop_all()
        raise
    for _, own in held:
        say_held(own, loop)


def say_held(own: running.Loop, loop: running.Loop) -> None:
    if isinstance(own.say, Recorded):
        loop.say.flush()
        own.say.replay(loop.say)

