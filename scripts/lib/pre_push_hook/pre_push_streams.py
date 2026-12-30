"""THE CHECKS' STREAMS (scripts/hooks/pre-push's header: `PREPUSH_SERIAL`; run by pre_push_checks.run_checks): the selected checks
in THREE STREAMS that share nothing, each serial inside -- the JVM checks (sbt, the identity area, the heavy rows: one sbt
server and one set of target/ directories, and `concepts`, which asks sbt-warm for the Scala units), the script self-tests
(bash and Python, their own pool under the run's governor ticket), and every other check (the light Python and JS ratchets,
read-only over the checkout). A hook run was the sum of them (2026-12-30, an 8-commit range: 55 s light + 97 s scripttests +
308 s sbt + 442 s identity area, serial); side by side it is the longest stream. The CI job has run scripttests beside the rest
since 2026-11-18 (scripts/ci/hook_beside.py). Over names only: no process, no thread.

- The JVM stream (else the light one) keeps the terminal; the others' lines are held whole, each check with its own duration
  and step marks (real epochs), and said in stream order once the first ends -- no two streams interleave.
- A check failing in any stream refuses the push, named, as serially: the streams share the loop's `failed` / `stalled` /
  `known` lists, every check runs, and the verdict reads them. A stream that crashes fails every check it still owed, said.
- Each check's stall watchdog judges its own process tree (pre_push_checks.run_one), so a busy stream never hides another's stall.
- The script self-tests' TREE CHECK (run-script-tests: the checkout's state before and after, a new path put on a test) is off
  beside the others, as hook_beside.py turns it off in CI: another stream's check writes the checkout (the GitOps manifests
  `infra/bin/fetch-gitops` puts in infra/kubernetes, node_modules), and the check moves each new path aside while it re-runs the
  candidates. Main's `Tool self-tests` keep it on, over every test.
- PREPUSH_SERIAL=1 runs them one after another, as before (the measure's baseline, a bisect of an order-dependent test)."""
from __future__ import annotations

from typing import Dict, List, Sequence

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


def side_by_side(checks: Sequence[str], serial: bool) -> List[List[str]]:
    """The streams to run side by side; none when asked to run in turn or when one stream is all there is."""
    found = [] if serial else streams_of(checks)
    return found if len(found) > 1 else []


def extra_env(stream: Sequence[str]) -> Dict[str, str]:
    """What a stream's checks get beside the run's variables: the script self-tests' tree check off."""
    return NO_TREE_CHECK if any(c in SCRIPT_TESTS for c in stream) else {}


def announcement(streams_to_run: Sequence[Sequence[str]]) -> str:
    """The line saying the checks run side by side, and how the held streams are said."""
    return ("checks side by side, " + " | ".join(" ".join(stream) for stream in streams_to_run)
            + ": the later streams' lines come whole once the first has ended (PREPUSH_SERIAL=1 runs them in turn)")
