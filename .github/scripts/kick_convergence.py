#!/usr/bin/env python3
"""Dispatch each convergence suite whose verdict this push could change — and ONLY those.

WHY. Each suite runs in one lane that finishes the run in flight and keeps a single run
pending behind it; every newer dispatch replaces the pending one. Main used to dispatch
on EVERY green push, so a push that touched only the iOS app or a Grafana panel evicted
the pending run of the pipeline commit before it — measured 2026-08-31..09-24: 239 of 398
`Country convergence` runs and 253 of 388 `US convergence` runs ended cancelled, ~78% of
them without ever reaching a runner, while only 44% of main's commits (525 of 1,201)
touched a path that can change a verdict. A push that cannot change the answer now leaves
the pending run alone, and costs nothing.

"Since when?" is asked of the SUITE, not of the push: the base is the head of the suite's
newest run. Main's own lane cancels superseded pushes, so a push's `before` can skip over
commits whose Main run never reached this job — diffing from the suite's last run cannot.
No base, or a base this checkout does not contain, dispatches: an extra verification run
is cheap next to a pipeline change that never gets one.

A refused dispatch fails the job (after the other suites are tried): a green job that dispatched nothing reads as
"nothing to verify" when a pipeline change went unverified. A 5xx is GitHub's own blip (2026-10-12: one HTTP 500 left a
pipeline push unverified), and a spent API rate limit (2026-10-15: run 38818736115) resets within the hour, so the
dispatcher (scripts/lib/vcs/tool_dispatch.py) retries it, twice, after a pause (DISPATCH_RETRY_SECONDS), and waits a near
rate-limit reset out; any other refusal (403, 404, 422) fails at once. Every gh read is bounded by this process, not
timeout(1): stock macOS has none, and there every read of a suite's last run failed, so a local run dispatched every
suite whatever the push touched.

Usage: kick_convergence.py <head-sha> <ref> <workflow name>...  (.github/scripts/kick-convergence.sh, the name main.yml runs)
KICK_CONVERGENCE_GH_TIMEOUT (60 s) bounds the read of each suite's last run, KICK_CONVERGENCE_REUSE_TIMEOUT (180 s) the
search for a run to reuse.
Tested by ConvergenceDispatchGateSpec and .github/scripts/kick_convergence_test.py against a scratch repository and a
fake `gh`."""
from __future__ import annotations

import os
import sys
from typing import List, Mapping, Optional, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "..", "..", "scripts", "lib"))
from processes import machine  # noqa: E402
from vcs import tool_dispatch  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402

IDENTITY = "Identity model convergence"


def suite_step(workflow: str, base: str, head: str, diff: Optional[tool_process.Captured]) -> tuple[bool, str]:
    """(dispatch, the line said) for a suite's last run `base` (empty: none) and the diff since it (None: base missing or
    unknown to git). Only a diff that succeeded and says no pipeline path changed leaves the suite undispatched: a
    missing base, a failed diff and a change all dispatch, the safe direction."""
    if diff is None:
        return True, f"{workflow}: no earlier run to diff against (base '{base or 'none'}') — dispatching"
    if diff.code != 0:
        return True, f"{workflow}: could not diff {base[:9]}..{head[:9]} — dispatching"
    if diff.stdout.strip() == "true":
        return True, f"{workflow}: pipeline paths changed since {base[:9]} — dispatching for {head[:9]}"
    return False, (f"{workflow}: nothing since {base[:9]} can change its verdict — not dispatched, so the run already "
                   "pending keeps its place")


def reuse_search(head: str, env: Mapping[str, str]) -> Tuple[List[str], float]:
    """The finder's argv for `head` -- $CONVERGENCE_REUSE_FINDER or the repository's -- and its timeout, from
    $KICK_CONVERGENCE_REUSE_TIMEOUT (180 s)."""
    finder = env.get("CONVERGENCE_REUSE_FINDER") or os.path.join(HERE, "..", "..", "scripts", "ci", "convergence_reuse.py")
    return [finder, "find", "--sha", head], float(env.get("KICK_CONVERGENCE_REUSE_TIMEOUT") or 180)


def run_id_in(code: int, stdout: str) -> str:
    """The run id the finder printed, or "" for a failed search or an answer that is no run id."""
    found = stdout.strip() if code == 0 else ""
    return found if found.isdigit() else ""


class Commands:
    """The commands a kick runs, one effect a method, with its environment."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
        self.runner, self.env = runner, env

    def diff_since(self, base: str, head: str, matcher: str, paths: str) -> tool_process.Captured:
        """The matcher's answer over the names of what changed between `base` and `head`."""
        return self.runner.capture(tool_process.Command(
            ["bash", "-c", 'set -o pipefail; git diff --name-only "$1" "$2" | "$3" "$4"', "diff", base, head, matcher, paths],
            self.env))

    def succeeds(self, argv: List[str]) -> bool:
        return self.runner.capture(tool_process.Command(argv, self.env)).code == 0

    def captured(self, argv: List[str], timeout: float) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(argv, self.env, timeout=timeout))


class Kick:
    def __init__(self, head: str, ref: str, env: Mapping[str, str], runner: tool_process.Runner,
                 dispatcher: tool_dispatch.Dispatcher, files: Files) -> None:
        self.head, self.ref, self.env, self.runner, self.dispatcher = head, ref, env, runner, dispatcher
        self.paths = env.get("CONVERGENCE_PATHS_FILE") or os.path.join(HERE, "..", "convergence-paths.txt")
        self.matcher = env.get("CHANGED_PATHS_MATCHER") or os.path.join(HERE, "..", "actions", "changed-paths",
                                                                          "matches.sh")
        self.gh = tool_github.GitHub(runner, env, files, "gh")
        self.commands = Commands(runner, env)
        self.failed = False

    def suite(self, workflow: str) -> None:
        """THE SUITE'S NEWEST RUN ON THIS BRANCH: never a measurement's (measure/*) or another branch's run, whose head
        can sit past every pipeline change since main's last run (2026-10-28: a measure run's head made six hours of
        main's pushes look unchanged, and main got no convergence verdict at all). An unreadable last run leaves no
        base, which DISPATCHES -- the safe direction."""
        base = (self.gh.read(["run", "list", "--workflow", workflow, "--branch", self.ref, "--limit", "1",
                              "--json", "headSha", "--jq", '.[0].headSha // ""'],
                             float(self.env.get("KICK_CONVERGENCE_GH_TIMEOUT") or 60), quiet=True) or "").strip()
        known = bool(base) and self.commands.succeeds(["git", "cat-file", "-e", f"{base}^{{commit}}"])
        diff = self.commands.diff_since(base, self.head, self.matcher, self.paths) if known else None
        dispatch, said = suite_step(workflow, base, self.head, diff)
        print(said)
        if dispatch:
            self.dispatch(workflow)

    def dispatch(self, workflow: str) -> None:
        """A RUN OF THIS COMMIT ALREADY QUEUED OR RUNNING judges it: a second one only waits behind it in the lane,
        then runs in full (run 3656: 54 min queued behind 3653, the same commit, which the daily run had dispatched
        39 s earlier). An unreadable list dispatches, the safe direction."""
        running = self.dispatcher.in_flight(workflow, self.ref, self.head)
        if running:
            print(f"{workflow}: run {running} for {self.head[:9]} is already queued or running -- not dispatched again",
                  flush=True)
            return
        reuse = self.reuse_hint(workflow)
        if reuse:
            print(f"{workflow}: run {reuse} ran this tree's whole suite -- dispatching it as reuse-run={reuse} (the "
                  "run's preflight checks it)", flush=True)
        if not self.dispatcher.dispatch(workflow, self.ref, ["-f", f"reuse-run={reuse}"] if reuse else []):
            print(f"::error::could not dispatch {workflow}", flush=True)
            self.failed = True

    def reuse_hint(self, workflow: str) -> str:
        """A VERDICT ALREADY PROVEN (scripts/ci/convergence_reuse.py): the identity model's suite is dispatched naming
        the newest green run whose facts carry this commit's tree key -- a landing check's, usually of this very
        commit -- and that run's preflight decides whether it holds; this is only the hint. No hint, a failed or slow
        search, an answer that is no run id: the plain dispatch (the full suite, the safe direction)."""
        if workflow != IDENTITY:
            return ""
        argv, timeout = reuse_search(self.head, self.env)
        done = self.commands.captured(argv, timeout)
        return run_id_in(done.code, done.stdout)


def main(argv: List[str], env: Mapping[str, str]) -> int:
    if len(argv) < 2:
        print("usage: kick-convergence.sh <head-sha> <ref> <workflow name>...", file=sys.stderr)
        return 2
    runner = tool_process.SubprocessRunner()
    files = Files.here()
    dispatcher = tool_dispatch.Dispatcher(tool_github.GitHub(runner, env, files, env.get("DISPATCH_GH") or "gh"),
                                          tool_dispatch.Settings.of(env), machine)
    kick = Kick(argv[0], argv[1], env, runner, dispatcher, files)
    for workflow in argv[2:]:
        kick.suite(workflow)
        sys.stdout.flush()
    return 1 if kick.failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment())))
