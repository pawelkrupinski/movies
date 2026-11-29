#!/usr/bin/env python3
"""CHECK OUT THE RUN'S COMMIT, a stalled fetch asked again (.github/workflows/country-convergence-leg.yml, "Check out the commit";
a `run:` block until 2026-11-28). The commit is fetched here rather than by actions/checkout so that a stalled fetch is asked again:
GitHub's git server leaves some of a run's ~50 simultaneous depth-1 fetches silent for 5-7 minutes while fetches started later go
through in seconds (run 41872808505: 10 of the 18 rows starting at 17:08:16 waited 303-422 s, the other 8 took 14-20 s; p99 of 1,068
row checkouts 303 s, p50 13 s). An attempt that has not finished in CHECKOUT_ATTEMPT_SECONDS (100) is ended and made again; the
third runs under the job's own ceiling. Everything actions/checkout left that a row reads is here: the tree at the run's commit, its
branch checked out by name (a ref that is no branch: the commit, detached), and the token a later `git fetch` / `git push`
authenticates with. A self-hosted runner's workspace outlives the job: it starts from nothing, as actions/checkout does.

THE BOOTSTRAP: there is no checkout yet, so a sparse actions/checkout first takes scripts/ci (cone mode, THIS file among it) at the run's commit into
.checkout-bootstrap/ of the workspace, which this empties with the rest once it runs. It imports nothing of the repository (no ci_machine, no Files: it is
its own adapter, test/resources/design-rules.tsv). Tested by checkout_commit_test.py (the logic, on recorded processes)
and .github/scripts/row-checkout-test.sh (this file against a local origin whose fetches hang).

  checkout_commit.py        env: CHECKOUT_TOKEN, CHECKOUT_ATTEMPT_SECONDS, GITHUB_WORKSPACE, GITHUB_SERVER_URL, GITHUB_REPOSITORY,
                            GITHUB_REF, GITHUB_SHA"""
from __future__ import annotations

import base64
import os
import subprocess
import sys
import time
from typing import Callable, List, Mapping, Sequence, Tuple

ATTEMPTS = 3
Run = Callable[[Sequence[str]], int]  # argv (run in the workspace) -> status


def target_of(ref: str) -> Tuple[str, str]:
    """(the branch, the local ref the commit is fetched into): no branch for a tag or a pull request ref."""
    if ref.startswith("refs/heads/"):
        branch = ref[len("refs/heads/"):]
        return branch, f"refs/remotes/origin/{branch}"
    return "", "refs/remotes/origin/checkout"


def authorization(token: str) -> str:
    return "AUTHORIZATION: basic " + base64.b64encode(f"x-access-token:{token}".encode()).decode()


def fetch(env: Mapping[str, str], target: str, run: Run, clock: Callable[[], float], remove: Callable[[str], None],
          say: Callable[[str], None]) -> int:
    bound, sha = int(env.get("CHECKOUT_ATTEMPT_SECONDS") or 100), env["GITHUB_SHA"]
    for attempt in range(1, ATTEMPTS + 1):
        limit = 0 if attempt == ATTEMPTS else bound  # 0: no limit but the job's
        started = clock()
        status = run(["timeout", "-k", "10", str(limit), "git", "-c", "protocol.version=2", "fetch", "--no-tags", "--prune",
                      "--no-recurse-submodules", "--depth=1", "origin", f"+{sha}:{target}"])
        elapsed = int(clock() - started)
        if status == 0:
            say(f"fetched {sha} in {elapsed} s (attempt {attempt})")
            return 0
        if attempt == ATTEMPTS:
            say(f"::error::could not fetch {sha} (exit {status})")
            return status
        say(f"::warning::fetch attempt {attempt} ended after {elapsed} s (exit {status}): asking again")
        for lock in ("shallow.lock", "index.lock"):
            remove(os.path.join(env["GITHUB_WORKSPACE"], ".git", lock))
    return 0


def checkout(env: Mapping[str, str], remove: Callable[[str], None], run: Run, capture: Callable[[Sequence[str]], str],
             clock: Callable[[], float], say: Callable[[str], None]) -> int:
    server, (branch, target) = env["GITHUB_SERVER_URL"], target_of(env.get("GITHUB_REF", ""))
    setup: List[List[str]] = [
        ["find", ".", "-mindepth", "1", "-maxdepth", "1", "-exec", "rm", "-rf", "{}", "+"],
        ["git", "init", "-q", "."], ["git", "config", "--local", "gc.auto", "0"],
        ["git", "remote", "add", "origin", f"{server}/{env['GITHUB_REPOSITORY']}"],
        ["git", "config", "--local", f"http.{server}/.extraheader", authorization(env["CHECKOUT_TOKEN"])]]
    for command in setup:
        status = run(command)
        if status != 0:
            return status
    status = fetch(env, target, run, clock, remove, say)
    if status != 0:
        return status
    status = run(["git", "checkout", "-q", "--force", "-B", branch, target] if branch
                 else ["git", "checkout", "-q", "--force", "--detach", env["GITHUB_SHA"]])
    if status == 0:
        say(f"checked out {capture(['git', 'rev-parse', 'HEAD'])}{' as ' + branch if branch else ''}")
    return status


def remove_if_present(path: str) -> None:
    try:
        os.remove(path)
    except FileNotFoundError:
        pass


def main() -> int:
    """The composition root: the environment, the disk, git and the clock."""
    env = os.environ
    workspace = env["GITHUB_WORKSPACE"]
    return checkout(env, remove_if_present, lambda argv: subprocess.run(list(argv), cwd=workspace).returncode,
                    lambda argv: subprocess.run(list(argv), cwd=workspace, capture_output=True, text=True).stdout.strip(),
                    time.time, print)


if __name__ == "__main__":
    sys.exit(main())
