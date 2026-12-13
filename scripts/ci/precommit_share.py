#!/usr/bin/env python3
"""THE LANDING CHECK'S SHARES (.github/workflows/precommit-check.yml): how one job of the check calls the pre-push hook,
and what the hook would run there -- so a job sets up sbt, Node and the tools only when its share has a check to run.

  precommit-share.sh env <share>     the job's hook environment, KEY=VALUE lines for $GITHUB_ENV
  precommit-share.sh checks <share>  the checks the hook runs for <share>, space-separated (none: an empty line)

<share> (SHARES): `sbt` (the sbt check, SBT_CHECKS), `area` (the identity area and the heavy rows, AREA_CHECKS: sbt too, in a
job of their own), `rest` (every selected check but the other shares': the linters and the script self-tests), `identity`,
or `plan` (every check of the jobs after it: the plan job's). The mode is the branch's: check/fast-<id> is agentctl's batch check (--fast-only: the sbt check and the
touched files' linters, all in `rest`), check/verify-<full base sha>-<id> a change's combined-tree verification
(--verify-only, all in `rest` too; its range is `<that sha>..HEAD`, what landed since and the change together),
check/verifyareas-<full base sha>-<id> the same verification plus the area tests (agentctl's MODULE OVERLAP, the owner
2026-11-18: the area shares -- `identity` -- run the change's own checks, --checks-only, over that same range), every
other branch the change's own checks (--checks-only); a red- after check/ (a gate-red fix's: check/red-fast-<id>,
check/red-<id>) changes nothing here. The range is otherwise the change since it left main (`<merge-base with
origin/main>..HEAD`); origin/main is fetched before.

`checks` is the hook's own selection (PREPUSH_LIST=1, scripts/hooks/pre-push), under the very environment `env` gives
the hook step, so a job that sets nothing up for an empty share runs exactly what it ran when it always set up: and its
hook step still runs, so a check this missed fails there for want of sbt rather than going unchecked. The workflow runs
it by the name scripts/ci/precommit-share.sh; tested by precommit_share_test.py beside it (LandingCheckSplitSpec reads
SHARES and the rest's environment here). Standard library only: it runs beside the hook it lists, in whatever tree
holds the two (a test's scratch copy among them)."""
from __future__ import annotations

import os
import subprocess
import sys
from typing import Callable, List, Mapping, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import ci_machine  # noqa: E402

SHARES = ("rest", "sbt", "area", "identity", "plan")
# THE SBT AND AREA SHARES' CHECKS (the owner, 2026-12-04, landing-time item 3): every check that runs sbt -- the sbt check
# (the `sbt` job's), the identity area (back before landing 2026-12-06) and the heavy rows (the `area` job's, below) -- runs
# beside the linters; `rest` is every other check of the selection, by construction the complement of the two
# (PREPUSH_ONLY there, PREPUSH_ELSEWHERE here), so a check runs exactly once whatever the hook selects.
# Measured over 24 landing checks: sbt p50 183 s (max 487) against scripttests 154 s beside nosync 65 s + pyquality 52 s
# before the split ran serially after the other lints (p50 of the hook 252 s).
SBT_CHECKS = "sbt"
# THE AREA SHARE (the owner, 2026-12-12: "try it and measure"): the identity area and the heavy rows left the sbt share for
# a third job beside it. In one job they ran after the sbt check (run 48943040859: sbt 667 s, then identity 593, itrest
# 97, itidentity 41 = 1401 s); beside it the landing waits for the longer of the two.
AREA_CHECKS = "identity itrest itidentity e2ecorpus"
CHECKS_ONLY = "--checks-only"
HOOK = os.path.join(os.path.dirname(HERE), "hooks", "pre-push")
USAGE = "usage: precommit-share.sh env|checks rest|sbt|area|identity|plan"


class Refused(Exception):
    def __init__(self, text: str, code: int) -> None:
        super().__init__(text)
        self.code = code


def mode_of(ref: str) -> Tuple[str, bool]:
    """The hook's mode the branch names, and whether its area shares run (a verifyareas- round)."""
    for prefix, mode, areas in (("fast-", "--fast-only", False), ("verify-", "--verify-only", False),
                                ("verifyareas-", "--verify-only", True)):
        if ref.startswith(prefix):
            return mode, areas
    return CHECKS_ONLY, False


def share_vars(share: str, mode: str, area_mode: str, range_: str) -> List[Tuple[str, str]]:
    """The job's hook environment."""
    found = [("PREPUSH_MODE", area_mode), ("PREPUSH_RANGE", range_)]
    if share == "rest":
        return found + [("PREPUSH_HEAVY_ROWS", "1"), ("PREPUSH_ELSEWHERE", f"{SBT_CHECKS} {AREA_CHECKS}")]
    if share in ("sbt", "area"):
        return found + [("PREPUSH_HEAVY_ROWS", "1"), ("PREPUSH_ONLY", SBT_CHECKS if share == "sbt" else AREA_CHECKS)]
    return found if share == "plan" else found + [("PREPUSH_ONLY", share)]


Run = Callable[[Sequence[str], Mapping[str, str]], "subprocess.CompletedProcess[str]"]


def run(argv: Sequence[str], env: Mapping[str, str]) -> "subprocess.CompletedProcess[str]":
    """A command's stdout captured, its stderr passed on."""
    return ci_machine.run(argv, stdout=ci_machine.PIPE, env=env)


class Share:
    def __init__(self, runner: Run, env: Mapping[str, str]) -> None:
        self.runner = runner
        self.env = env

    def git(self, *args: str) -> Optional[str]:
        done = self.runner(["git", *args], self.env)
        return done.stdout if done.returncode == 0 else None

    def ref(self) -> str:
        ref = self.env.get("GITHUB_REF_NAME") or (self.git("rev-parse", "--abbrev-ref", "HEAD") or "").strip()
        # a gate-red fix's check is check/red-<the rest>: the prefix names the runner lane, not the mode
        ref = ref[len("check/"):] if ref.startswith("check/") else ref
        return ref[len("red-"):] if ref.startswith("red-") else ref

    def range_of(self, ref: str, mode: str) -> str:
        if mode != "--verify-only":
            base = self.git("merge-base", "HEAD", "origin/main")
            if base is None:
                raise Refused("precommit-share.sh: no merge-base of HEAD and origin/main", 1)
            return f"{base.strip()}..HEAD"
        full = ref[len("verifyareas-"):] if ref.startswith("verifyareas-") else ref[len("verify-"):]
        full = full[:40]
        if self.git("rev-parse", "--verify", "-q", f"{full}^{{commit}}") is None:
            raise Refused(f"precommit-share.sh: {ref} names no commit ({full})", 1)
        return f"{full}..HEAD"

    def listed(self, variables: Sequence[Tuple[str, str]], mode: str, range_: str) -> List[str]:
        """The hook's own selection (PREPUSH_LIST=1) under `variables`."""
        env = {**self.env, **dict(variables), "PREPUSH_LIST": "1"}
        done = self.runner([HOOK, mode, range_], env)
        if done.returncode != 0:
            raise Refused("", done.returncode)
        return [line for line in done.stdout.split("\n") if line]

    def answer(self, what: str, share: str) -> str:
        ref = self.ref()
        mode, areas = mode_of(ref)
        range_ = self.range_of(ref, mode)
        # the area shares of a verifyareas- round: the change's own checks of the area, over the verification's range
        area_mode = CHECKS_ONLY if areas and share == "identity" else mode
        variables = share_vars(share, mode, area_mode, range_)
        if what == "env":
            return "".join(f"{k}={v}\n" for k, v in variables)
        # the fast-only and verify-only sets are the sbt check and the linters, the rest's and the sbt share's (the area
        # share's whatever of AREA_CHECKS the mode selects): nothing for another share (a verifyareas- round's identity
        # share aside: the area's own checks)
        if area_mode != CHECKS_ONLY and share not in ("rest", "sbt", "area", "plan"):
            return "\n"
        checks = self.listed(variables, area_mode, range_)
        if areas and share == "plan":  # the plan names the area the identity share runs
            checks += self.listed(share_vars("identity", mode, CHECKS_ONLY, range_), CHECKS_ONLY, range_)
        return " ".join(checks) + "\n"


def refusal(argv: Sequence[str]) -> Optional[str]:
    if len(argv) != 2 or argv[0] not in ("env", "checks") or argv[1] not in SHARES:
        return USAGE
    return None


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    usage = refusal(argv)
    if usage:
        print(usage, file=sys.stderr)
        return 2
    try:
        sys.stdout.write(Share(run, env).answer(argv[0], argv[1]))
    except Refused as why:
        if str(why):
            print(why, file=sys.stderr)
        return why.code
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(ci_machine.environment())))
