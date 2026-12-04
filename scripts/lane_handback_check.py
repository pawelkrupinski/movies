#!/usr/bin/env python3
# Purpose: Refuses a lane's hand-back that lacks its evidence (fail-before, what-if, unit run, commit rules, sbt stopped)
"""A LANE'S HAND-BACK EVIDENCE (the owner, 2026-12-03: recurring lane mistakes caught by hand).

  scripts/lane-handback-check <worktree | branch> [--unit-log FILE]...

Judges the lane's range (merge-base with origin/main .. HEAD) and prints one `MISSING:` line for each piece of evidence
that applies and is absent; exit 0 only when none is:
  1. production code (`*/src/main/`, build.sbt, project/) changed: the newest commit touching a test-side file has a
     recorded scripts/fail-before verdict yes/yes (fail-before appends the sha to $KINOWO_FAIL_BEFORE_PROVEN,
     default ~/.cache/kinowo-fail-before-proven.tsv); no test commit at all is missing too;
  2. identity paths changed (scripts/ci/identity_impact.py names a country): an identity-what-if verdict for the FINAL
     head, done / 0 moved / whole, for every one of pl, de, uk, es, us, each PUBLISHED as an asset of the
     `identity-what-if-verdicts` release (the record is $KINOWO_IDENTITY_CACHE/what-if-verdicts/<head>-<base>.tsv);
  3. a full unit run newer than HEAD: a successful identity-run.yml run (scripts/ci-sbt's measure lane) of the head
     whose title says testUnit, or a --unit-log FILE (the log of `scripts/sbt-warm testUnit`) written after the head
     commit that ends `Passed: Total N, Failed 0, Errors 0`;
  4. `scripts/ci/commit_rules.py` (allowlists and driftguards) is clean over the range;
  5. the landing check's cheap gates (the pyquality, jsquality, catalogue, nosync ... ratchets and generated-file checks, selected by
     the changed paths by the pre-push hook's own plan) pass: `scripts/land-precheck --gates-only` over the range (~1 min with a
     Python change; 2026-12-04: a fifth of `check (rest)` refusals were one of them);
  6. no sbt server runs for the worktree (`scripts/sbt-warm --status`; stop it with `scripts/sbt-warm --stop`).
Git, gh, files and processes go through scripts/lib's ports; $KINOWO_GH names the gh binary."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from typing import List, Mapping, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from cli import tool_cli  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

import fail_before  # noqa: E402  (this directory: the script's own, first on sys.path)

PRODUCTION = re.compile(r"(^|/)src/main/|^build\.sbt$|^project/")
TEST_SIDE = re.compile(r"(^|/)src/(test|it|page)/|_test\.py$|-test\.sh$|^test/resources/")
COUNTRIES = ("pl", "de", "uk", "es", "us")
UNIT_PASSED = re.compile(r"Passed: Total \d+, Failed 0, Errors 0")
RELEASE = "identity-what-if-verdicts"
GH_TIMEOUT = 60.0


@dataclass(frozen=True)
class Lane:
    root: str
    base: str
    head: str


class Evidence:
    """The ports every check reads through; nothing here decides."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: tool_files.Disk, lane: Lane,
                 repo: tool_git.GitRepo, gh: tool_github.GitHub) -> None:
        self.runner, self.env, self.files, self.lane, self.repo, self.gh = runner, env, files, lane, repo, gh

    def run(self, *argv: str) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(list(argv), self.env, cwd=self.lane.root, timeout=300.0))

    def commit_time(self) -> float:
        done = self.run("git", "log", "-1", "--format=%ct", self.lane.head)
        return float(done.stdout.strip() or 0)


def fail_before_missing(ev: Evidence) -> List[str]:
    lane = ev.lane
    if not any(PRODUCTION.search(p) for p in ev.repo.changed(lane.base, lane.head)):
        return []
    tests = [c for c in ev.repo.commits(f"{lane.base}..{lane.head}") if any(TEST_SIDE.search(p) for p in ev.repo.changed_in(c))]
    if not tests:
        return ["production code changed but no commit touches a test-side file: the commit gate wants a fail-before test"]
    newest = tests[0]
    if newest in fail_before.proven_commits(ev.files, fail_before.proven_path(ev.env)):
        return []
    return [f"no recorded fail-before yes/yes for the newest test commit {newest[:12]}: run "
            f"`scripts/fail-before {newest[:12]} -- <test command>`"]


def verdict_lines(ev: Evidence) -> Optional[dict[str, List[str]]]:
    """Each country's newest line of the newest what-if record of the head (any base); None when it has no record."""
    cache = ev.env.get("KINOWO_IDENTITY_CACHE") or os.path.expanduser("~/.cache/kinowo-identity")
    folder = os.path.join(cache, "what-if-verdicts")
    try:
        names = [n for n in ev.files.names(folder) if n.startswith(f"{ev.lane.head}-")]
    except FileNotFoundError:
        return None
    if not names:
        return None
    newest = max(names, key=lambda n: ev.files.mtime(os.path.join(folder, n)))
    found: dict[str, List[str]] = {}
    for line in ev.files.read(os.path.join(folder, newest)).decode().splitlines():
        fields = line.split("\t")
        if fields[0]:
            found[fields[0]] = fields
    return found


def what_if_missing(ev: Evidence) -> List[str]:
    lane = ev.lane
    reached = ev.run("python3", "scripts/ci/identity_impact.py", "countries", lane.base, lane.head)
    if not reached.stdout.strip():
        return []
    found = verdict_lines(ev)
    if found is None:
        return [f"identity paths changed but no identity-what-if verdict is recorded for the final head {lane.head[:12]}: "
                "run scripts/identity-what-if --all over pl, de, uk, es, us"]
    published = ev.gh.asset_names(RELEASE, GH_TIMEOUT, quiet=True) or []
    return [why for cc in COUNTRIES for why in country_missing(cc, found.get(cc), published, lane.head)]


def country_missing(cc: str, line: Optional[List[str]], published: Sequence[str], head: str) -> List[str]:
    """Why one country's newest what-if line is no evidence: absent, not done / moved takes / only a selection, unpublished."""
    if line is None:
        return [f"what-if {cc}: no verdict for head {head[:12]}"]
    padded = line + [""] * 7
    verdict, moved, mode, asset = (padded[i] for i in (1, 4, 5, 6))
    if verdict != "done" or moved != "0" or "whole" not in mode.split(","):
        return [f"what-if {cc}: verdict {verdict!r}, {moved or '?'} take(s) moved, mode {mode or '?'} (want done, 0, whole)"]
    if asset not in published:
        return [f"what-if {cc}: asset {asset or '(none)'!r} is not published on the {RELEASE} release"]
    return []


def unit_missing(ev: Evidence, logs: Sequence[str]) -> List[str]:
    head = ev.lane.head
    runs = ev.gh.json(["run", "list", "--workflow", "identity-run.yml", "--commit", head, "--json",
                       "conclusion,displayTitle", "--limit", "30"], GH_TIMEOUT, quiet=True) or []
    if any(r.get("conclusion") == "success" and "testUnit" in r.get("displayTitle", "") for r in runs):
        return []
    committed = ev.commit_time()
    for path in logs:
        try:
            if ev.files.mtime(path) >= committed and UNIT_PASSED.search(ev.files.read(path).decode(errors="replace")):
                return []
        except FileNotFoundError:
            continue
    return [f"no full unit run newer than {head[:12]}: a green identity-run.yml testUnit run of it, or "
            "--unit-log <log of `scripts/sbt-warm testUnit`> written after the commit"]


def rules_missing(ev: Evidence) -> List[str]:
    rng = f"{ev.lane.base}..{ev.lane.head}"
    why: List[str] = []
    for rule_set in ("allowlists", "driftguards"):
        done = ev.run("python3", "scripts/ci/commit_rules.py", rule_set, "--range", rng)
        if done.code != 0:
            why.append(f"commit_rules.py {rule_set} refuses {rng}: {(done.stderr or done.stdout).strip()[:400]}")
    return why


def gates_missing(ev: Evidence) -> List[str]:
    """The precheck's gates step over the lane's range: what it refuses or could not check, with its own lines."""
    done = ev.run("scripts/land-precheck", "--gates-only", "--base", ev.lane.base, "--head", ev.lane.head)
    if done.code == 0:
        return []
    verdict = "could not be checked" if done.code == 2 else "refuses the range"
    return [f"the landing check's gates (scripts/land-precheck --gates-only) {verdict}: {(done.stdout or done.stderr).strip()[-600:]}"]


def sbt_missing(ev: Evidence) -> List[str]:
    said = ev.run("scripts/sbt-warm", "--status").stdout.splitlines()
    if said and ": no server" in said[0]:
        return []
    return [f"an sbt server still runs for {ev.lane.root}: `scripts/sbt-warm --stop` in it"]


def branch_root(repo: tool_git.GitRepo, branch: str) -> Optional[str]:
    """The worktree checked out on `branch`."""
    return next((w.path for w in repo.worktrees() if w.branch in (branch, f"refs/heads/{branch}")), None)


def lane_in(repo: tool_git.GitRepo, root: str) -> Optional[Lane]:
    """The lane whose worktree `repo` is: HEAD and its merge-base with origin/main."""
    head, base = repo.resolve("HEAD"), repo.merge_base("HEAD", "origin/main")
    return Lane(root, base, head) if head and base else None


def missing(ev: Evidence, logs: Sequence[str]) -> List[str]:
    return [*fail_before_missing(ev), *what_if_missing(ev), *unit_missing(ev, logs), *rules_missing(ev), *gates_missing(ev), *sbt_missing(ev)]


def parse(argv: Sequence[str]) -> Optional[tuple[str, List[str]]]:
    """(the worktree or branch, the --unit-log files), None for any other shape of arguments."""
    logs: List[str] = []
    targets: List[str] = []
    rest = list(argv)
    while rest:
        arg = rest.pop(0)
        if arg == "--unit-log" and rest:
            logs.append(rest.pop(0))
        elif not arg.startswith("--"):
            targets.append(arg)
        else:
            return None
    return (targets[0], logs) if len(targets) == 1 else None


def report(lane: Lane, lacks: Sequence[str]) -> int:
    for why in lacks:
        print(f"MISSING: {why}")
    print(f"lane-handback-check: {lane.head[:12]} over {lane.base[:12]}: " + (f"{len(lacks)} missing" if lacks else "all evidence present"))
    return 1 if lacks else 0


def main(argv: Sequence[str], environ: Mapping[str, str]) -> int:
    """The composition root: the real runner, git, gh and disk, handed to the checks."""
    tool_cli.raise_on_signals()
    asked = parse(argv)
    if asked is None:
        print("usage: scripts/lane-handback-check <worktree|branch> [--unit-log FILE]...", file=sys.stderr)
        return 2
    target, logs = asked
    runner = tool_git.shared_runner()
    env = {k: v for k, v in environ.items() if not k.startswith("GIT_")}
    files = tool_files.LocalDisk()
    root = os.path.realpath(target) if files.kind(target) == "directory" else branch_root(tool_git.SubprocessGitRepo.here("."), target)
    lane = lane_in(tool_git.SubprocessGitRepo(tool_git.Git(runner, env, root)), root) if root else None
    if lane is None:
        print(f"lane-handback-check: no worktree or branch {target!r} with a base on origin/main", file=sys.stderr)
        return 2
    repo = tool_git.SubprocessGitRepo(tool_git.Git(runner, env, lane.root))
    gh = tool_github.GitHub(runner, env, env.get("KINOWO_GH") or "gh")
    try:
        return report(lane, missing(Evidence(runner, env, files, lane, repo, gh), logs))
    except tool_cli.Interrupted as e:
        return 128 + e.signum


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
