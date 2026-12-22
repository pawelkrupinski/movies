#!/usr/bin/env python3
# Purpose: Refuses a lane's hand-back that lacks its evidence (fail-before, what-if, unit run, commit rules, sbt stopped)
"""A LANE'S HAND-BACK EVIDENCE (the owner, 2026-12-03: recurring lane mistakes caught by hand).

  scripts/lane-handback-check <worktree | branch> [--unit-log FILE]...

Judges the lane's range (merge-base with origin/main .. HEAD) and prints one `MISSING:` line for each piece of evidence
that applies and is absent; exit 0 only when none is:
  1. production code (`*/src/main/`, build.sbt, project/) changed: the newest commit touching a test-side file has a
     recorded scripts/fail-before verdict yes/yes (fail-before appends the sha to $KINOWO_FAIL_BEFORE_PROVEN,
     default ~/.cache/kinowo-fail-before-proven.tsv); no test commit at all is missing too;
     a proof of an earlier head CARRIES (`NOTE: ... carried from <sha>`) when the range's `git patch-id` is the same and the
     commits main gained since touch none of the lane's paths or modules' sources and reach no country the lane reaches
     (a commit touching only scripts/hooks, .github, infra, ios, android, docs, .claude or Markdown never does);
  2. identity paths changed (scripts/ci/identity_impact.py names a country): an identity-what-if verdict for the FINAL
     head, done / 0 moved / whole, for every one of pl, de, uk, es, us, each PUBLISHED as an asset of the
     `identity-what-if-verdicts` release (the record is $KINOWO_IDENTITY_CACHE/what-if-verdicts/<head>-<base>.tsv);
  3. a full unit run newer than HEAD: a successful identity-run.yml run (scripts/ci-sbt's measure lane) of the head
     whose title says testUnit, or a --unit-log FILE (the log of `scripts/sbt-warm testUnit`, any module count) written after the head
     commit (or after an earlier head whose proof carries, rule 1) whose every summary (`Tests: succeeded N, failed 0`, `Suites: ... aborted 0`, `Passed: Total N, Failed 0, Errors 0`) is clean, at least one;
  4. `scripts/ci/commit_rules.py` (allowlists and driftguards) is clean over the range;
  5. the landing check's cheap gates (the pyquality, jsquality, catalogue, nosync ... ratchets and generated-file checks, selected by
     the changed paths by the pre-push hook's own plan) pass: `scripts/land-precheck --gates-only` over the range (~1 min with a
     Python change; 2026-12-04: a fifth of `check (rest)` refusals were one of them);
  6. the worktree is clean (no uncommitted or untracked file that is not gitignored): commit a wip checkpoint first;
  7. no sbt server runs for the worktree (`scripts/sbt-warm --status`; stop it with `scripts/sbt-warm --stop`).
Git, gh, files and processes go through scripts/lib's ports; $KINOWO_GH names the gh binary."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from typing import List, Mapping, Optional, Sequence, Set

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from cli import tool_cli  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402

from code_tools import production_scala  # noqa: E402
import fail_before  # noqa: E402  (this directory: the script's own, first on sys.path)

# A test-support module's src/main (testkit, itkit) is test code, never production (production_scala.TEST_SUPPORT_MODULES).
_SUPPORT = "|".join(production_scala.TEST_SUPPORT_MODULES)
PRODUCTION = re.compile(rf"^(?!(?:{_SUPPORT})/)(?:.*/)?src/main/|^build\.sbt$|^project/")
TEST_SIDE = re.compile(rf"(^|/)src/(test|it|page)/|^(?:{_SUPPORT})/src/main/|_test\.py$|-test\.sh$|^test/resources/")
# The sources a fail-before test lives in: a commit touching only baselines or other generated test/resources files is no test commit.
TEST_SOURCE = re.compile(rf"(^|/)src/(test|it|fixtures|page)/|^(?:{_SUPPORT})/src/main/|_test\.py$|-test\.sh$")
COUNTRIES = ("pl", "de", "uk", "es", "us")
ANSI = re.compile(r"\x1b\[[0-9;]*[A-Za-z]")
# The summaries the repo's runners print (scripts/sbt-warm, a module's own sbt, the ci-sbt measure lane, each once a module of
# a multi-module run): ScalaTest's `Tests: succeeded N, failed F, ...` and `Suites: completed N, aborted A`, and sbt's own
# `Passed: Total N, Failed F, Errors E, Passed P`. A failing run adds `Failed: Total ...`, `Failed tests:` and TestsFailedException.
SUMMARY_TESTS = re.compile(r"Tests: succeeded \d+, failed (\d+)")
SUMMARY_SUITES = re.compile(r"Suites: completed \d+, aborted (\d+)")
SUMMARY_SBT = re.compile(r"Passed: Total \d+, Failed (\d+), Errors (\d+)")
FAILURE = re.compile(r"Failed: Total \d+|Failed tests:|TestsFailedException|\*\*\* FAILED \*\*\*")
# What cannot move a take or a test of the code: main's commits touching only these never undo a proof.
TOOLING_ONLY = re.compile(r"^(scripts/hooks/|\.github/|infra/|ios/|android/|docs/|\.claude/)|\.md$")
ROOTLESS = {"scripts", ".github", "infra", "ios", "android", "docs", ".claude"}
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
        self.notes: List[str] = []

    def run(self, *argv: str, input: Optional[str] = None) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(list(argv), self.env, cwd=self.lane.root, timeout=300.0, input=input))

    def patch_id(self, base: str, head: str) -> Optional[str]:
        """`git patch-id --stable` of the diff base..head: the same for the same patch over any parent."""
        diff = self.run("git", "diff", base, head).stdout
        if not diff:
            return None
        return first_word(self.run("git", "patch-id", "--stable", input=diff).stdout)

    def carries(self, old: str, new_base: str, new_head: str) -> bool:
        """Whether a proof made for `old` still stands for `new_head` (based on `new_base`): the lane's own patch is the same
        (patch-id of its range), and what main gained between the two bases is out of its scope."""
        old_base = self.repo.merge_base(old, "origin/main")
        if not old_base:
            return False
        if not self.same_patch(old_base, old, new_base, new_head):
            return False
        return self.main_gain_apart(old_base, new_base, new_head)

    def same_patch(self, old_base: str, old: str, new_base: str, new_head: str) -> bool:
        """Whether the lane's own patch (patch-id of its range) is the same on the new base."""
        wanted = self.patch_id(old_base, old)
        return wanted is not None and wanted == self.patch_id(new_base, new_head)

    def main_gain_apart(self, old_base: str, new_base: str, new_head: str) -> bool:
        """Whether what main gained between the two bases is out of the lane's scope and reaches no country it reaches."""
        gained = non_tooling(self.repo.changed(old_base, new_base))
        if not gained:
            return True
        if self.in_scope(gained, set(self.repo.changed(new_base, new_head))):
            return False
        return not self.reached(old_base, new_base, gained) & self.reached(new_base, new_head, None)

    @staticmethod
    def in_scope(gained: Sequence[str], mine: set[str]) -> bool:
        """Whether main's gained paths are the lane's own paths or production / test sources of a module the lane works in."""
        modules = {p.split("/")[0] for p in mine} - ROOTLESS
        return any(p in mine or (p.split("/")[0] in modules and (PRODUCTION.search(p) or TEST_SIDE.search(p))) for p in gained)

    def reached(self, base: str, head: str, paths: Optional[List[str]]) -> set[str]:
        said = self.run("python3", "scripts/ci/identity_impact.py", "countries", base, head, input=lines_input(paths))
        return countries_of(said.stdout)

    def commit_time(self) -> float:
        done = self.run("git", "log", "-1", "--format=%ct", self.lane.head)
        return float(done.stdout.strip() or 0)

    def ran_for_head(self, written: float) -> bool:
        """Whether a run finished at `written` is of the head: after its commit, or after an earlier head (the reflog's)
        whose proof carries over the rebase (`carries`)."""
        return written >= self.commit_time() or self.carried_from_earlier_head(written)

    def carried_from_earlier_head(self, written: float) -> bool:
        """Whether a run finished at `written` is of an earlier head (the reflog's) whose proof carries over the rebase."""
        lines = self.run("git", "reflog", "-n", "50", "--format=%H %ct").stdout.splitlines()
        for old in earlier_heads(lines, written, self.lane.head):
            if self.carries(old, self.lane.base, self.lane.head):
                return True
        return False


def non_tooling(paths: Sequence[str]) -> List[str]:
    """The paths that are not tooling-only (TOOLING_ONLY): what can matter to a proof."""
    return [p for p in paths if not TOOLING_ONLY.search(p)]


def first_word(text: str) -> Optional[str]:
    """The first word of `text`, None when it has none."""
    words = text.split()
    return words[0] if words else None


def lines_input(paths: Optional[List[str]]) -> Optional[str]:
    """`paths` one to a line, as a script reads them on stdin; None for none (the script reads its own range)."""
    return "".join(f"{p}\n" for p in paths) if paths else None


def countries_of(said: str) -> set[str]:
    """The countries of `identity_impact.py countries`' comma-separated answer."""
    return set(said.strip().split(",")) - {""}


def earlier_heads(reflog: List[str], written: float, head: str) -> List[str]:
    """The heads of `<sha> <commit time>` reflog lines that were committed by `written`, other than `head`, sorted."""
    return sorted({sha for sha, ct in (line.split() for line in reflog if line.strip()) if float(ct) <= written} - {head})


def fail_before_missing(ev: Evidence) -> List[str]:
    lane = ev.lane
    if not any(PRODUCTION.search(p) for p in ev.repo.changed(lane.base, lane.head)):
        return []
    tests = [c for c in ev.repo.commits(f"{lane.base}..{lane.head}") if any(TEST_SOURCE.search(p) for p in ev.repo.changed_in(c))]
    if not tests:
        return ["production code changed but no commit touches a test source: the commit gate wants a fail-before test"]
    newest = tests[0]
    proven = fail_before.proven_commits(ev.files, fail_before.proven_path(ev.env))
    if newest in proven:
        return []
    earlier = carried_proof(ev, proven, newest)
    if earlier:
        ev.notes.append(f"fail-before carried from {earlier[:12]} (same patch, main gained nothing in its scope)")
        return []
    return [f"no recorded fail-before yes/yes for the newest test commit {newest[:12]}: run "
            f"`scripts/fail-before {newest[:12]} -- <test command>`"]


def carried_proof(ev: Evidence, proven: Set[str], newest: str) -> Optional[str]:
    """The recorded fail-before commit of an earlier head whose proof still stands for `newest`."""
    return next((p for p in sorted(proven) if ev.repo.resolve(p) and ev.carries(p, ev.lane.base, newest)), None)


def verdict_lines(ev: Evidence, head: str) -> Optional[dict[str, List[str]]]:
    """Each country's newest line of the newest what-if record of `head` (any base); None when it has no record."""
    cache = ev.env.get("KINOWO_IDENTITY_CACHE") or os.path.expanduser("~/.cache/kinowo-identity")
    folder = os.path.join(cache, "what-if-verdicts")
    try:
        names = [n for n in ev.files.names(folder) if n.startswith(f"{head}-")]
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
    found = verdict_lines(ev, lane.head)
    if found is None:
        found = carried_verdicts(ev)
    if found is None:
        return [f"identity paths changed but no identity-what-if verdict is recorded for the final head {lane.head[:12]}: "
                "run scripts/identity-what-if --all over pl, de, uk, es, us"]
    published = ev.gh.asset_names(RELEASE, GH_TIMEOUT, quiet=True) or []
    return [why for cc in COUNTRIES for why in country_missing(cc, found.get(cc), published, lane.head)]


def carried_verdicts(ev: Evidence) -> Optional[dict[str, List[str]]]:
    """The records of an earlier head of this lane (a rebase moved it) that still stand for the head."""
    cache = ev.env.get("KINOWO_IDENTITY_CACHE") or os.path.expanduser("~/.cache/kinowo-identity")
    try:
        names = ev.files.names(os.path.join(cache, "what-if-verdicts"))
    except FileNotFoundError:
        return None
    for old in sorted({n.split("-")[0] for n in names} - {ev.lane.head}):
        if ev.repo.resolve(old) and ev.carries(old, ev.lane.base, ev.lane.head):
            found = verdict_lines(ev, old)
            if found is not None:
                ev.notes.append(f"what-if carried from {old[:12]} (same patch, main gained nothing in its footprint)")
                return found
    return None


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


def unit_log_passed(text: str) -> bool:
    """At least one summary, every summary of every module clean (0 failed, 0 errors, 0 aborted), and no failure line."""
    text = ANSI.sub("", text)
    if FAILURE.search(text):
        return False
    counts = [int(n) for pattern in (SUMMARY_TESTS, SUMMARY_SUITES) for n in pattern.findall(text)]
    sbt = SUMMARY_SBT.findall(text)
    counts += [int(n) for pair in sbt for n in pair]
    return bool(counts) and not any(counts)


def unit_missing(ev: Evidence, logs: Sequence[str]) -> List[str]:
    head = ev.lane.head
    runs = ev.gh.json(["run", "list", "--workflow", "identity-run.yml", "--commit", head, "--json",
                       "conclusion,displayTitle", "--limit", "30"], GH_TIMEOUT, quiet=True) or []
    if any(r.get("conclusion") == "success" and "testUnit" in r.get("displayTitle", "") for r in runs):
        return []
    for path in logs:
        try:
            if ev.ran_for_head(ev.files.mtime(path)) and unit_log_passed(ev.files.read(path).decode(errors="replace")):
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


def dirty_missing(ev: Evidence) -> List[str]:
    """Uncommitted work (tracked or untracked, never a gitignored file) is no hand-back."""
    changed = ev.run("git", "status", "--porcelain").stdout.splitlines()
    return [f"the worktree has {len(changed)} uncommitted change(s) (e.g. {changed[0][3:]}): commit a wip checkpoint first"] if changed else []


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
    return [*fail_before_missing(ev), *what_if_missing(ev), *unit_missing(ev, logs), *rules_missing(ev), *gates_missing(ev), *dirty_missing(ev), *sbt_missing(ev)]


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


def report(lane: Lane, lacks: Sequence[str], notes: Sequence[str]) -> int:
    for why in lacks:
        print(f"MISSING: {why}")
    for note in notes:
        print(f"NOTE: {note}")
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
    gh = tool_github.GitHub(runner, env, tool_files.Files(files, os.getcwd()), env.get("KINOWO_GH") or "gh")
    try:
        ev = Evidence(runner, env, files, lane, repo, gh)
        return report(lane, missing(ev, logs), ev.notes)
    except tool_cli.Interrupted as e:
        return 128 + e.signum


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
