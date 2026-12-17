#!/usr/bin/env python3
"""Waiting on GitHub Actions runs, bounded: the logic behind scripts/ci-wait (its header has the usage); tests:
scripts/ci_wait_test.py. The one implementation: `wait_for_run` reads the same polls in process for the Python tools
(identity-ci-run, identity-measure), which used to run ci-wait as a second process and parse its line back.

A TARGET is one thing waited for -- a run (`--run`), a workflow's run for a commit (`--workflow --sha`), or a
workflow's newest verdict (`--workflow --any-completed`) -- and every poll reads each unresolved target once. A read
is trusted only when it is whole: a run without an id, a sha or a status, a `completed` without a conclusion, a
listing that is not a list -- what `jq` printed as "null null null" the day a hand-written loop took it for a verdict
-- is an UNREADABLE read, asked again, and never an answer. An empty listing is an answer ("no run yet"), never a
verdict. Every gh call is bounded (CI_WAIT_GH_TIMEOUT, 60 s); CI_WAIT_MAX_MISSES (10) unreadable polls in a row end
the wait (exit 2).

CANCELLED. main's runs cancel each other (`cancel-in-progress`): a cancelled run says nothing, and the run that
cancelled it tests a superset. So by default a cancelled run is FOLLOWED to the runs of the same workflow on the same
branch at commits that descend from its own (git, else GitHub's compare API), and the first of them to complete
uncancelled is the verdict, named as superseding the one waited for. A cancelled run nothing superseded is exit 3,
as is any cancelled run under --no-follow.
"""
from __future__ import annotations

import argparse
import enum
import json
import os
import re
import subprocess
import sys
import time
from typing import Any, Callable, Dict, List, Optional, Sequence, Tuple, cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
from seams.tool_clock import Clock, SystemClock  # noqa: E402

EXIT_SUCCESS, EXIT_FAILURE, EXIT_NO_VERDICT, EXIT_CANCELLED = 0, 1, 2, 3
RUN_FIELDS = "databaseId,headSha,headBranch,status,conclusion,workflowName,createdAt,updatedAt"
LIST_LIMIT = 50
GhRun = Callable[[List[str]], Tuple[int, str]]  # gh's arguments -> (exit status, stdout)
GitCheck = Callable[[str, str], "Ancestry"]  # (base, head) -> whether head is base or a descendant of it


def wall_label(clock: Clock) -> str:
    """The clock's wall time as a log line's UTC stamp."""
    return time.strftime("%H:%M:%SZ", time.gmtime(clock.wall()))


def gh_runner(gh_timeout: float) -> GhRun:
    """(argv) -> (exit status, stdout): gh, ended once it outlasts gh_timeout (124, as `bounded` says it)."""

    def run(argv: List[str]) -> Tuple[int, str]:
        try:
            done = subprocess.run([machine.environment().get("KINOWO_GH") or "gh"] + argv, capture_output=True, text=True, timeout=gh_timeout,
                                  stdin=subprocess.DEVNULL)
        except subprocess.TimeoutExpired:
            return 124, ""
        except OSError as e:
            return 127, str(e)
        if done.returncode != 0 and done.stderr.strip():
            say(f"gh {' '.join(argv[:2])}: {done.stderr.strip().splitlines()[-1]}")
        return done.returncode, done.stdout
    return run


def say(message: str) -> None:
    print(f"ci-wait: {message}", file=sys.stderr, flush=True)


class Run:
    def __init__(self, raw: Dict[str, Any]) -> None:
        self.id = raw["databaseId"]
        self.sha = raw["headSha"]
        self.branch = raw.get("headBranch") or ""
        self.status = raw["status"]
        self.conclusion = raw.get("conclusion") or ""
        self.workflow = raw.get("workflowName") or ""
        self.created = raw.get("createdAt") or ""
        self.updated = raw.get("updatedAt") or ""

    @property
    def completed(self) -> bool:
        return self.status == "completed"

    @property
    def cancelled(self) -> bool:
        return self.completed and self.conclusion == "cancelled"

    def state(self) -> str:
        return f"{self.status}/{self.conclusion}" if self.completed else self.status


def whole_run(raw: Any) -> Run | None:
    """The run, or None when the read is not whole enough to act on."""
    if not isinstance(raw, dict):
        return None
    if not isinstance(raw.get("databaseId"), int) or not raw.get("headSha") or not raw.get("status"):
        return None
    if raw["status"] == "completed" and not raw.get("conclusion"):
        return None  # GitHub's run objects lag their jobs by a moment: completed, no conclusion yet
    return Run(raw)


class Ancestry(enum.Enum):
    """Whether one commit is another or a descendant of it."""
    DESCENDS = "descends"
    DIVERGES = "diverges"
    UNKNOWN = "unknown"  # a commit this checkout lacks, GitHub unreachable: asked again, never taken for no


class GitHub:
    """The reads, each None when unreadable. `ancestry(a, b)`: is b a or a descendant of it, as an Ancestry."""

    def __init__(self, gh: GhRun, repo: str | None = None, git: Optional[GitCheck] = None) -> None:
        self.gh = gh
        self.repo = ["--repo", repo] if repo else []
        self.git = git or default_git
        self.known: Dict[Tuple[str, str], Ancestry] = {}

    def _json(self, argv: List[str]) -> Any:
        status, out = self.gh(argv)
        if status != 0:
            return None
        try:
            return json.loads(out) if out.strip() else None
        except ValueError:
            return None

    def view(self, run_id: int) -> Run | None:
        return whole_run(self._json(["run", "view", str(run_id), "--json", RUN_FIELDS] + self.repo))

    def runs(self, workflow: str, branch: str, commit: str | None = None) -> List[Run] | None:
        argv = ["run", "list", "--workflow", workflow, "--branch", branch, "--limit", str(LIST_LIMIT),
                "--json", RUN_FIELDS] + self.repo
        if commit:
            argv += ["--commit", commit]
        raw = self._json(argv)
        if not isinstance(raw, list):
            return None
        runs = [whole_run(r) for r in raw]
        # one run unreadable makes the listing unreadable: dropping it could hide the very run waited for
        return None if any(r is None for r in runs) else cast(List[Run], runs)

    def ancestry(self, base: str, head: str) -> Ancestry:
        if base == head:
            return Ancestry.DESCENDS
        key = (base, head)
        if key not in self.known:
            answer = self.git(base, head)
            if answer is Ancestry.UNKNOWN:
                answer = self._compare(base, head)
            if answer is Ancestry.UNKNOWN:
                return answer
            self.known[key] = answer
        return self.known[key]

    def _compare(self, base: str, head: str) -> Ancestry:
        repo = self.repo[1] if self.repo else "{owner}/{repo}"
        status, out = self.gh(["api", f"repos/{repo}/compare/{base}...{head}", "--jq", ".status"])
        out = out.strip()
        if status != 0 or out not in ("ahead", "identical", "behind", "diverged"):
            return Ancestry.UNKNOWN
        return Ancestry.DESCENDS if out in ("ahead", "identical") else Ancestry.DIVERGES


def default_git(base: str, head: str) -> Ancestry:
    try:
        done = subprocess.run(["git", "merge-base", "--is-ancestor", base, head], capture_output=True, timeout=30)
    except (OSError, subprocess.TimeoutExpired):
        return Ancestry.UNKNOWN
    return {0: Ancestry.DESCENDS, 1: Ancestry.DIVERGES}.get(done.returncode, Ancestry.UNKNOWN)  # 128: a commit this checkout lacks


class Target:
    """One thing waited for. `verdict` is set once it is answered: (run, note) -- the run whose conclusion answers it."""

    def __init__(self, workflow: str = "", branch: str = "main", sha: str = "", run_id: int | None = None,
                 any_completed: bool = False, follow: bool = True, or_later: bool = False, until_green: bool = False):
        self.workflow, self.branch, self.sha, self.run_id = workflow, branch, sha, run_id
        self.any_completed, self.follow = any_completed, follow
        self.or_later = or_later or until_green
        self.until_green = until_green
        self.own: Run | None = None
        self.verdict: Tuple[Run, str] | None = None
        self.cancelled_alone = False
        self.state = ""

    def label(self) -> str:
        if self.run_id and not self.workflow:
            return f"run {self.run_id}"
        return self.workflow + (f" @ {self.sha[:9]}" if self.sha else f" on {self.branch}")


def _line(run: Run) -> str:
    return f"run {run.id} at {run.sha[:9]}: {run.state()}"


def _poll_newest_completed(target: Target, github: GitHub) -> str | None:
    runs = github.runs(target.workflow, target.branch)
    if runs is None:
        return None
    done = sorted((r for r in runs if r.completed and not r.cancelled), key=lambda r: r.created, reverse=True)
    if not done:
        return "no completed run yet"
    target.verdict = (done[0], "")
    return f"newest completed run {done[0].id} at {done[0].sha[:9]}: {done[0].conclusion}"


def _read_own(target: Target, github: GitHub) -> "tuple[bool, list[Run] | None]":
    """Reads the target's own run into `target.own`: (readable, the workflow's listing when it was read on the way)."""
    if target.run_id is not None:
        own = github.view(target.run_id)
        if own is None:
            return False, None
        # a run's workflow, branch and commit are its own: followed, it is to its workflow's later runs on its branch
        target.workflow, target.branch, target.sha, target.own = own.workflow, own.branch, own.sha, own
        return True, None
    runs = github.runs(target.workflow, target.branch)
    if runs is None:
        return False, None
    at_sha = [r for r in runs if r.sha == target.sha]
    if not at_sha and len(runs) >= LIST_LIMIT:
        at_sha = github.runs(target.workflow, target.branch, commit=target.sha)
        if at_sha is None:
            return False, None
    target.own = max(at_sha, key=lambda r: r.created) if at_sha else None
    return True, runs


def _settled(target: Target, own: Run) -> bool:
    """Whether the target's own run, completed, answers it: not cancelled, and green when only green will do."""
    return own.completed and not own.cancelled and not (target.until_green and own.conclusion != "success")


def _own_answer(target: Target) -> str | None:
    """The state line when the target's own run (or its absence) settles this poll without following, else None."""
    own = target.own
    if own is None or not own.completed:
        if target.or_later:
            return None
        return f"no run at {target.sha[:9]} yet" if own is None else _line(own)
    if _settled(target, own):
        target.verdict = (own, "")
        return _line(own)
    if own.cancelled and not target.follow:
        target.verdict = (own, "")
        return f"run {own.id} at {own.sha[:9]}: cancelled"
    return None


def _descendants(target: Target, runs: "list[Run]", github: GitHub) -> "list[Run] | None":
    """The listing's runs at commits descending from the target's (None: ancestry could not be told)."""
    later = []
    for r in (r for r in runs if r.sha != target.sha):
        descends = github.ancestry(target.sha, r.sha)
        if descends is Ancestry.UNKNOWN:
            return None
        if descends is Ancestry.DESCENDS:
            later.append(r)
    return later


def _first_answer(target: Target, candidates: "list[Run]") -> str | None:
    """Sets the verdict to the first candidate that answers it; returns the state line."""
    own = target.own
    answered = [r for r in candidates if r.completed and (r.conclusion == "success" if target.until_green else not r.cancelled)]
    if not answered:
        return None
    first = min(answered, key=lambda r: (r.updated, r.created))
    note = ""
    if own is not None and first.id != own.id:
        note = f"superseded run {own.id} at {own.sha[:9]} ({own.state()})"
    elif own is None:
        note = f"no run at {target.sha[:9]}; first at or after it"
    target.verdict = (first, note)
    return _line(first) + (f" -- {note}" if note else "")


def _unanswered(target: Target, candidates: "list[Run]", later: "list[Run]") -> str:
    """The state line when no candidate has answered: one still running, none yet, or the own run cancelled alone."""
    own = target.own
    running = [r for r in candidates if not r.completed]
    if running:
        newest = max(running, key=lambda r: r.created)
        head = f"{_line(own)}; " if own is not None else f"no run at {target.sha[:9]}; "
        return head + f"waiting on run {newest.id} at {newest.sha[:9]} ({newest.state()})"
    if target.or_later:
        return f"no {'green ' if target.until_green else ''}run at or after {target.sha[:9]} yet"
    # cancelled, and nothing running or done after it: cancelled by hand, or every successor cancelled too
    assert own is not None
    target.verdict = (own, "cancelled; nothing superseded it" if not later else "cancelled; every later run cancelled too")
    target.cancelled_alone = True
    return f"run {own.id} at {own.sha[:9]}: cancelled, nothing superseded it"


def _follow(target: Target, runs: "list[Run] | None", github: GitHub) -> str | None:
    """The runs at the commit's descendants -- every time with --or-later, else because the own run was cancelled."""
    runs = runs if runs is not None else github.runs(target.workflow, target.branch)
    later = None if runs is None else _descendants(target, runs, github)
    if later is None:
        return None
    candidates = ([target.own] if target.own is not None else []) + later
    return _first_answer(target, candidates) or _unanswered(target, candidates, later)


def poll(target: Target, github: GitHub) -> str | None:
    """Reads the target once; sets its verdict when answered. Returns its state line, or None when unreadable."""
    if target.any_completed:
        return _poll_newest_completed(target, github)
    readable, runs = _read_own(target, github)
    if not readable:
        return None
    return _own_answer(target) or _follow(target, runs, github)


def exit_status(targets: List[Target]) -> int:
    conclusions = [t.verdict[0].conclusion if t.verdict else None for t in targets]
    if any(c not in (None, "success", "cancelled") for c in conclusions):
        return EXIT_FAILURE
    if any(c == "cancelled" for c in conclusions):
        return EXIT_CANCELLED
    if any(c is None for c in conclusions):
        return EXIT_NO_VERDICT
    return EXIT_SUCCESS


def parent_alive():
    """Whether the process that started this one still runs: a wait left behind by a killed caller ends itself."""
    parent = os.getppid()
    return lambda: os.getppid() == parent


def _poll_all(targets: List[Target], github: GitHub, clock: Clock) -> bool:
    """Reads every unanswered target once, logging each state change; whether any read was unreadable."""
    unreadable = False
    for t in (t for t in targets if not t.verdict):
        state = poll(t, github)
        if state is None:
            unreadable = True
        elif state != t.state:
            t.state = state
            print(f"{wall_label(clock)} {t.label()}: {state}", file=sys.stderr, flush=True)
    return unreadable


def _verdict_line(t: Target, ended: str) -> str:
    if t.verdict:
        run, note = t.verdict
        return "\t".join([str(run.id), run.sha, run.conclusion, t.workflow or t.label(), note]).rstrip("\t")
    own = t.own
    return "\t".join([str(own.id) if own else "-", own.sha if own else (t.sha or "-"),
                      ended, t.workflow or t.label(), t.state]).rstrip("\t")


def _decided(targets: List[Target]) -> bool:
    """Whether every target is answered, or one has already failed (nothing more to wait for)."""
    failed = any(t.verdict and t.verdict[0].conclusion not in ("success", "cancelled") for t in targets)
    return failed or all(t.verdict for t in targets)


def _stop_reason(misses: int, max_misses: int, clock: Clock, deadline: float, timeout_s: float,
                 caller_alive: Callable[[], bool]) -> str | None:
    """Why the wait ends now, said on stderr (None: it goes on)."""
    if misses >= max_misses:
        say(f"{misses} unreadable reads in a row: no verdict")
        return "unreadable"
    if clock.monotonic() >= deadline:
        say(f"timed out after {timeout_s / 60:g} min")
        return "timeout"
    if not caller_alive():
        say("the caller is gone: stopping")
        return "orphaned"
    return None


def wait(targets: List[Target], github: GitHub, clock: Clock, timeout_s: float, interval_s: float, max_misses: int,
         caller_alive: Callable[[], bool] = lambda: True, out: Callable[[str], object] = print) -> int:
    """Waits on `targets`: each one's verdict line goes to `out` (the tool prints it on stdout), the exit status back."""
    deadline = clock.monotonic() + timeout_s
    misses = 0
    ended: str | None = "pending"
    while True:
        misses = misses + 1 if _poll_all(targets, github, clock) else 0
        if _decided(targets):
            break
        ended = _stop_reason(misses, max_misses, clock, deadline, timeout_s, caller_alive)
        if ended:
            break
        clock.sleep(interval_s)
    for t in targets:
        out(_verdict_line(t, ended or "pending"))
    return exit_status(targets)


def wait_for_run(run: str, timeout: int, poll: int, gh: Any = None, clock: Any = None) -> str | None:
    """A dispatched run waited on, bounded and polled as given (never followed past a cancellation): its conclusion
    (success, failure, cancelled...), or None when it gave none within `timeout` seconds or could not be read (said).
    A deadline already past still reads the run once; a null or partial answer from gh is asked again."""
    timeout = max(timeout, 0)
    github = GitHub(gh or gh_runner(float(machine.environment().get("CI_WAIT_GH_TIMEOUT", "60"))))
    lines: list[str] = []
    status = wait([Target(run_id=int(run), follow=False)], github, clock or SystemClock(), timeout, poll,
                  int(machine.environment().get("CI_WAIT_MAX_MISSES", "10")), out=lines.append)
    if status in (EXIT_SUCCESS, EXIT_FAILURE, EXIT_CANCELLED):
        fields = lines[0].split("\t")
        return fields[2] if len(fields) > 2 else ""
    print(f"dispatch: run {run} gave no conclusion within {timeout}s (or could not be read)", file=sys.stderr)
    return None


def duration(text: str, unit: str) -> float:
    """'90s', '20m', '2h', or a bare number in <unit> ('s' or 'm') -> seconds."""
    m = re.fullmatch(r"(\d+(?:\.\d+)?)([smh]?)", text.strip())
    if not m:
        raise argparse.ArgumentTypeError(f"not a duration: {text}")
    return float(m.group(1)) * {"s": 1, "m": 60, "h": 3600}[m.group(2) or unit]


def resolve_sha(ref: str) -> str:
    if re.fullmatch(r"[0-9a-f]{40}", ref):
        return ref
    try:
        done = subprocess.run(["git", "rev-parse", "--verify", "--quiet", ref + "^{commit}"], capture_output=True,
                              text=True, timeout=30)
    except (OSError, subprocess.TimeoutExpired):
        done = None
    if done is None or done.returncode != 0:
        raise SystemExit(f"ci-wait: --sha {ref}: not a commit this checkout knows (give the full 40-character sha)")
    return done.stdout.strip()


def parse(argv: Sequence[str]) -> argparse.Namespace:
    p = argparse.ArgumentParser(prog="ci-wait", add_help=False)
    p.add_argument("--run", type=int, action="append", default=[])
    p.add_argument("--workflow", action="append", default=[])
    p.add_argument("--sha")
    p.add_argument("--branch", default="main")
    p.add_argument("--any-completed", action="store_true")
    p.add_argument("--or-later", action="store_true")
    p.add_argument("--until-green", action="store_true")
    p.add_argument("--no-follow", action="store_true")
    p.add_argument("--timeout", type=lambda s: duration(s, "m"), default=60 * 60)
    p.add_argument("--interval", type=lambda s: duration(s, "s"),
                   default=float(machine.environment().get("CI_WAIT_POLL_SECONDS", "30")))
    p.add_argument("--repo")
    args = p.parse_args(argv)
    problem = usage_problem(args)
    if problem:
        p.error(problem)
    return args


def usage_problem(args: argparse.Namespace) -> Optional[str]:
    """What is wrong with the options as a whole, None when nothing is."""
    return missing_problem(args) or conflict_problem(args)


def missing_problem(args: argparse.Namespace) -> Optional[str]:
    if not args.run and not args.workflow:
        return "name a --run or a --workflow"
    if args.workflow and not args.sha and not args.any_completed:
        return "--workflow needs --sha <commit> or --any-completed"
    return None


def conflict_problem(args: argparse.Namespace) -> Optional[str]:
    if args.sha and args.any_completed:
        return "--sha and --any-completed are two different questions: pick one"
    if args.no_follow and (args.or_later or args.until_green):
        return "--no-follow waits on one run only: it does not combine with --or-later / --until-green"
    return None


def targets_of(args: argparse.Namespace, sha: str) -> list[Target]:
    """The runs named by id, then the workflows' newest runs on the branch at `sha` (already resolved)."""
    follow, or_later, until_green = not args.no_follow, args.or_later, args.until_green
    targets = [Target(run_id=r, follow=follow, or_later=or_later, until_green=until_green) for r in args.run]
    for w in args.workflow:
        targets.append(Target(workflow=w, branch=args.branch, sha=sha, any_completed=args.any_completed,
                              follow=follow, or_later=or_later, until_green=until_green))
    return targets


def main(argv: Optional[Sequence[str]] = None, gh: Optional[GhRun] = None, git: Optional[GitCheck] = None, clock: Optional[Clock] = None) -> int:
    try:
        args = parse(sys.argv[1:] if argv is None else argv)
    except SystemExit as e:
        return 2 if e.code else 0
    github = GitHub(gh or gh_runner(float(machine.environment().get("CI_WAIT_GH_TIMEOUT", "60"))), args.repo, git)
    try:
        targets = targets_of(args, resolve_sha(args.sha) if args.sha else "")
    except SystemExit as e:  # a --sha that is no commit: no verdict (2), never "a run failed" (1)
        print(e.code, file=sys.stderr)
        return 2
    return wait(targets, github, clock or SystemClock(), args.timeout, args.interval,
                int(machine.environment().get("CI_WAIT_MAX_MISSES", "10")), parent_alive())


if __name__ == "__main__":
    sys.exit(main())
