#!/usr/bin/env python3
# Purpose: The drift skip gate: which countries' takes-drift rows a push on main may leave out, by its footprint (fail-closed)
"""THE DRIFT SKIP GATE (the owner, 2026-12-03: "reduce the runner time of Main's identity drift legs without losing the
check"): which countries' `takes-drift` rows a run of Identity takes on main may leave out, because nothing the
range since the previous run changed can reach that country's replay. FAIL-CLOSED, as the takes skip gate
(scripts/ci/takes_skip_gate.py) is: it answers SKIP for a country only when every condition below holds and was
positively checked; anything else -- a condition that fails, a read that errors, an input missing -- is RUN for every
country. It never decides a verdict itself.

SKIP for country C needs ALL of:
  1. the mode is shadow or enforce (off, unset, anything else: RUN);
  2. `since` -- the head of the previous run of Identity takes on main this gate answered for (its own `drift skip gate`
     status names it, `run <id>`, which only this gate's preflight posts on main's full suite; runs between that posted
     none -- the drift debounce's, a takes-only, drift-only or named-recording run -- walked past, never a cancelled or
     skipped one) -- is named, and that run CONCLUDED success (a red or undecided run: RUN, so a red is never skipped
     green);
  3. since and head are distinct full commit names, since is an ancestor of head, and git can diff them;
  4. both runs replay the same pinned pairs (the preflight's `pinned-pairs`, hashed; the previous run's from its
     `drift skip gate` status): a re-pinned recording is a new input of every replay;
  5. no changed path is the drift tooling (TOOLING: the harness's paths, .github/harness-aa-paths.txt, the files that
     plan or judge the rows, this gate among them, and every file the convergence workflows run -- the generated block
     of .github/convergence-paths.txt) -- a tooling change runs everything;
  6. no changed path that is an input of the replay (identity_drift_check_store.replay_input: the whole tree but what no
     build of worker/Test reads; less NOT_BUILT, the other modules' specs and `it` configs worker/Test never
     compiles) reaches C by identity_impact.path_reach -- the footprint the identity-impact-check tool
     proves (a path of one country's fixtures or venues reaches that country; title-rules.tsv the countries whose loaded
     rows changed; any other path every country). A replay input the footprint says reaches NO country (it leaves out
     http/, which the identity specs never build but the worker does, and a row file whose rows did not change) reaches
     every country here: only a footprint narrowed to named countries is trusted.
Why that is sound: a range that reaches no replay input of C leaves C's replay a function of the same inputs as at
`since` (identity_drift_check.py: "a base whose identity code is the head's has the head's flips"), and `since` was green.

SHADOW (the start, 2026-12-03): every row still runs; the preflight posts each country's answer as the status
`drift skip gate (<country>)`, and `judge` (Identity takes' `verdict complete` job) settles each SKIP against the rows
that ran: a SKIP whose row did not pass is a DISAGREEMENT. ENFORCE once takes-skip-shadow-report.sh --gate
drift says READY (>= 20 SKIPs, none disagreeing): the plan then leaves the skipped countries' rows out (convergence_rows.py
drift_planned) and `verdict complete` expects none of them.

usage: drift_skip_gate.py preflight --mode M --pairs JSON     env: GITHUB_RUN_ID, GITHUB_SHA, GITHUB_REPOSITORY, GH_TOKEN
         reads the previous run of identity-takes.yml on main that ran and that run's `drift skip gate` status, decides,
         posts the statuses on GITHUB_SHA, and prints (GITHUB_OUTPUT lines) `drift-skip=<codes>` (enforce only: the rows the
         plan leaves out), `drift-skip-would=<codes>` (the answer in either mode) and `drift-skip-why=<text>`
       drift_skip_gate.py judge --mode M --would CODES --run ID     each SKIP settled against the run's drift rows
Tested by drift_skip_gate_test.py and drift_skip_gate_mutation_test.py (removing any one check lets a RUN case through)."""
from __future__ import annotations

import hashlib
import os
import re
import sys
from dataclasses import dataclass
from typing import Any, Callable, Dict, List, Mapping, NoReturn, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import convergence_paths  # noqa: E402
import identity_impact  # noqa: E402
from identity_drift_check_store import replay_input  # noqa: E402
from processes import machine  # noqa: E402
import tool_git  # noqa: E402
from vcs import tool_github  # noqa: E402
from seams.tool_files import Files  # noqa: E402

# code -> the country the rows and statuses name (identity-model-convergence.yml's LEG_ROWS)
COUNTRY = {"pl": "poland", "de": "germany", "uk": "united-kingdom", "es": "spain", "us": "united-states"}
CODES = list(identity_impact.COUNTRIES)
HARNESS_PATHS = ".github/harness-aa-paths.txt"
# the drift tooling beyond the harness's own paths: what plans, runs or judges a takes-drift row, and the footprint
TOOLING = ("scripts/ci/drift_skip_gate.py", "scripts/ci/drift_debounce.py", "scripts/ci/identity_impact.py", "scripts/ci/run_drift_row.py",
           "scripts/ci/convergence_rows.py", "scripts/ci/convergence_judge.py", "scripts/ci/convergence_reuse.py",
           "scripts/ci/drift_scenario.py", "test/resources/fixtures/drift-gate-seeds.tsv",
           "test/resources/fixtures/identity-drift-allow.tsv", "test/resources/fixtures/identity-flips-allow.tsv",
           "test/resources/fixtures/identity-flip-backlog.tsv", ".github/workflows/identity-takes.yml",
           ".github/workflows/country-convergence-leg.yml", ".github/workflows/identity-model-convergence.yml")
# Inputs of the drift check's key (replay_input: an exclusion list) that the replay's build never reads: worker/Test
# (`worker/Test/runMain scripts.IdentityDrift`) compiles worker's main, test and fixtures and its dependencies' configs
# build.sbt names -- common, identity, testkit and the rest by `compile`, scrapers and repochecks by `fixtures` -- never
# another module's own specs, any `it` config, itkit (it and fixtures only) or quality (the build's measure). A build.sbt
# change, which could rewire that, is itself an input that reaches every country.
NOT_BUILT = re.compile(r"^(?:(?:base|common|geodata|http|identity|quality|repochecks|scrapers|testkit)/src/test/|"
                       r"[a-z]+/src/it/|itkit/|quality/)")
FULL_NAME = re.compile(r"^[0-9a-f]{40}$")
CONTEXT = "drift skip gate"
TIMEOUT = 60.0


class Run(Exception):
    """The answer RUN for every country, with its reason."""


def require(holds: bool, reason: str) -> None:
    if not holds:
        raise Run(reason)


def pairs_hash(pairs: str) -> str:
    """The pinned pairs (the preflight's JSON) as a short key; empty when none were pinned."""
    text = pairs.strip()
    return "" if text in ("", "{}") else hashlib.sha256(text.encode()).hexdigest()[:12]


def is_tooling(path: str, harness: Sequence[str]) -> bool:
    return path in TOOLING or any(path.startswith(p) for p in harness)


@dataclass(frozen=True)
class Decision:
    would: List[str]   # the codes the gate answers SKIP for
    why: str


def check_inputs(mode: str, since: str, head: str, pairs: str, since_pairs: str) -> None:
    """Conditions 1-4 of the header over the run's own inputs; raises Run."""
    require(mode in ("shadow", "enforce"), f"the mode is {mode!r}, not shadow or enforce")
    require(bool(FULL_NAME.match(since) and FULL_NAME.match(head)),
            "no previous run of this workflow on main that ran and passed" if not since
            else f"no full commit names: {since!r}, {head!r}")
    require(since != head, "the previous run judged this very commit")
    require(bool(pairs_hash(pairs)), "this run pinned no pairs")
    require(pairs_hash(pairs) == since_pairs, f"the pinned pairs changed since {since[:12]} (or are unknown there)")


def check_range(changed: Optional[List[str]], harness: Sequence[str], since: str, head: str) -> List[str]:
    """Conditions 3 (the diff) and 5 (no tooling) over the range's paths; raises Run, else the paths."""
    require(changed is not None, f"git could not diff {since[:12]}..{head[:12]}, or it is no ancestor")
    paths = changed or []
    tooling = [p for p in paths if is_tooling(p, harness)]
    require(not tooling, f"the drift tooling changed: {' '.join(tooling[:3])}")
    return paths


def reached(paths: List[str], reach: Callable[[str], "set[str]"]) -> "set[str]":
    """Condition 6: the countries the replay inputs among `paths` reach (an input reaching none reaches every one)."""
    out: "set[str]" = set()
    for path in paths:
        if replay_input(path) and not NOT_BUILT.match(path):
            out |= reach(path) or set(CODES)
    return out


def decide(mode: str, since: str, head: str, pairs: str, since_pairs: str, changed: Optional[List[str]],
           harness: Sequence[str], reach: Callable[[str], "set[str]"]) -> Decision:
    """The gate's answer over values already read (`changed`: since..head's paths, None when git could not diff them or
    since is no ancestor of head; `reach`: identity_impact.path_reach over that range)."""
    try:
        check_inputs(mode, since, head, pairs, since_pairs)
        paths = check_range(changed, harness, since, head)
        hit = reached(paths, reach)
        said = ",".join(cc for cc in CODES if cc in hit) or "none"
        return Decision([cc for cc in CODES if cc not in hit], f"{len(paths)} path(s) since {since[:12]} reach {said}")
    except Run as why:
        return Decision([], f"RUN every country: {why}")
    except Exception as e:  # noqa: BLE001 -- the gate fails closed on anything it did not foresee
        return Decision([], f"RUN every country: the footprint failed ({type(e).__name__}: {e})")


SINCE_WALK = 10  # earlier runs walked for the newest this gate answered for


def ran_before(run_id: int, runs: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """The newest SINCE_WALK runs before run_id that ran (never a cancelled or skipped one), newest first."""
    return sorted((r for r in runs if int(r.get("databaseId") or 0) < run_id
                   and (r.get("conclusion") or "") not in ("cancelled", "skipped")),
                  key=lambda r: int(r["databaseId"]), reverse=True)[:SINCE_WALK]


def since_of(run_id: int, runs: List[Dict[str, Any]], pairs_of: Callable[[Dict[str, Any]], str]) -> "tuple[Optional[Dict[str, Any]], str]":
    """(the previous run this gate ANSWERED for, the pairs its status records) -- its own `drift skip gate` status names
    it (pairs_of(run) is not empty) -- when it CONCLUDED success, else (None, ""): a red one leaves nothing to skip from.
    Runs between that posted no answer of their own -- the drift debounce's (drift_debounce.py: every drift row left out),
    a takes-only or drift-only run -- are walked past, at most SINCE_WALK runs (never a cancelled or skipped one): the
    range from the answered run covers their commits too. A run before this one still running: (None, "")."""
    for run in ran_before(run_id, runs):
        if run.get("status") != "completed":
            return None, ""
        pairs = pairs_of(run)
        if pairs:
            return (run, pairs) if run.get("conclusion") == "success" else (None, "")
    return None, ""


def pairs_of_status(description: str, run_id: int) -> str:
    """The pairs key the `drift skip gate` status records (`pairs <hash>; run <id>; ...`) when the run it names is
    `run_id`, else empty: a status another run posted says nothing of this one."""
    found = re.match(r"^pairs ([0-9a-f]{12}); run ([0-9]+);", description)
    return found.group(1) if found and int(found.group(2)) == run_id else ""


def judged(mode: str, code: str, would: Sequence[str], rows: Mapping[str, str]) -> "tuple[str, str]":
    """(state, description) of `drift skip gate (<country>)` once the run's rows ended: `rows` maps each of this
    country's takes-drift rows that ran to its conclusion."""
    if code not in would:
        return "success", f"{mode}: gate RUN"
    if mode == "enforce":
        return "success", f"{mode}: gate SKIP, its rows left out"
    if not rows or any(c not in ("success", "failure") for c in rows.values()):
        return "success", f"{mode}: no verdict, its rows did not all decide"
    agree = all(c == "success" for c in rows.values())
    return ("success" if agree else "failure"), f"{mode}: gate SKIP, rows {'passed' if agree else 'failed'} -- " \
                                                 f"{'agree' if agree else 'DISAGREE'}"


# ── the adapters' side: gh and git, handed in by main() ──────────────────────────────────────────────────────────────

ROW = re.compile(r"^takes-drift \(([a-z-]+)\)$")  # a country's one drift row (drift_seeds.py, 2026-12-03)


def country_rows(jobs: List[Dict[str, Any]]) -> Dict[str, Dict[str, str]]:
    """{country: {row: conclusion}} of a run's takes-drift rows (the inner name after ` / `, as GitHub lists a call's)."""
    out: Dict[str, Dict[str, str]] = {}
    for job in jobs:
        name = str(job.get("name") or "").split(" / ")[-1]
        found = ROW.match(name)
        if found:
            out.setdefault(found.group(1), {})[name] = str(job.get("conclusion") or "")
    return out


class Forge:
    """The statuses and runs the gate reads and posts, through gh."""

    def __init__(self, github: tool_github.GitHub, repo: str, sha: str) -> None:
        self.github, self.repo, self.sha = github, repo, sha

    def post(self, context: str, state: str, description: str) -> bool:
        return self.github.succeeds(["api", "-X", "POST", f"repos/{self.repo}/statuses/{self.sha}", "-f", f"state={state}",
                                     "-f", f"context={context}", "-f", f"description={description[:139]}"], TIMEOUT)

    def status(self, sha: str, context: str) -> str:
        answer = self.github.json(["api", f"repos/{self.repo}/commits/{sha}/statuses?per_page=100"], TIMEOUT)
        for status in answer if isinstance(answer, list) else []:
            if isinstance(status, dict) and status.get("context") == context:
                return str(status.get("description") or "")
        return ""

    def runs(self) -> Optional[List[Dict[str, Any]]]:
        """Identity takes' newest runs on main (the previous run that ran is among them)."""
        answer = self.github.json(["run", "list", "--repo", self.repo, "--workflow", "identity-takes.yml", "--branch", "main",
                                   "--limit", "30", "--json", "databaseId,headSha,status,conclusion,updatedAt"], TIMEOUT)
        return answer if isinstance(answer, list) else None

    def jobs(self, run: str) -> Optional[List[Dict[str, Any]]]:
        answer = self.github.json(["run", "view", run, "--repo", self.repo, "--json", "jobs"], TIMEOUT)
        return answer.get("jobs") if isinstance(answer, dict) else None


def harness_prefixes(text: str) -> List[str]:
    """The path prefixes .github/harness-aa-paths.txt lists (its comments aside)."""
    return [line.strip() for line in text.splitlines() if line.strip() and not line.lstrip().startswith("#")]


def run_by_workflows(text: str) -> List[str]:
    """The generated block of .github/convergence-paths.txt: every file the convergence workflows run."""
    return convergence_paths.split(text)[1]


def changed_or_none(repo: tool_git.GitRepo, since: str, head: str) -> Optional[List[str]]:
    try:
        return repo.changed(since, head) if repo.is_ancestor(since, head) else None
    except Exception:  # noqa: BLE001 -- an unreadable range is RUN
        return None


def options(argv: Sequence[str]) -> Dict[str, str]:
    if len(argv) % 2:
        raise ValueError(f"options come in pairs: {' '.join(argv)}")
    return {argv[i].removeprefix("--"): argv[i + 1] for i in range(0, len(argv), 2)}


def cmd_preflight(opts: Mapping[str, str], forge: Forge, repo: tool_git.GitRepo, run_id: int, harness: Sequence[str]) -> int:
    """Read (the previous run, its status, the range) -> decide -> post and print."""
    mode, head, pairs = opts.get("mode", ""), forge.sha, opts.get("pairs", "")
    runs = forge.runs()
    found, since_pairs = since_of(run_id, runs, lambda run: pairs_of_status(
        forge.status(str(run.get("headSha") or ""), CONTEXT), int(run["databaseId"]))) if runs is not None else (None, "")
    since = str(found.get("headSha") or "") if found else ""
    changed = changed_or_none(repo, since, head) if since else None
    decision = decide(mode, since, head, pairs, since_pairs, changed, harness,
                      lambda path: identity_impact.path_reach(path, since, head, ".", repo))
    for context, state, said in statuses(mode, decision, pairs_hash(pairs), run_id):
        forge.post(context, state, said)
    would = ",".join(decision.would)
    print(f"drift-skip={would if mode == 'enforce' else ''}")
    print(f"drift-skip-would={would}")
    print(f"drift-skip-mode={mode}")
    print(f"drift-skip-why={decision.why}")
    print(f"drift skip gate ({mode}): SKIP {would or 'none'} -- {decision.why}", file=sys.stderr)
    return 0


def statuses(mode: str, decision: Decision, pairs: str, run_id: int) -> List["tuple[str, str, str]"]:
    """The preflight's statuses: the pairs it replays and the run (what the next run compares), then each country's
    answer -- a shadow SKIP pending until `judge` settles it against the rows."""
    out = [(CONTEXT, "success", f"pairs {pairs or 'none'}; run {run_id}; {mode}; {decision.why}")]
    for code in CODES:
        state, said = ("pending", f"{mode}: would SKIP, awaiting the rows") if code in decision.would and mode == "shadow" \
            else judged(mode, code, decision.would, {})
        out.append((f"{CONTEXT} ({COUNTRY[code]})", state, said))
    return out


def cmd_judge(opts: Mapping[str, str], forge: Forge) -> int:
    mode, would = opts["mode"], [c for c in opts.get("would", "").split(",") if c]
    if not would:
        return 0
    jobs = forge.jobs(opts["run"])
    rows = country_rows(jobs or [])
    for code in would:
        state, said = judged(mode, code, would, rows.get(COUNTRY[code], {}) if jobs is not None else {})
        forge.post(f"{CONTEXT} ({COUNTRY[code]})", state, said)
        print(f"drift skip gate ({COUNTRY[code]}): {said}")
    return 0


def fail(message: str) -> NoReturn:
    print(f"drift_skip_gate.py: {message}", file=sys.stderr)
    sys.exit(2)


def main(argv: List[str]) -> int:
    """The composition root: gh, git and the environment."""
    if not argv or argv[0] not in ("preflight", "judge"):
        fail("usage: preflight|judge ... (see the header)")
    try:
        opts = options(argv[1:])
    except ValueError as e:
        fail(str(e))
    env = machine.environment()
    forge = Forge(tool_github.GitHub.here(), env.get("GITHUB_REPOSITORY", ""), env.get("GITHUB_SHA", ""))
    if argv[0] == "judge":
        return cmd_judge(opts, forge)
    files = Files.here()
    harness = harness_prefixes(files.read_text(HARNESS_PATHS)) + run_by_workflows(files.read_text(convergence_paths.PATHS))
    return cmd_preflight(opts, forge, tool_git.SubprocessGitRepo.here(), int(env.get("GITHUB_RUN_ID") or 0), harness)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
