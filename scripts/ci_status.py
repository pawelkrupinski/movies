#!/usr/bin/env python3
"""The logic behind scripts/ci-status (its header has the usage); tests: scripts/ci_status_test.py."""
from __future__ import annotations

import argparse
import datetime
import hashlib
import os
import sys
from typing import Any, Callable, Dict, List, Mapping, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
import tool_git  # noqa: E402
from vcs import tool_github  # noqa: E402
from seams import tool_state  # noqa: E402
from seams.tool_files import Files  # noqa: E402

GATE_WORKFLOWS = ["main.yml", "identity-model-convergence.yml", "identity-takes.yml"]
CACHE_SECONDS = 30
GH_TIMEOUT = 60
OK = ("success", "skipped", "neutral")
NO_RUNNER = "not acquired by Runner"
# how far back a run that still held the label during the queue may have started: a hosted job's longest timeout
PEER_LOOKBACK = datetime.timedelta(hours=6)


def gh_binary(env: Mapping[str, str]) -> str:
    return env.get("KINOWO_GH") or "gh"


def repository_of(env: Mapping[str, str]) -> str:
    return env.get("KINOWO_GH_REPO") or env.get("KINOWO_REPO") or "pawelkrupinski/movies"


def cache_dir(env: Mapping[str, str]) -> str:
    return env.get("CI_STATUS_CACHE_DIR") or os.path.expanduser("~/.cache/ci-status")


def is_fresh(use_cache: bool, now: float, written: float) -> bool:
    """Whether a cache entry written at `written` serves a read at `now`: the cache is on and the entry under CACHE_SECONDS."""
    return use_cache and now - written < CACHE_SECONDS


class CachedApi:
    """gh api's answers for one repository, each kept CACHE_SECONDS in <cache>/<sha1 of the repository and path>, read
    and written through the injected files; `use_cache` off asks gh every time (and still refreshes the cache)."""

    def __init__(self, github: tool_github.GitHub, files: Files, wall: Callable[[], float], repository: str,
                 cache: str, use_cache: bool) -> None:
        self.github, self.files, self.wall = github, files, wall
        self.repository, self.cache, self.use_cache = repository, cache, use_cache

    def get(self, path: str) -> Any:
        """The JSON gh api answers for `path`, from the cache when it is fresh; None when unreachable."""
        kept = tool_state.JsonState(self.files, os.path.join(
            self.cache, hashlib.sha1(f"{self.repository} {path}".encode()).hexdigest()))
        cached = self.cached(kept)
        if cached is not None:  # a fetched answer is never None, so none is never kept
            return cached
        return self.fetched(kept, path)

    def cached(self, kept: tool_state.JsonState) -> Any:
        """The kept answer when fresh; None when stale, unreadable or the cache is off."""
        try:
            if is_fresh(self.use_cache, self.wall(), self.files.mtime(kept.path)):
                return kept.load()
        except (OSError, ValueError):
            pass
        return None

    def fetched(self, kept: tool_state.JsonState, path: str) -> Any:
        """gh api's answer for `path`, kept for the next ask; None when unreachable."""
        data = self.github.json(["api", f"repos/{self.repository}/{path}"], GH_TIMEOUT, quiet=True, closed_stdin=True)
        if data is not None:
            self.keep(kept, data)
        return data

    @staticmethod
    def keep(kept: tool_state.JsonState, data: Any) -> None:
        """Save the answer; a cache that cannot be written is only a cache not kept."""
        try:
            kept.save(data)
        except OSError:
            pass


def resolve_sha(rev: str) -> str:
    return tool_git.Git.here().line("rev-parse", "--verify", "-q", rev, timeout=10) or rev


def matches(run: Dict[str, Any], workflow: str) -> bool:
    path = (run.get("path") or "").split("@")[0]
    return workflow in (os.path.basename(path), run.get("name"))


def workflow_lines(api: CachedApi, workflows: Sequence[str], branch: str, sha: str) -> Optional[List[str]]:
    runs = api.get(f"actions/runs?branch={branch}&per_page=60")
    if runs is None:
        return None
    lines: List[str] = []
    for workflow in workflows:
        hits = [r for r in runs.get("workflow_runs", []) if matches(r, workflow)
                and (not sha or r.get("head_sha", "").startswith(sha))]
        lines.append(workflow_line(workflow, max(hits, key=lambda r: r.get("created_at", ""), default=None), sha))
    return lines


def workflow_line(workflow: str, hit: Optional[Dict[str, Any]], sha: str) -> str:
    """The workflow's newest matching run as a TSV line: id, sha, status, conclusion, created; `none` without one."""
    if hit is None:
        return "\t".join([workflow, "-", sha[:10] or "-", "none", "-", "-"])
    return "\t".join([workflow, str(hit["id"]), hit["head_sha"][:10], hit.get("status") or "-",
                      hit.get("conclusion") or "-", hit.get("created_at", "-")])


def job_annotations(api: CachedApi, job_id: int) -> List[str]:
    """A job that did not succeed with no failed step (cancelled before a step ran, or never given a runner) has no log to
    read: its cause is in its check run's annotations. iOS #526 (run 43903912001): ui-tests (macos-latest) sat 15 min
    with no runner and was cancelled, the cause only in "The job was not acquired by Runner of type hosted even after
    multiple attempts" -- and ci-why, reading logs, called it UNCLEAR. Each distinct annotation once, indented."""
    data = api.get(f"check-runs/{job_id}/annotations")
    seen: List[str] = []
    for annotation in data if isinstance(data, list) else []:
        line = f"  {annotation.get('annotation_level') or '-'}: {(annotation.get('message') or '').strip()}"
        if line not in seen:
            seen.append(line)
    return seen


def parse_stamp(value: str) -> datetime.datetime:
    return datetime.datetime.strptime(value, "%Y-%m-%dT%H:%M:%SZ")


def queue_end(job: Dict[str, Any]) -> str:
    return job.get("completed_at") or "9999"


def runs_query(job: Dict[str, Any]) -> str:
    """The runs that may have held the job's label while it queued: created up to PEER_LOOKBACK before it."""
    created = parse_stamp(job["created_at"]) - PEER_LOOKBACK
    return f"actions/runs?created={created:%Y-%m-%dT%H:%M:%SZ}..{queue_end(job)}&per_page=100"


def runs_in_queue(job: Dict[str, Any], runs: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Those not already finished when the job was queued (a run without updated_at is kept)."""
    return [r for r in runs if (r.get("updated_at") or "9999") >= job["created_at"]]


def held_the_label(job: Dict[str, Any], other: Dict[str, Any]) -> bool:
    """`other`, on the same labels, ran (had a runner) at some time inside `job`'s queue."""
    if other.get("id") == job.get("id") or other.get("labels") != job.get("labels") or not other.get("started_at"):
        return False
    return other["started_at"] < queue_end(job) and queue_end(other) > job["created_at"]


def no_runner_line(job: Dict[str, Any], others: List[Dict[str, Any]], repository: str) -> str:
    """Why a hosted job got no runner, as far as this repository says: its own jobs on the label during the queue
    (Tool self-tests #750, run 46443667165: 17 min queued, then "not acquired"; the cause had to be looked up by hand)."""
    label = ",".join(job.get("labels") or []) or "-"
    minutes = round((parse_stamp(job["completed_at"]) - parse_stamp(job["created_at"])).total_seconds() / 60) \
        if job.get("completed_at") else "?"
    peers = [o for o in others if held_the_label(job, o)]
    if not peers:
        return (f"  no runner: no other {label} job of {repository} ran in its {minutes} min queue -- GitHub's hosted "
                "capacity or the account's other repositories, not this repository's jobs")
    named = ", ".join(f"run {o.get('run_id')} {o.get('name')}" for o in peers)
    return (f"  no runner: {len(peers)} other {label} job(s) of {repository} ran in its {minutes} min queue (this "
            f"repository's own concurrency): {named}")


def label_peers_line(api: CachedApi, job: Dict[str, Any]) -> str:
    runs = (api.get(runs_query(job)) or {}).get("workflow_runs", [])
    jobs = [other for run in runs_in_queue(job, runs)
            for other in (api.get(f"actions/runs/{run['id']}/jobs?per_page=100") or {}).get("jobs", [])]
    return no_runner_line(job, jobs, api.repository)


def stepless_job_lines(api: CachedApi, job: Dict[str, Any]) -> List[str]:
    """A job with no failed step: its annotations, and for one never given a hosted runner, who held its label."""
    annotations = job_annotations(api, job["id"])
    if job.get("created_at") and any(NO_RUNNER in a for a in annotations):
        return annotations + [label_peers_line(api, job)]
    return annotations


def job_line(job: Dict[str, Any], steps: str) -> str:
    return "\t".join([job["name"], str(job.get("id", "-")), job.get("status") or "-", job.get("conclusion") or "-",
                      steps or "-"])


def failed_steps(job: Dict[str, Any]) -> str:
    return ", ".join(s["name"] for s in job.get("steps", []) if s.get("conclusion") == "failure")


def run_lines(api: CachedApi, run_id: str) -> Optional[List[str]]:
    data = api.get(f"actions/runs/{run_id}/jobs?per_page=100")
    if data is None:
        return None
    jobs = data.get("jobs", [])
    lines = [f"run {run_id}: {len(jobs)} jobs, {sum(1 for j in jobs if j.get('conclusion') in OK)} ok"]
    for job in jobs:
        if job.get("conclusion") in OK:
            continue
        steps = failed_steps(job)
        lines.append(job_line(job, steps))
        if not steps and job.get("id") is not None:
            lines += stepless_job_lines(api, job)
    lines.append(f"why (reads the failed step's log): ~/bin/agentctl ci-why {run_id}")
    return lines


def main(argv: Sequence[str]) -> int:
    parser = argparse.ArgumentParser(prog="ci-status", add_help=False)
    parser.add_argument("--sha")
    parser.add_argument("--workflow", action="append")
    parser.add_argument("--branch", default="main")
    parser.add_argument("--run")
    parser.add_argument("--no-cache", action="store_true")
    args = parser.parse_args(argv)
    files = Files.here()
    env = machine.environment()
    github = tool_github.GitHub(tool_git.shared_runner(), env, files, gh_binary(env))
    api = CachedApi(github, files, machine.wall, repository_of(env), cache_dir(env), use_cache=not args.no_cache)
    if args.run:
        lines = run_lines(api, args.run)
    else:
        sha = resolve_sha(args.sha) if args.sha else ""
        lines = workflow_lines(api, args.workflow or GATE_WORKFLOWS, args.branch, sha)
    if lines is None:
        print("ci-status: gh could not be reached (or answered nothing)", file=sys.stderr)
        return 2
    print("\n".join(lines))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
