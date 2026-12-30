#!/usr/bin/env python3
"""Merge movies-gitops' weekly image-pin PR (branch image-pins/all) once checks are green, prove the new images are
running, and revert the merge if they are not (the owner, 2026-12-30: "gitops PR self-merge after checks").

  GITOPS_TOKEN=... GRAFANA_URL=... GRAFANA_CI_READ_TOKEN=... infra/bin/gitops_self_merge.py [--repo owner/name]
                   [--wait-minutes 20] [--poll-seconds 30]

THE STEPS, in order, each able to stop the run before the next:
  1. the open PR of branch image-pins/all (a `image-pins/major-*` PR is another branch and is never looked for: a major
     stays a person's), all its commits ci-bot's, its checks green (none configured is green), and every changed image a
     Deployment this tool can watch -- else EXIT 2, nothing merged;
  2. the BEFORE snapshot over Prometheus's instant query (through monitoring-1's token-gated /ci/prom door): kube-state-
     metrics up, reloader and headlamp available, its series counted -- an unwell cluster is EXIT 2, nothing merged;
  3. squash-merge at the head that was judged;
  4. wait, bounded (--wait-minutes), until each bumped Deployment shows every replica updated and available on the new
     images, and then compare with BEFORE: reloader and headlamp still available, kube-state-metrics up and its series
     count not below 85% of before (gitops_rollout.py says why 85%);
  5. on any failure at the deadline `git revert` the merge commit on main (Flux then rolls the old images back), and
     EXIT 1 so the job is red: the run never leaves a merge it could not prove.

EXIT 0 merged and proven (or no PR to merge), 1 merged then reverted (or the revert itself failed: say so loudly), 2 NOT
merged, with the reason in the run's summary -- including "not configured" while GRAFANA_CI_READ_TOKEN does not exist:
never a silent pass. The token never reaches argv or a log.

Tests: infra/bin/gitops_self_merge_test.py, gitops_rollout_test.py, gitops_forge_test.py (in-memory Http and a local bare
repository; each check is seen to fail there)."""
from __future__ import annotations

import argparse
import os
import sys
from dataclasses import dataclass
from typing import Any, Dict, FrozenSet, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import tool_git  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_clock import Clock, SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_http import Http, HttpFailed  # noqa: E402

import gitops_rollout as rules  # noqa: E402
from gitops_forge import Forge, ForgeFailed, GitHubForge, GitRevert, Pull, Reverter  # noqa: E402

BRANCH = "image-pins/all"
MERGED, REVERTED, NOT_MERGED = 0, 1, 2
TIMEOUT = 60.0


class Unreadable(Exception):
    """Prometheus said no, or nothing: a verdict cannot be drawn from it."""


class Prometheus:
    """Instant queries through the token-gated door: Grafana vouches for the Viewer token, then Prometheus answers."""

    def __init__(self, http: Http, base: str, token: str) -> None:
        self.http, self.url, self.headers = http, f"{base.rstrip('/')}/ci/prom/api/v1/query", {"Authorization": f"Bearer {token}"}

    def vector(self, query: str) -> List[Tuple[Dict[str, str], float]]:
        """The samples of an instant query: (labels, value) each; none for a query that matches nothing."""
        try:
            answer = self.http.get(self.url, TIMEOUT, headers=self.headers, query={"query": query}, follow_redirects=False)
        except HttpFailed as error:
            raise Unreadable(str(error)) from None
        if not answer.ok:
            raise Unreadable(f"Prometheus answered HTTP {answer.status} to {query}")
        body: Dict[str, Any] = answer.json()
        if body.get("status") != "success":
            raise Unreadable(f"Prometheus answered {body.get('status')} to {query}")
        return [(dict(r["metric"]), float(r["value"][1])) for r in body["data"]["result"]]

    def number(self, query: str) -> Optional[int]:
        """The one value of a query, None when it has no series (not there yet)."""
        samples = self.vector(query)
        return int(samples[0][1]) if samples else None


class Cluster:
    """What kube-state-metrics says, as the decisions' values."""

    def __init__(self, prometheus: Prometheus) -> None:
        self.prometheus = prometheus

    def health(self) -> rules.Health:
        up = self.prometheus.number('min(up{job="kube-state-metrics"})')
        series = self.prometheus.number('count({job="kube-state-metrics"})')
        available = {f"{ns}/{name}": self.prometheus.number(
            f'kube_deployment_status_replicas_available{{namespace="{ns}",deployment="{name}"}}') or 0
            for ns, name in rules.GUARDS}
        return rules.Health(up == 1, series or 0, available)

    def state(self, rollout: rules.Rollout) -> Optional[rules.RolloutState]:
        """The rollout's counters and pod images; None while a series is missing (kube-state-metrics itself restarting)."""
        match = rules.selector(rollout)
        counters = [self.prometheus.number(f"kube_deployment_{name}{{{match}}}") for name in (
            "spec_replicas", "status_replicas_available", "status_replicas_updated", "status_replicas",
            "metadata_generation", "status_observed_generation")]
        pods = self.prometheus.vector(
            f'kube_pod_container_info{{namespace="{rollout.namespace}",pod=~"{rules.pod_pattern(rollout)}"}}')
        if any(c is None for c in counters) or not pods:
            return None
        spec, available, updated, total, generation, observed = (c or 0 for c in counters)
        images: FrozenSet[str] = frozenset(rules.without_digest(labels.get("image", "")) for labels, _ in pods)
        return rules.RolloutState(spec, available, updated, total, generation, observed, images)


@dataclass(frozen=True)
class Settings:
    branch: str
    wait_seconds: float
    poll_seconds: float


class SelfMerge:
    def __init__(self, forge: Forge, reverter: Reverter, cluster: Cluster, clock: Clock, settings: Settings) -> None:
        self.forge, self.reverter, self.cluster, self.clock, self.settings = forge, reverter, cluster, clock, settings
        self.lines: List[str] = []

    def say(self, line: str) -> None:
        self.lines.append(line)
        print(line, flush=True)

    def refused(self, why: Sequence[str]) -> int:
        self.say("**image pins NOT merged by machine:** " + "; ".join(why))
        return NOT_MERGED

    def run(self) -> int:
        """Judge the PR, merge it, prove it, or revert it: the exit code says which."""
        pull = self.forge.find_pull(self.settings.branch)
        if pull is None:
            self.say(f"no open pull request on {self.settings.branch}: nothing to merge")
            return MERGED
        rollouts, why = self.judge(pull)
        if why:
            return self.refused(why)
        before = self.cluster.health()
        if rules.unready(before):
            return self.refused(["the cluster is not healthy before the merge: " + "; ".join(rules.unready(before))])
        merged = self.forge.merge(pull)
        self.say(f"merged #{pull.number} as {merged[:10]}; waiting up to {self.settings.wait_seconds / 60:.0f} min for "
                 + ", ".join(r.key for r in rollouts))
        failures = self.prove(rollouts, before)
        if not failures:
            self.say(f"**image pins merged and proven:** {', '.join(r.key for r in rollouts)} run their new images")
            return MERGED
        return self.undo(merged, failures)

    def judge(self, pull: Pull) -> Tuple[List[rules.Rollout], List[str]]:
        """The Deployments the PR bumps and why it may not be merged by machine (empty: it may)."""
        why = [f"commit by someone other than ci-bot: {c}" for c in self.forge.foreign_commits(pull)]
        why += self.forge.check_problems(pull)
        files = self.forge.manifests(pull)
        rollouts = sorted({r for _, base, head in files for r in rules.bumped(base, head)}, key=lambda r: r.key)
        why += [f"{path}: image {image} is no Deployment's, so nothing here can watch it"
                for path, base, head in files for image in rules.unverifiable(base, head, rules.bumped(base, head))]
        return rollouts, why + ([] if rollouts else ["the PR bumps no Deployment's image"])

    def prove(self, rollouts: List[rules.Rollout], before: rules.Health) -> List[str]:
        """[] once every rollout is done and nothing is worse than before; else what still failed at the deadline."""
        deadline = self.clock.monotonic() + self.settings.wait_seconds
        while True:
            failures = self.failures(rollouts, before)
            now = self.clock.monotonic()
            self.say(f"  t+{self.settings.wait_seconds - (deadline - now):.0f}s: " + ("proven" if not failures else "; ".join(failures)))
            if not failures or now >= deadline:
                return failures
            self.clock.sleep(self.settings.poll_seconds)

    def failures(self, rollouts: List[rules.Rollout], before: rules.Health) -> List[str]:
        try:
            states = [(r, self.cluster.state(r)) for r in rollouts]
            reasons = [f"{r.key}: no series yet" if s is None else "; ".join(rules.pending(r, s)) for r, s in states]
            return [r for r in reasons if r] or rules.regressions(before, self.cluster.health())
        except Unreadable as error:
            return [f"unreadable: {error}"]

    def undo(self, merged: str, failures: List[str]) -> int:
        self.say("**image pins merged, NOT proven -- reverting:** " + "; ".join(failures))
        try:
            self.say(f"reverted {merged[:10]} as {self.reverter.revert(merged)[:10]}: Flux rolls the old images back")
        except (ForgeFailed, tool_git.Failed) as error:
            self.say(f"**THE REVERT FAILED, main still carries {merged}: `git revert {merged}` by hand now.** {error}")
        return REVERTED


def parser() -> argparse.ArgumentParser:
    flags = argparse.ArgumentParser(description="Merge movies-gitops' image-pins/all PR, prove it, or revert it.")
    flags.add_argument("--repo", default="pawelkrupinski/movies-gitops")
    flags.add_argument("--wait-minutes", type=float, default=20.0)
    flags.add_argument("--poll-seconds", type=float, default=30.0)
    return flags


def missing(env: Mapping[str, str]) -> List[str]:
    return [name for name in ("GITOPS_TOKEN", "GRAFANA_URL", "GRAFANA_CI_READ_TOKEN") if not env.get(name)]


def main(argv: Sequence[str], env: Mapping[str, str], summary_path: str) -> int:
    absent = missing(env)
    if absent:
        line = f"**image pins NOT merged by machine: not configured** -- {', '.join(absent)} is not set"
        print(line)
        Files.here().append_text(summary_path, line + "\n")
        return NOT_MERGED
    args = parser().parse_args(argv)
    http, files = Http.here(), Files.here()
    server = env.get("GITHUB_SERVER_URL") or "https://github.com"
    forge = GitHubForge(http, env.get("GITHUB_API_URL") or "https://api.github.com", args.repo, env["GITOPS_TOKEN"])
    reverter = GitRevert(tool_git.shared_runner(), env, files, f"{server}/{args.repo}.git", env["GITOPS_TOKEN"])
    cluster = Cluster(Prometheus(http, env["GRAFANA_URL"], env["GRAFANA_CI_READ_TOKEN"]))
    run = SelfMerge(forge, reverter, cluster, SystemClock(), Settings(BRANCH, args.wait_minutes * 60, args.poll_seconds))
    try:
        code = run.run()
    except (ForgeFailed, Unreadable) as error:
        run.say(f"**image pins NOT merged by machine: could not judge** -- {error}")
        code = NOT_MERGED
    files.append_text(summary_path, "\n".join(run.lines) + "\n")
    return code


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), machine.environment().get("GITHUB_STEP_SUMMARY") or os.devnull))
