#!/usr/bin/env python3
"""Offline tests for infra/bin/gitops_self_merge.py: the orchestrator over a fake forge, a ManualClock and a fake
Prometheus answering the real queries over `Http.in_memory`. Proves, each seen to fail: a PR with a stranger's commit,
red checks, an unwatchable image, or an unwell cluster is NOT merged (exit 2); a merged PR whose pods never reach the new
image, whose replicas never become available, whose guard Deployment dies, whose kube-state-metrics series collapse, or
whose metrics cannot be read at the deadline is REVERTED (exit 1) at its merge sha; a proven one is left (exit 0); no
token is "not configured", never a pass; only branch image-pins/all is ever asked for. Run: python3 infra/bin/gitops_self_merge_test.py"""
from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
import urllib.parse
from typing import Any, Dict, List, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from seams.tool_clock import ManualClock  # noqa: E402
from seams.tool_http import Http, Request, Response  # noqa: E402

import gitops_rollout as rules  # noqa: E402
import gitops_self_merge as tool  # noqa: E402
from gitops_forge import ForgeFailed, Pull  # noqa: E402
from gitops_rollout_test import NEW, OLD  # noqa: E402

PULL = Pull(7, "h" * 40, "main")
NEW_IMAGE = "ghcr.io/stakater/reloader:v1.0.29"
OLD_IMAGE = "ghcr.io/stakater/reloader:v1.0.28"
SETTINGS = tool.Settings(tool.BRANCH, 600.0, 30.0)


class FakeForge:
    def __init__(self) -> None:
        self.foreign: List[str] = []
        self.problems: List[str] = []
        self.files: List[Tuple[str, str, str]] = [("reloader/deployment.yaml", OLD, NEW)]
        self.asked: List[str] = []
        self.merged: List[int] = []
        self.pull: "Pull | None" = PULL

    def find_pull(self, branch: str) -> "Pull | None":
        self.asked.append(branch)
        return self.pull

    def foreign_commits(self, pull: Pull) -> List[str]:
        return self.foreign

    def check_problems(self, pull: Pull) -> List[str]:
        return self.problems

    def manifests(self, pull: Pull) -> List[Tuple[str, str, str]]:
        return self.files

    def merge(self, pull: Pull) -> str:
        self.merged.append(pull.number)
        return "m" * 40


class FakeReverter:
    def __init__(self, fails: bool = False) -> None:
        self.reverted: List[str] = []
        self.fails = fails

    def revert(self, sha: str) -> str:
        if self.fails:
            raise ForgeFailed("push refused")
        self.reverted.append(sha)
        return "r" * 40


class FakePrometheus:
    """kube-state-metrics' series for one Deployment, answering each query the tool asks by its metric name."""

    def __init__(self, clock: ManualClock) -> None:
        self.clock = clock
        self.up, self.series = 1, 1000
        self.guards = {"reloader": 1, "headlamp": 1}
        self.image, self.available, self.broken = OLD_IMAGE, 1, False
        self.becomes_new_at = 90.0   # the rollout lands this many seconds after the start
        self.queries: List[str] = []

    def answer(self, request: Request) -> Response:
        query = urllib.parse.parse_qs(urllib.parse.urlparse(request.url).query)["query"][0]
        self.queries.append(query)
        if dict(request.headers).get("authorization") != "Bearer viewer-token":
            return Response(401)
        if self.broken:
            return Response(502)
        return Response(200, json.dumps({"status": "success", "data": {"result": self.result(query)}}).encode())

    def result(self, query: str) -> List[Dict[str, Any]]:
        landed = self.clock.monotonic() >= self.becomes_new_at
        if query.startswith("min(up"):
            return [self.sample({}, self.up)]
        if query.startswith("count("):
            return [self.sample({}, self.series)]
        if "deployment=\"headlamp\"" in query or "deployment=\"reloader\"" in query and "status_replicas_available" in query:
            name = "headlamp" if "headlamp" in query else "reloader"
            return [self.sample({}, self.guards[name])]
        if "kube_pod_container_info" in query:
            return [self.sample({"image": NEW_IMAGE if landed else self.image}, 1)]
        return [self.sample({}, self.available if "status_replicas_available" in query else 1)]

    @staticmethod
    def sample(labels: Dict[str, str], value: float) -> Dict[str, Any]:
        return {"metric": labels, "value": [0, str(value)]}


class Fixture:
    def __init__(self) -> None:
        self.clock = ManualClock()
        self.prometheus = FakePrometheus(self.clock)
        self.forge, self.reverter = FakeForge(), FakeReverter()
        http = Http.in_memory(self.prometheus.answer)
        cluster = tool.Cluster(tool.Prometheus(http, "https://grafana.example", "viewer-token"))
        self.run = tool.SelfMerge(self.forge, self.reverter, cluster, self.clock, SETTINGS)

    def go(self) -> int:
        return self.run.run()

    def said(self) -> str:
        return "\n".join(self.run.lines)


class NotMerged(unittest.TestCase):
    def test_no_open_pr_is_nothing_to_do(self) -> None:
        f = Fixture()
        f.forge.pull = None
        self.assertEqual(f.go(), tool.MERGED)
        self.assertEqual(f.forge.merged, [])

    def test_only_the_all_branch_is_ever_asked_for(self) -> None:
        f = Fixture()
        f.go()
        self.assertEqual(f.forge.asked, ["image-pins/all"])

    def test_a_commit_by_a_person_is_theirs(self) -> None:
        f = Fixture()
        f.forge.foreign = ["abc1234567 pawel@example.com"]
        self.assertEqual((f.go(), f.forge.merged), (tool.NOT_MERGED, []))
        self.assertIn("someone other than ci-bot", f.said())

    def test_red_checks_are_not_merged(self) -> None:
        f = Fixture()
        f.forge.problems = ["check lint: failure"]
        self.assertEqual((f.go(), f.forge.merged), (tool.NOT_MERGED, []))

    def test_an_image_no_deployment_owns_is_not_merged(self) -> None:
        f = Fixture()
        daemonset = OLD.replace("kind: Deployment", "kind: DaemonSet")
        f.forge.files = [("x.yaml", daemonset, daemonset.replace("v1.0.28", "v1.0.29"))]
        self.assertEqual((f.go(), f.forge.merged), (tool.NOT_MERGED, []))
        self.assertIn("no Deployment's", f.said())

    def test_a_pr_bumping_no_deployment_is_not_merged(self) -> None:
        f = Fixture()
        f.forge.files = []
        self.assertEqual((f.go(), f.forge.merged), (tool.NOT_MERGED, []))

    def test_a_cluster_unwell_before_is_not_merged(self) -> None:
        f = Fixture()
        f.prometheus.guards["headlamp"] = 0
        self.assertEqual((f.go(), f.forge.merged), (tool.NOT_MERGED, []))
        self.assertIn("monitoring/headlamp has 0", f.said())

    def test_kube_state_metrics_down_before_is_not_merged(self) -> None:
        f = Fixture()
        f.prometheus.up = 0
        self.assertEqual((f.go(), f.forge.merged), (tool.NOT_MERGED, []))


class Merged(unittest.TestCase):
    def test_a_rollout_that_lands_and_stays_well_is_kept(self) -> None:
        f = Fixture()
        self.assertEqual(f.go(), tool.MERGED)
        self.assertEqual((f.forge.merged, f.reverter.reverted), ([7], []))
        self.assertGreater(f.clock.monotonic(), 89)   # it waited for the image, polling
        self.assertIn("merged and proven", f.said())

    def test_the_new_image_never_arriving_is_reverted_at_the_merge_sha(self) -> None:
        f = Fixture()
        f.prometheus.becomes_new_at = 10_000
        self.assertEqual(f.go(), tool.REVERTED)
        self.assertEqual(f.reverter.reverted, ["m" * 40])
        self.assertIn("pods run", f.said())
        self.assertGreaterEqual(f.clock.monotonic(), 600)   # and only at the deadline

    def test_a_replica_that_never_becomes_available_is_reverted(self) -> None:
        f = Fixture()
        f.prometheus.becomes_new_at = 0
        f.prometheus.available = 0
        web = lambda text: text.replace("name: reloader", "name: web")  # noqa: E731  a Deployment that is no guard
        f.forge.files = [("web/deployment.yaml", web(OLD), web(NEW))]
        self.assertEqual((f.go(), f.reverter.reverted), (tool.REVERTED, ["m" * 40]))
        self.assertIn("available 0", f.said())

    def test_a_guard_deployment_that_dies_is_reverted(self) -> None:
        f = Fixture()
        f.prometheus.becomes_new_at = 0
        f.prometheus.guards["headlamp"] = 1
        original = f.prometheus.result

        def after_merge(query: str) -> List[Dict[str, Any]]:
            if f.forge.merged and 'deployment="headlamp"' in query:
                return [f.prometheus.sample({}, 0)]
            return original(query)
        f.prometheus.result = after_merge  # type: ignore[method-assign]
        self.assertEqual((f.go(), f.reverter.reverted), (tool.REVERTED, ["m" * 40]))
        self.assertIn("monitoring/headlamp has 0", f.said())

    def test_collapsing_series_are_reverted(self) -> None:
        f = Fixture()
        f.prometheus.becomes_new_at = 0
        original = f.prometheus.result

        def after_merge(query: str) -> List[Dict[str, Any]]:
            if f.forge.merged and query.startswith("count("):
                return [f.prometheus.sample({}, 500)]
            return original(query)
        f.prometheus.result = after_merge  # type: ignore[method-assign]
        self.assertEqual((f.go(), f.reverter.reverted), (tool.REVERTED, ["m" * 40]))
        self.assertIn("500 series", f.said())

    def test_metrics_unreadable_after_the_merge_are_reverted_not_trusted(self) -> None:
        f = Fixture()
        f.prometheus.becomes_new_at = 0
        original = f.prometheus.answer

        def broken_after_merge(request: Request) -> Response:
            return Response(502) if f.forge.merged else original(request)
        f.run.cluster.prometheus.http = Http.in_memory(broken_after_merge)
        self.assertEqual((f.go(), f.reverter.reverted), (tool.REVERTED, ["m" * 40]))
        self.assertIn("unreadable", f.said())

    def test_a_revert_that_fails_says_so_loudly_and_still_exits_red(self) -> None:
        f = Fixture()
        f.prometheus.becomes_new_at = 10_000
        f.reverter.fails = True
        self.assertEqual(f.go(), tool.REVERTED)
        self.assertIn("THE REVERT FAILED", f.said())


class Prometheus(unittest.TestCase):
    def test_a_refused_token_is_unreadable_and_is_asked_for_without_following_redirects(self) -> None:
        sent: List[Request] = []

        def answer(request: Request) -> Response:
            sent.append(request)
            return Response(302, headers=(("location", "https://auth.example/"),))
        prometheus = tool.Prometheus(Http.in_memory(answer), "https://grafana.example/", "x")
        with self.assertRaises(tool.Unreadable):
            prometheus.vector("up")
        self.assertEqual([r.url for r in sent], ["https://grafana.example/ci/prom/api/v1/query?query=up"])


class Main(unittest.TestCase):
    def test_a_missing_token_is_not_configured_exit_2_and_in_the_summary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            summary = os.path.join(tmp, "summary.md")
            code = tool.main([], {"GITOPS_TOKEN": "t", "GRAFANA_URL": "https://g"}, summary)
            with open(summary, encoding="utf-8") as written:
                text = written.read()
        self.assertEqual(code, tool.NOT_MERGED)
        self.assertIn("not configured", text)
        self.assertIn("GRAFANA_CI_READ_TOKEN", text)


if __name__ == "__main__":
    unittest.main()
