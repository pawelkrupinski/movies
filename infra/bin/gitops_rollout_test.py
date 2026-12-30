#!/usr/bin/env python3
"""Offline tests for infra/bin/gitops_rollout.py, the pure decisions of the image-pin self-merge: which Deployments a
manifest diff bumps, what a finished rollout is, what is worse after the merge than before it. Every verdict is seen
to say no here as well as yes. Run: python3 infra/bin/gitops_rollout_test.py"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gitops_rollout as rules  # noqa: E402

RELOADER = """apiVersion: v1
kind: ServiceAccount
metadata:
  name: reloader
  namespace: monitoring
---
apiVersion: apps/v1
kind: Deployment
metadata:
  name: reloader
  namespace: monitoring
spec:
  template:
    spec:
      containers:
        - name: reloader
          image: ghcr.io/stakater/reloader:%s
"""
OLD, NEW = RELOADER % "v1.0.28", RELOADER % ("v1.0.29@sha256:" + "a" * 64)
ROLLOUT = rules.Rollout("monitoring", "reloader", frozenset({"ghcr.io/stakater/reloader:v1.0.29"}))
DONE = rules.RolloutState(1, 1, 1, 1, 4, 4, ROLLOUT.images)
WELL = rules.Health(True, 1000, {"monitoring/reloader": 1, "monitoring/headlamp": 1})


class Bumps(unittest.TestCase):
    def test_a_changed_tag_is_one_rollout_with_its_digest_dropped(self) -> None:
        self.assertEqual(rules.bumped(OLD, NEW), [ROLLOUT])

    def test_an_unchanged_manifest_bumps_nothing(self) -> None:
        self.assertEqual(rules.bumped(OLD, OLD), [])

    def test_a_new_deployment_is_a_rollout(self) -> None:
        self.assertEqual(rules.bumped("", NEW), [ROLLOUT])

    def test_a_service_account_document_is_no_deployment(self) -> None:
        self.assertEqual(list(rules.deployments(OLD)), ["monitoring/reloader"])

    def test_an_image_in_a_daemonset_is_unverifiable(self) -> None:
        daemonset = OLD.replace("kind: Deployment", "kind: DaemonSet")
        head = daemonset.replace("v1.0.28", "v1.0.29")
        self.assertEqual(rules.unverifiable(daemonset, head, rules.bumped(daemonset, head)),
                         ["ghcr.io/stakater/reloader:v1.0.29"])

    def test_every_bumped_image_of_a_deployment_is_accounted_for(self) -> None:
        self.assertEqual(rules.unverifiable(OLD, NEW, rules.bumped(OLD, NEW)), [])


class Pending(unittest.TestCase):
    def test_a_finished_rollout_has_no_reasons(self) -> None:
        self.assertEqual(rules.pending(ROLLOUT, DONE), [])

    def test_an_old_pod_still_running_is_pending(self) -> None:
        old = rules.RolloutState(1, 1, 1, 1, 4, 4, frozenset({"ghcr.io/stakater/reloader:v1.0.28"}))
        self.assertIn("pods run", " ".join(rules.pending(ROLLOUT, old)))

    def test_a_surge_pod_beside_the_new_one_is_pending(self) -> None:
        surge = rules.RolloutState(1, 1, 1, 2, 4, 4, ROLLOUT.images)
        self.assertIn("total 2", " ".join(rules.pending(ROLLOUT, surge)))

    def test_an_unavailable_replica_is_pending(self) -> None:
        self.assertIn("available 0", " ".join(rules.pending(ROLLOUT, rules.RolloutState(1, 0, 1, 1, 4, 4, ROLLOUT.images))))

    def test_a_controller_behind_the_spec_is_pending(self) -> None:
        behind = rules.RolloutState(1, 1, 1, 1, 5, 4, ROLLOUT.images)
        self.assertIn("generation 5", " ".join(rules.pending(ROLLOUT, behind)))

    def test_a_deployment_scaled_to_zero_is_never_done(self) -> None:
        self.assertIn("0 replicas", " ".join(rules.pending(ROLLOUT, rules.RolloutState(0, 0, 0, 0, 4, 4, ROLLOUT.images))))


class Regressions(unittest.TestCase):
    def test_the_same_cluster_is_no_regression(self) -> None:
        self.assertEqual(rules.regressions(WELL, WELL), [])

    def test_kube_state_metrics_down_is_one(self) -> None:
        self.assertIn("not up", " ".join(rules.regressions(WELL, rules.Health(False, 1000, WELL.available))))

    def test_a_guard_deployment_unavailable_is_one(self) -> None:
        after = rules.Health(True, 1000, {"monitoring/reloader": 0, "monitoring/headlamp": 1})
        self.assertIn("monitoring/reloader has 0", " ".join(rules.regressions(WELL, after)))

    def test_series_below_the_floor_is_one_and_at_it_is_not(self) -> None:
        self.assertIn("849 series", " ".join(rules.regressions(WELL, rules.Health(True, 849, WELL.available))))
        self.assertEqual(rules.regressions(WELL, rules.Health(True, 850, WELL.available)), [])

    def test_more_series_is_no_regression(self) -> None:
        self.assertEqual(rules.regressions(WELL, rules.Health(True, 5000, WELL.available)), [])

    def test_an_unwell_cluster_before_the_merge_is_unready(self) -> None:
        self.assertTrue(rules.unready(rules.Health(False, 0, WELL.available)))
        self.assertTrue(rules.unready(rules.Health(True, 1000, {"monitoring/reloader": 0})))
        self.assertEqual(rules.unready(WELL), [])


class Queries(unittest.TestCase):
    def test_the_pod_pattern_takes_the_deployments_pods_and_not_a_longer_name(self) -> None:
        import re
        pattern = re.compile(rules.pod_pattern(ROLLOUT))
        self.assertTrue(pattern.fullmatch("reloader-5d9c7b8f6-abcde"))
        self.assertFalse(pattern.fullmatch("reloader-extra-5d9c7b8f6-abcde"))


if __name__ == "__main__":
    unittest.main()
