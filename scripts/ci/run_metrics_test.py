#!/usr/bin/env python3
"""run_metrics.py: the run's repository, read from the run itself or the environment.

    python3 scripts/ci/run_metrics_test.py
"""
from __future__ import annotations

import os
import sys
import types
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_metrics  # noqa: E402


class MetricsRecordTest(unittest.TestCase):
    def test_the_runs_own_full_name_wins_over_the_environments(self) -> None:
        trends = types.SimpleNamespace(GitHub=lambda repo, env: repo, record_of=lambda hub, run: hub)

        def repository(run: dict, env: dict) -> object:
            with mock.patch.object(run_metrics, "trends", return_value=trends), \
                    mock.patch.object(run_metrics.ci_machine, "environment", return_value=env):
                return run_metrics.metrics_record(run)

        env = {"GITHUB_REPOSITORY": "env/repo"}
        self.assertEqual("own/repo", repository({"repository": {"full_name": "own/repo"}}, env))
        self.assertEqual("env/repo", repository({}, env))
        self.assertEqual("", repository({}, {}))


if __name__ == "__main__":
    unittest.main()
