#!/usr/bin/env python3
"""run_metrics.py: the run's repository, read from the run itself or the environment.

    python3 scripts/ci/run_metrics_test.py
"""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_metrics  # noqa: E402


class RepositoryOfTest(unittest.TestCase):
    def test_the_runs_own_full_name_wins_over_the_environments(self) -> None:
        env = {"GITHUB_REPOSITORY": "env/repo"}
        self.assertEqual("own/repo", run_metrics.repository_of({"repository": {"full_name": "own/repo"}}, env))
        self.assertEqual("env/repo", run_metrics.repository_of({}, env))
        self.assertEqual("", run_metrics.repository_of({}, {}))


if __name__ == "__main__":
    unittest.main()
