#!/usr/bin/env python3
# script-test-reads: .github/workflows/* .github/actions/*
"""Every upload of a row's `performance-budgets-*` figures is `continue-on-error: true`.

The figures are data for `scripts/adopt-ci-budgets`, run by hand; no verdict reads them. An upload the artifact service
refuses must not fail a row whose tests passed (2026-12-14: Main #3721's page-tests-chrome passed 434 of 434 and went
red on "Failed to CreateArtifact: Unable to make request: ETIMEDOUT"). job-telemetry's upload is held the same way."""

import os
import re
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from workflow_steps import workflow_files, ROOT, action_step_bodies  # noqa: E402


def budget_uploads(path):
    return [(line, block) for line, block in action_step_bodies(open(path).read(), "actions/upload-artifact")
            if re.search(r"^\s*name:\s*performance-budgets-", block, re.M)]


class PerformanceBudgetUpload(unittest.TestCase):
    def test_found_the_rows(self):
        self.assertGreaterEqual(sum(len(budget_uploads(f)) for f in workflow_files()), 4)

    def test_every_budget_upload_tolerates_the_artifact_service(self):
        failing = ["%s:%d" % (os.path.relpath(f, ROOT), line)
                   for f in workflow_files() for line, block in budget_uploads(f)
                   if not re.search(r"^\s*continue-on-error:\s*true\s*$", block, re.M)]
        self.assertEqual(failing, [], "a performance-budgets upload without `continue-on-error: true`")


if __name__ == "__main__":
    unittest.main()
