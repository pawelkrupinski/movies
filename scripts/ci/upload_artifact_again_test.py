#!/usr/bin/env python3
# script-test-reads: .github/workflows/* .github/actions/*
"""An artifact another job of the run compares is uploaded through ./.github/actions/upload-artifact-again.

Identity takes #1088 (2026-12-17): Spain's second A/A drift pass replayed clean, then GitHub answered its
FinalizeArtifact with an HTML page five times in ten minutes; the row went red and its comparison judged nothing. The
job's next upload, a fresh artifact one second later, went through: the action makes that fresh upload."""

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from workflow_steps import ROOT, action_step_bodies, action_steps  # noqa: E402

ACTION = "./.github/actions/upload-artifact-again"
COMPARED = ("identity-drift-", "order-pass-")


def read(path):
    with open(os.path.join(ROOT, path)) as f:
        return f.read()


class UploadArtifactAgain(unittest.TestCase):
    def test_the_compared_rows_upload_through_it(self):
        leg = read(".github/workflows/country-convergence-leg.yml")
        plain = "\n".join(block for _, block in action_steps(leg, "actions/upload-artifact"))
        again = leg.split("uses: %s\n" % ACTION)[1:]
        self.assertEqual([name for name in COMPARED if sum("name: " + name in step.split("\n            - ")[0] for step in again) != 1], [])
        self.assertEqual([name for name in COMPARED if "name: " + name in plain], [])

    def test_a_failed_upload_is_made_once_more_under_its_second_name(self):
        first, second = [body for _, body in action_step_bodies(read(ACTION[2:] + "/action.yml"), "actions/upload-artifact")]
        self.assertIn("continue-on-error: true", first)
        self.assertRegex(first, r"name: \$\{\{ inputs\.name \}\}\n")
        self.assertIn("steps.first.outcome == 'failure'", second)
        self.assertNotIn("continue-on-error", second)
        self.assertRegex(second, r"name: \$\{\{ inputs\.name \}\}-again\n")

    def test_the_two_uploads_differ_in_nothing_else(self):
        first, second = [block for _, block in action_steps(read(ACTION[2:] + "/action.yml"), "actions/upload-artifact")]
        self.assertEqual(first.strip(), second.replace("}}-again", "}}").strip())


if __name__ == "__main__":
    unittest.main()
