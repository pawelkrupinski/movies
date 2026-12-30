#!/usr/bin/env python3
"""scripts/ci/workflows_moved.py, black-box, over a scratch checkout and its bare origin (Scala Steward #250, 2026-12-30)."""
from __future__ import annotations

import os
import shutil
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from harness import cli_harness  # noqa: E402


class WorkflowsMovedTest(cli_harness.ToolCase):
    TOOL = os.path.join(cli_harness.ROOT, "scripts/ci/workflows_moved.py")

    def setUp(self) -> None:
        super().setUp()
        self.origin, self.checkout = self.origin_and_checkout()
        self.land(".github/workflows/parity.yml", "on: push")
        self.started = self.git(self.checkout, "rev-parse", "HEAD")

    def land(self, path: str, text: str) -> None:
        """A commit of `path` on the origin's main."""
        full = os.path.join(self.checkout, path)
        os.makedirs(os.path.dirname(full), exist_ok=True)
        with open(full, "w") as f:
            f.write(text + "\n")
        self.git(self.checkout, "add", "-A")
        self.git(self.checkout, "commit", "-qm", path)
        self.git(self.checkout, "push", "-q", "origin", "HEAD:main")

    def asked_from_the_start(self) -> cli_harness.Done:
        """The tool in the checkout as the job took it, before whatever landed since."""
        self.git(self.checkout, "checkout", "-q", "--detach", self.started)
        return self.run_tool(cwd=self.checkout)

    def test_a_workflow_landed_during_the_run_is_named_and_allows_the_second_pass(self) -> None:
        self.land(".github/workflows/parity.yml", "on: workflow_dispatch")
        done = self.asked_from_the_start()
        self.assertEqual(0, done.code, done.output)
        self.assertIn("::warning::main's workflows moved during the run (.github/workflows/parity.yml)", done.output)

    def test_a_failure_with_only_other_files_landed_stays_red(self) -> None:
        self.land("docs/x.md", "a doc")
        done = self.asked_from_the_start()
        self.assertEqual(1, done.code, done.output)
        self.assertIn("::error::no file of .github/workflows moved", done.output)

    def test_an_origin_that_cannot_be_read_allows_no_second_pass(self) -> None:
        shutil.rmtree(self.origin)
        self.assertNotEqual(0, self.asked_from_the_start().code)


if __name__ == "__main__":
    unittest.main()
