#!/usr/bin/env python3
"""fix_replay_exemptions.py: the week's `Fix-Replay: none — <why>` escape hatches (a gate red's fix agentctl ran no
replay of) are listed for the owner with their date, sha, the reds they fix and the reason; a `Fix-Replay: <command>`
is not one, nor a `Fix-Replay:` line outside the final trailer block (git reads it as prose)."""

from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "../lib"))
from harness.cli_harness import ScratchRepositoryCase, commit_all  # noqa: E402
TOOL = os.path.join(HERE, "fix_replay_exemptions.py")

CO = "Co-Authored-By: A <a@b.c>"
REASON = "the hosted runner lost its disk mid-job (infra); no code path replays it"


class ExemptionsTest(ScratchRepositoryCase):
    def setUp(self):
        super().setUp()
        self.commit("base")

    def commit(self, message):
        with open(os.path.join(self.repo, "a.txt"), "a") as f:
            f.write("x\n")
        return commit_all(self.repo, message)

    def report(self):
        done = self.run_python(TOOL, "--since", "7d")
        self.assertEqual(0, done.returncode, done.stderr)
        return done.stdout

    def test_a_none_exemption_is_listed_with_its_reds_and_reason(self):
        sha = self.commit(f"web: the fix\n\nFixes-Red: 2600\nFix-Replay: none — {REASON}\n{CO}")
        out = self.report()
        self.assertIn(f" {sha[:9]} Fixes-Red: 2600: {REASON}\n", out)
        self.assertIn("  commit: web: the fix", out)

    def test_an_ascii_dash_counts_too(self):
        self.commit(f"web: the fix\n\nFixes-Red: 2600\nFix-Replay: none -- {REASON}\n{CO}")
        self.assertIn(f"Fixes-Red: 2600: {REASON}", self.report())

    def test_a_reason_folded_onto_a_continuation_line_is_listed_whole(self):
        head, tail = REASON.split(" ", 1)
        self.commit(f"web: the fix\n\nFixes-Red: 2600\nFix-Replay: none — {head}\n {tail}\n{CO}")
        self.assertIn(f"Fixes-Red: 2600: {REASON}\n", self.report())

    def test_a_replayed_fix_and_a_misplaced_line_are_not_exemptions(self):
        self.commit(f"web: replayed\n\nFixes-Red: 2601\nFix-Replay: sbt 'web/testOnly X'\n{CO}")
        self.commit(f"web: prose\n\nFix-Replay: none — {REASON}\n\nFixes-Red: 2602\n{CO}")
        out = self.report()
        self.assertIn("No `Fix-Replay: none` exemptions.", out)


if __name__ == "__main__":
    unittest.main()
