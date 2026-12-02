#!/usr/bin/env python3
"""design_trailers.py: the week's `Design: <why>` escapes are listed for the owner with their date, sha, subject, reason
and the design rows each commit added; a `Design:` line outside the final trailer block (git reads it as prose) is
not one, and a commit without the trailer is not listed whatever rows it adds."""

from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "../lib"))
from harness.cli_harness import ScratchRepositoryCase  # noqa: E402

TOOL = os.path.join(HERE, "design_trailers.py")
CO = "Co-Authored-By: A <a@b.c>"
BASELINE = "test/resources/design-baseline.tsv"
RULES = "test/resources/design-rules.tsv"
REASON = "the lock seam is the port locks' one kernel adapter"


class DesignTrailersTest(ScratchRepositoryCase):
    def setUp(self) -> None:
        super().setUp()
        self.commit({BASELINE: "# rows\neffect\ta.py\t1\n", RULES: "adapter\tpy\tx.py\tfiles\n"}, "base")

    def report(self) -> str:
        done = self.run_python(TOOL, "--since", "7d")
        self.assertEqual(0, done.returncode, done.stderr)
        return done.stdout

    def test_a_design_trailer_is_listed_with_its_reason_and_the_rows_it_added(self) -> None:
        sha = self.commit({BASELINE: "# rows\neffect\ta.py\t1\n# new\nmixed\tb.py:f\t3\n",
                           RULES: "adapter\tpy\tx.py\tfiles\nadapter\tpy\ty.py\tfiles\n"},
                          f"tools: the lock seam\n\nDesign: {REASON}\n{CO}")
        out = self.report()
        self.assertIn(f" {sha[:9]} tools: the lock seam\n", out)
        self.assertIn(f"  Design: {REASON}\n", out)
        self.assertIn("  + design-baseline.tsv: mixed\tb.py:f\t3\n", out)
        self.assertIn("  + design-rules.tsv: adapter\tpy\ty.py\tfiles\n", out)
        self.assertNotIn("# new", out)
        self.assertNotIn("a.py", out)

    def test_every_exception_table_a_design_trailer_admits_is_listed(self) -> None:
        """The sleep exceptions and the no-synchronized baseline's `Design:` kinds take the trailer too (the one
        exception model: every table's rows added under `Design:` reach the weekly list)."""
        row = "sleep-use\ta/S.scala\t2026-12-02\tsleep adapter: the one blocking sleep the roots hand down\t1"
        self.commit({"test/resources/sleep-exceptions.tsv": row + "\n", "test/resources/synchronized-baseline.tsv": "lock-use\ta/L.scala\t1\n"},
                    f"tools: a sleep\n\nDesign: {REASON}\n{CO}")
        out = self.report()
        self.assertIn(f"  + sleep-exceptions.tsv: {row}\n", out)
        self.assertIn("  + synchronized-baseline.tsv: lock-use\ta/L.scala\t1\n", out)

    def test_a_trailer_without_rows_is_listed_as_such(self) -> None:
        self.commit({"x.txt": "x\n"}, f"tools: an effect moved\n\nDesign: {REASON}\n{CO}")
        self.assertIn("  (no design row added)\n", self.report())

    def test_a_design_line_outside_the_final_block_and_a_commit_without_one_are_not_listed(self) -> None:
        self.commit({"x.txt": "x\n"}, f"tools: prose\n\nDesign: {REASON}\n\nsome more words\n\n{CO}")
        self.commit({BASELINE: "effect\tc.py\t1\n"}, f"tools: no trailer\n\n{CO}")
        out = self.report()
        self.assertIn("No `Design:` trailers.", out)
        self.assertNotIn("c.py", out)


if __name__ == "__main__":
    unittest.main()
