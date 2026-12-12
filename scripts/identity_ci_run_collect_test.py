#!/usr/bin/env python3
"""identity_ci_run.collect over an in-memory disk: each identity-run-<shard> artifact merged into one out, the rest left."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import identity_ci_run  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class CollectTest(unittest.TestCase):
    def test_the_shards_are_merged_beside_an_unrelated_artifact_left_out(self) -> None:
        files = Files.in_memory()
        files.write_text("jobs/identity-run-de/de/takes.tsv", "de\n")
        files.write_text("jobs/identity-run-uk/sbt-uk.log", "uk\n")
        files.write_text("jobs/unrelated/x", "x\n")
        self.assertTrue(identity_ci_run.collect(files, "jobs", "out"))
        self.assertEqual(["/work/out/de/takes.tsv", "/work/out/sbt-uk.log"], files.under("out"))

    def test_no_shard_is_none_found(self) -> None:
        files = Files.in_memory()
        files.write_text("jobs/unrelated/x", "x\n")
        self.assertFalse(identity_ci_run.collect(files, "jobs", "out"))


if __name__ == "__main__":
    unittest.main()
