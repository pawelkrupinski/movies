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


class DecisionsTest(unittest.TestCase):
    def test_the_exit_is_the_runs_own(self) -> None:
        self.assertEqual((0, 1, 1), (identity_ci_run.exit_code("success"), identity_ci_run.exit_code("failure"),
                                     identity_ci_run.exit_code("cancelled")))

    def test_a_recording_is_none_or_a_run_id(self) -> None:
        identity_ci_run.check_recording("")
        identity_ci_run.check_recording("42370669779")
        for bad in ("prod-latest", "12a", "-3"):
            with self.assertRaises(identity_ci_run.UsageError, msg=bad):
                identity_ci_run.check_recording(bad)

    def test_the_artifacts_land_in_out_else_under_the_checkouts_target(self) -> None:
        self.assertEqual("mine", identity_ci_run.laid_into("mine", "/repo", "7"))
        self.assertEqual("/repo/target/identity-ci-run/7", identity_ci_run.laid_into("", "/repo", "7"))


if __name__ == "__main__":
    unittest.main()
