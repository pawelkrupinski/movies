#!/usr/bin/env python3
"""frozen_rows_warn.py: the frozen rows of files a push touches that did not fall are listed (a warning, exit 0); a row that
fell, a row of an untouched file and a row with no file stay out, and the tool, run over a scratch repository's range, says so."""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
TOOL = os.path.join(HERE, "frozen_rows_warn.py")
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "../lib"))
import frozen_rows_warn as warn  # noqa: E402
from harness.cli_harness import commit_files, scratch_repo  # noqa: E402

COMPLEXITY = "test/resources/complexity-baseline.tsv"
A, B = "web/src/main/scala/A.scala", "web/src/main/scala/B.scala"


def baseline(*rows: str) -> str:
    return "\n".join(["limit\tcognitive\t10", "limit\tcyclomatic\t10", "limit\tinner-defs\t2", *rows]) + "\n"


class Pure(unittest.TestCase):
    def test_a_touched_files_unfallen_row_is_held_and_the_rest_is_not(self) -> None:
        before = {("", "cognitive"): {f"{A}:A.stays": 20.0, f"{A}:A.falls": 20.0, f"{B}:B.stays": 20.0}}
        after = {("", "cognitive"): {f"{A}:A.stays": 20.0, f"{A}:A.falls": 12.0, f"{B}:B.stays": 20.0, f"{A}:A.fresh": 30.0}}
        held = warn.not_fallen(before, after, {A})
        self.assertEqual([(A, "cognitive", f"{A}:A.stays")], [(h.path, h.metric, h.key) for h in held])

    def test_a_clone_row_names_every_file_and_a_class_row_none(self) -> None:
        before = after = {("", "copies"): {f"{A}|{B}": 2.0}, ("", "fanout"): {"services.Hub": 12.0}}
        self.assertEqual([A], [h.path for h in warn.not_fallen(before, after, {A, "web/src/main/scala/Hub.scala"})])

    def test_the_report_counts_rows_per_file_and_metric(self) -> None:
        held = [warn.Held(A, "js cognitive", "k1", 1), warn.Held(A, "js cognitive", "k2", 1), warn.Held(B, "sync lock-use", B, 1)]
        text = warn.report(held)
        self.assertIn("3 frozen ratchet row(s) in 2 file(s)", text)
        self.assertIn(f"{A}: js cognitive x2", text)
        self.assertEqual("", warn.report([]))


class Tool(unittest.TestCase):
    def test_a_push_touching_a_file_with_a_frozen_row_warns_and_exits_zero(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = scratch_repo(os.path.join(tmp, "repo"))
            base = commit_files(repo, {COMPLEXITY: baseline(f"cognitive\t{A}:A.run\t20", f"cognitive\t{B}:B.run\t20"), A: "a\n", B: "b\n"}, "base")
            head = commit_files(repo, {A: "a2\n"}, "touch A")
            env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
            done = subprocess.run([sys.executable, "-I", "-B", TOOL, "--range", f"{base}..{head}"], cwd=repo, env=env,
                                  capture_output=True, text=True)
        self.assertEqual(0, done.returncode, done.stderr)
        self.assertIn(f"{A}: cognitive x1", done.stderr)
        self.assertNotIn(B, done.stderr)


if __name__ == "__main__":
    unittest.main()
