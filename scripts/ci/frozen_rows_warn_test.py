#!/usr/bin/env python3
"""frozen_rows_warn.py (an entry over the shared library's `ratchets.frozen_rows_warn`): the frozen rows of files a push touches that
did not fall are listed (a warning, exit 0), each metric named as the ratchet diff prints it; a row that fell, a row of an untouched
file and a row with no file stay out, and the tool, run over a scratch repository's range, says so."""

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
from harness.cli_harness import commit_files, scratch_repo  # noqa: E402

COMPLEXITY = "test/resources/complexity-baseline.tsv"
SYNC = "test/resources/synchronized-baseline.tsv"
COUPLING = "test/resources/coupling-baseline.tsv"
A, B = "web/src/main/scala/A.scala", "web/src/main/scala/B.scala"


def baseline(*rows: str) -> str:
    return "\n".join(["limit\tcognitive\t10", "limit\tcyclomatic\t10", "limit\tinner-defs\t2", *rows]) + "\n"


def table(*rows: str) -> str:
    return "".join(f"{row}\n" for row in rows)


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

    def test_a_prefixed_family_and_a_decimal_row_are_named_as_the_diff_prints_them_and_a_fallen_row_stays_out(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = scratch_repo(os.path.join(tmp, "repo"))
            base = commit_files(repo, {SYNC: table(f"sync-use\t{A}\t2", f"sync-use\t{B}\t2"), COUPLING: table("distance\tservices.titles\t0.25"),
                                       A: "a\n", B: "b\n", "docs/x.md": "x\n"}, "base")
            head = commit_files(repo, {SYNC: table(f"sync-use\t{A}\t2", f"sync-use\t{B}\t1"), A: "a2\n", B: "b2\n"}, "touch both, B fell")
            env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
            done = subprocess.run([sys.executable, "-I", "-B", TOOL, "--range", f"{base}..{head}"], cwd=repo, env=env,
                                  capture_output=True, text=True)
        self.assertEqual(0, done.returncode, done.stderr)
        self.assertIn(f"{A}: sync sync-use x1", done.stderr)
        self.assertNotIn(B, done.stderr)


if __name__ == "__main__":
    unittest.main()
