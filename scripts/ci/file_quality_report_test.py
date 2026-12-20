#!/usr/bin/env python3
"""scripts/ci/file_quality_report.py, the entry the Swift/Kotlin and the Nix/Terraform/Twirl report scripts share: its command line over
the library's gate, in a scratch checkout (the gate's own rules are the library's tests'). Run: python3 scripts/ci/file_quality_report_test.py"""
from __future__ import annotations

import contextlib
import io
import os
import shutil
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path[:0] = [HERE]
import file_quality_report  # noqa: E402

REGISTRY = ("setting\tdesign-rules\ttest/resources/design-rules.tsv\nsetting\tbaselines-dir\ttest/resources\n"
            "quality-language\tnix\tbaseline=test/resources/nix-quality-baseline.tsv\n")
BASELINE = "limit\tfile-lines\t500\nlimit\tcopies\t0\nlimit\tclone-tokens\t50\n"


class FileQualityReportTest(unittest.TestCase):
    def setUp(self) -> None:
        self.where = os.getcwd()
        self.root = tempfile.mkdtemp(prefix="file-quality-report-")
        self.addCleanup(shutil.rmtree, self.root, True)
        self.addCleanup(os.chdir, self.where)
        os.makedirs(os.path.join(self.root, "test", "resources"))
        shutil.copy(os.path.join(ROOT, "test", "resources", "design-rules.tsv"), os.path.join(self.root, "test", "resources"))
        self.write("ratchets.tsv", REGISTRY)
        self.write("test/resources/nix-quality-baseline.tsv", BASELINE)
        self.write("a.nix", "{ }\n")
        for command in (["init", "-q"], ["add", "-A"], ["-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "x"]):
            subprocess.run(["git", *command], cwd=self.root, check=True)
        os.chdir(self.root)

    def write(self, path: str, text: str) -> None:
        with open(os.path.join(self.root, path), "w", encoding="utf-8") as handle:
            handle.write(text)

    def track(self, path: str, text: str) -> None:
        self.write(path, text)
        subprocess.run(["git", "add", path], cwd=self.root, check=True)

    def run_entry(self, *argv: str) -> int:
        with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
            return file_quality_report.main(["--served", "nix", *argv])

    def test_out_writes_the_languages_limits_and_the_held_rows_past_them(self) -> None:
        self.track("long.nix", "".join(f"x{i} = {i};\n" for i in range(501)))
        out = os.path.join(self.root, "out")
        self.assertEqual(0, self.run_entry("--out", out))
        with open(os.path.join(out, "nix-over-limit.tsv"), encoding="utf-8") as handle:
            rows = handle.read().splitlines()
        self.assertIn("limit\tfile-lines\t500", rows)
        self.assertIn("file-lines\tlong.nix\t501", rows)
        self.assertNotIn("file-lines\ta.nix\t1", rows)

    def test_check_is_the_gates_verdict_red_for_a_new_file_past_a_limit_and_green_without_it(self) -> None:
        self.assertEqual(0, self.run_entry("--check"))
        self.track("long.nix", "".join(f"x{i} = {i};\n" for i in range(501)))
        self.assertEqual(1, self.run_entry("--check"))

    def test_without_check_update_or_out_it_could_not_run(self) -> None:
        self.assertEqual(2, self.run_entry())

    def test_a_language_the_entry_does_not_serve_has_no_row_so_could_not_measure(self) -> None:
        self.assertEqual(2, self.run_entry("--check", "--language", "swift"))


if __name__ == "__main__":
    unittest.main()
