#!/usr/bin/env python3
"""estimate_lint.py: an estimate line of a design doc with no `probe:` within three lines is a warning, one with a probe
nearby is not, the exit status is 0 either way, and the tool reads docs/design/*.md only."""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import estimate_lint as lint  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TOOL = os.path.join(HERE, "estimate_lint.py")


class Findings(unittest.TestCase):
    def lines(self, text: str) -> "list[int]":
        return [f.line for f in lint.findings("docs/design/x.md", text)]

    def test_an_estimate_without_a_probe_is_found(self) -> None:
        self.assertEqual([2], self.lines("# Cost\nWe expect ~24 MB a tick.\n"))

    def test_each_estimate_shape_is_found(self) -> None:
        for line in ("this saves a day", "30% faster", "about ~7 s a run", "the saving is large", "it is estimated at ten"):
            self.assertEqual([1], self.lines(line), line)

    def test_a_probe_within_three_lines_clears_it(self) -> None:
        text = "probe: scripts/sbt-warm X, base: 2026-12-03, 260 MB\n\n\nWe expect ~24 MB a tick.\n"
        self.assertEqual([], self.lines(text))

    def test_a_probe_four_lines_away_does_not(self) -> None:
        text = "probe: X\n\n\n\nWe expect ~24 MB a tick.\n"
        self.assertEqual([5], self.lines(text))

    def test_a_probe_below_clears_it_too(self) -> None:
        self.assertEqual([], self.lines("We expect ~24 MB.\nprobe: X, base: not yet measured\n"))

    def test_prose_without_an_estimate_is_not_found(self) -> None:
        self.assertEqual([], self.lines("The resolver reads 4 families.\n"))

    def test_the_report_counts_the_warnings(self) -> None:
        found = lint.findings("docs/design/x.md", "We expect it.\n")
        self.assertIn("docs/design/x.md:1:", lint.report(found))
        self.assertIn("1 warning(s)", lint.report(found))


class InMemory(unittest.TestCase):
    def test_every_design_doc_is_read_and_no_other(self) -> None:
        files = Files.in_memory("/repo")
        files.write_text("docs/design/a.md", "We expect ~5 MB.\n")
        files.write_text("docs/design/b.md", "Nothing here.\n")
        files.write_text("docs/design/notes.txt", "We expect ~5 MB.\n")
        files.write_text("docs/c.md", "We expect ~5 MB.\n")
        self.assertEqual([("docs/design/a.md", 1)], [(f.path, f.line) for f in lint.lint_paths(files, "/repo", [])])


class Command(unittest.TestCase):
    def run_in(self, files: "dict[str, str]") -> "subprocess.CompletedProcess[str]":
        with tempfile.TemporaryDirectory() as root:
            for name, text in files.items():
                os.makedirs(os.path.dirname(os.path.join(root, name)), exist_ok=True)
                with open(os.path.join(root, name), "w", encoding="utf-8") as f:
                    f.write(text)
            return subprocess.run([sys.executable, TOOL, "--root", root], capture_output=True, text=True, check=False)

    def test_it_warns_over_design_docs_only_and_exits_zero(self) -> None:
        done = self.run_in({"docs/design/a.md": "We expect ~5 MB.\n", "docs/other.md": "We expect ~5 MB.\n"})
        self.assertEqual(0, done.returncode)
        self.assertIn("docs/design/a.md:1:", done.stdout)
        self.assertNotIn("docs/other.md", done.stdout)
        self.assertIn("1 warning(s)", done.stdout)

    def test_a_probed_estimate_leaves_no_warning(self) -> None:
        done = self.run_in({"docs/design/a.md": "We expect ~5 MB.\nprobe: X, base: not yet measured\n"})
        self.assertEqual(0, done.returncode)
        self.assertIn("0 warning(s)", done.stdout)


if __name__ == "__main__":
    unittest.main()
