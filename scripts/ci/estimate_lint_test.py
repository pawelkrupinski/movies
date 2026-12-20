#!/usr/bin/env python3
"""estimate_lint.py: an estimate line of a design doc with no `probe:` within three lines is a finding, one with a probe
nearby is not, the plain report exits 0, and the tool reads docs/design/*.md only. As a RATCHET (the baseline of
probe-less estimates): a new one is refused, a frozen one is allowed, a probe added to a frozen one is a fall the push must
record, and moving a paragraph churns no row (rows are keyed by the text's hash, never the line number)."""

from __future__ import annotations

import contextlib
import io
import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "lib"))
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
import estimate_lint as lint  # noqa: E402
from harness import cli_harness  # noqa: E402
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

    def test_a_file_name_or_a_bare_expected_is_no_estimate_but_an_expected_saving_is(self) -> None:
        for line in ("pinned by `expected-schedules.txt` and `expected.tsv`", "treat it as expected, or read the key", "an expected\nversion"):
            self.assertEqual([], self.lines(line), line)
        self.assertEqual([1], self.lines("the expected cost is high"))
        self.assertEqual([1], self.lines("we expect a fall"))
        self.assertEqual([], self.lines("there is nothing expects routine review"))

    def test_a_table_header_naming_estimate_is_no_estimate_but_its_rows_are_read(self) -> None:
        table = "| Stage | Estimate |\n|---|---|\n| one | ~2 s |\n"
        self.assertEqual([3], self.lines(table))

    def test_saving_and_restoring_state_is_no_estimate(self) -> None:
        self.assertEqual([], self.lines("nested asks saving and restoring the scope"))
        self.assertEqual([1], self.lines("the saving is large"))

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


def estimate_rows(text: str) -> baseline_ratchet.Rows:
    return lint.rows(lint.findings("docs/design/x.md", text))


def checked(recorded_text: str, now_text: str) -> "tuple[bool, str]":
    """The ratchet's verdict over `now_text`'s estimates in a scratch checkout whose baseline froze `recorded_text`'s."""
    old = os.getcwd()
    with tempfile.TemporaryDirectory() as root:
        os.chdir(root)
        try:
            cli_harness.scratch_repo(root)
            os.makedirs("test/resources")
            with open(lint.BASELINE, "w") as f:
                f.write(baseline_ratchet.baseline_text(lint.SPEC, estimate_rows(recorded_text)))
            cli_harness.commit_all(root, "base")
            out = io.StringIO()
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(out):
                return baseline_ratchet.check(lint.SPEC, estimate_rows(now_text), [], trailers.checkout()), out.getvalue()
        finally:
            os.chdir(old)


FROZEN = "# A\nWe expect ~24 MB a tick.\n"


class Ratchet(unittest.TestCase):
    def test_the_frozen_estimate_is_allowed(self) -> None:
        ok, said = checked(FROZEN, FROZEN)
        self.assertTrue(ok, said)

    def test_a_new_estimate_without_a_probe_is_refused(self) -> None:
        ok, said = checked(FROZEN, FROZEN + "\n\n\n\n\nIt saves a day.\n")
        self.assertFalse(ok)
        self.assertIn("docs/design/x.md:", said)

    def test_a_new_estimate_with_a_probe_is_allowed(self) -> None:
        ok, said = checked(FROZEN, FROZEN + "\n\n\n\n\nIt saves a day.\nprobe: X, base: not yet measured\n")
        self.assertTrue(ok, said)

    def test_a_frozen_estimate_reworded_without_a_probe_is_refused(self) -> None:
        ok, _ = checked(FROZEN, "# A\nWe expect ~30 MB a tick.\n")
        self.assertFalse(ok)

    def test_adding_a_probe_to_a_frozen_estimate_is_a_fall_the_push_must_record(self) -> None:
        ok, said = checked(FROZEN, FROZEN + "probe: X, base: not yet measured\n")
        self.assertFalse(ok)
        self.assertIn(lint.UPDATE, said)

    def test_moving_a_paragraph_churns_no_row(self) -> None:
        moved = "# A\n\nA new first paragraph.\n\n  We   expect ~24 MB a tick.\n"
        self.assertEqual(estimate_rows(FROZEN), estimate_rows(moved))
        ok, said = checked(FROZEN, moved)
        self.assertTrue(ok, said)

    def test_identical_lines_of_one_doc_count_in_one_row(self) -> None:
        twice = FROZEN + "\n\n\n\n\n\n" + FROZEN
        self.assertEqual(2.0, estimate_rows(twice)[(lint.KIND, f"docs/design/x.md:{lint.text_hash('We expect ~24 MB a tick.')}")])


class Command(unittest.TestCase):
    def run_in(self, files: "dict[str, str]") -> "subprocess.CompletedProcess[str]":
        with tempfile.TemporaryDirectory() as root:
            for name, text in files.items():
                os.makedirs(os.path.dirname(os.path.join(root, name)), exist_ok=True)
                with open(os.path.join(root, name), "w", encoding="utf-8") as f:
                    f.write(text)
            return subprocess.run([sys.executable, TOOL, "--root", root], capture_output=True, text=True, check=False)

    def test_it_reports_over_design_docs_only_and_exits_zero(self) -> None:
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
