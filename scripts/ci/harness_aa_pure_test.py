#!/usr/bin/env python3
"""harness_aa's range and path decisions: which commit the diff starts from, and which changed paths are harness paths."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import harness_aa  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class RangeBaseTest(unittest.TestCase):
    def test_since_when_it_is_an_ancestor_else_the_parent(self) -> None:
        self.assertEqual("abc", harness_aa.range_base("head", "abc", True))
        self.assertEqual("head^", harness_aa.range_base("head", "abc", False))
        self.assertEqual("head^", harness_aa.range_base("head", "", True))


class JudgementTest(unittest.TestCase):
    def test_a_clean_check_passes_and_a_nondeterministic_one_is_the_harnesss_fault(self) -> None:
        self.assertEqual(("harness A/A (de): PASS -- two replays of the head against itself wrote the same drift and flips TSVs", 0),
                         harness_aa.judgement("de", 0, ""))
        line, rc = harness_aa.judgement("de", 1, "not deterministic: x")
        self.assertEqual(1, rc)
        self.assertTrue(line.startswith("::error title=harness A/A (de)::HARNESS FAULT, not the resolver's: not deterministic: x"))

    def test_the_heads_own_flips_are_noticed_and_a_check_that_did_not_run_is_an_error(self) -> None:
        line, rc = harness_aa.judgement("uk", 1, "")
        self.assertEqual(0, rc)
        self.assertIn("the head's own verdict (see the log)", line)
        self.assertEqual(("::error title=harness A/A (uk)::the drift check could not run (exit 3): nothing was judged", 2),
                         harness_aa.judgement("uk", 3, ""))


class WatchedHitsTest(unittest.TestCase):
    def test_changed_paths_under_a_watched_prefix_come_sorted(self) -> None:
        diff = "scripts/ci/b.py\ndocs/x.md\n\nscripts/ci/a.py\n.github/z.yml\n"
        self.assertEqual(["scripts/ci/a.py", "scripts/ci/b.py"], harness_aa.watched_hits(diff, ["scripts/ci/"]))
        self.assertEqual([], harness_aa.watched_hits("", ["scripts/ci/"]))


def side(files: Files, directory: str, model: str, final: str) -> None:
    files.write_text(f"{directory}/decisions-de.jsonl", model)
    files.write_text(f"{directory}/ratchet-takes.tsv", final)


class FilesTest(unittest.TestCase):
    def test_the_watched_prefixes_skip_comments_and_blank_lines(self) -> None:
        files = Files.in_memory()
        files.write_text("paths.txt", "# why\n\nscripts/ci/\n  docs/x.md  \n")
        self.assertEqual(["scripts/ci/", "docs/x.md"], harness_aa.prefixes(files, "paths.txt"))

    def test_the_verdict_file_judges_and_an_absent_one_reads_as_no_verdict(self) -> None:
        files = Files.in_memory()
        files.write_text("verdict.txt", "not deterministic: x\n")
        self.assertEqual(1, harness_aa.judge(files, "de", 1, "verdict.txt"))
        self.assertEqual(0, harness_aa.judge(files, "de", 1, "absent.txt"))

    def test_sides_with_the_same_takes_are_unmoved_and_a_changed_film_is_moved(self) -> None:
        files = Files.in_memory()
        tsv = "country\tvenue\trawTitle\tstatus\tfilm\nde\tv\tt\tmatched\t{}\n"
        side(files, "a", '{"key": "k", "film": "f1"}\n', tsv.format("f1"))
        side(files, "b", '{"key": "k", "film": "f1"}\n', tsv.format("f1"))
        side(files, "c", '{"key": "k", "film": "f2"}\n', tsv.format("f1"))
        self.assertEqual(([], []), harness_aa.takes_differences(files, "a", "b", "de"))
        self.assertEqual((["k"], []), harness_aa.takes_differences(files, "a", "c", "de"))
        self.assertIsNone(harness_aa.takes_differences(files, "a", "missing", "de"))


if __name__ == "__main__":
    unittest.main()
