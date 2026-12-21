#!/usr/bin/env python3
"""The pure decisions of the drift check's judge, store and replay modules (identity_drift_check_judge.py,
_store.py, _replay.py): what was inside their effectful methods before they were split off."""
from __future__ import annotations

import os
import sys
import io
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "..", "lib")]
import identity_drift_check_judge as judge  # noqa: E402
import identity_drift_check_replay as replay  # noqa: E402
import identity_drift_check_store as store  # noqa: E402
from cli import tool_actions  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402


class DifferentialTest(unittest.TestCase):
    def test_a_seed_with_new_flips_is_red_and_the_counts_add_up(self) -> None:
        result = judge.Differential()
        result.add("1", 2, 1, 0)
        result.add("2", 0, 3, 4)
        self.assertEqual((2, 4, 4), (result.new, result.pre, result.removed))
        self.assertEqual((["1"], ["2"]), (result.red, result.calm))
        self.assertEqual("1\n2\n", result.seed_lines())

    def test_the_backlog_notice_only_when_a_flip_is_in_the_base_too(self) -> None:
        result = judge.Differential()
        self.assertIsNone(result.backlog_notice("1"))
        result.add("1", 0, 2, 0)
        notice = result.backlog_notice("1")
        self.assertIsNotNone(notice)
        self.assertTrue((notice or "").startswith("2 pre-existing (backlog) flip(s) on seed(s) 1"))

    def test_the_summary_line_of_the_diff_is_read_whatever_order_its_counts_come_in(self) -> None:
        self.assertEqual((3, 5, 7), judge.diff_counts("drift diff: new=3 pre-existing=5 removed=7"))

    def test_the_base_argument_names_the_same_code_or_the_base_flips(self) -> None:
        self.assertEqual((["--same-code"], "base abcdefabcdef (the same identity code: nothing replayed twice)"),
                         judge.diff_side("same-code", "abcdefabcdef123", "/out/flips.tsv"))
        self.assertEqual((["--base", "/out/flips.tsv"], "base abcdefabcdef (resolved)"),
                         judge.diff_side("resolved", "abcdefabcdef123", "/out/flips.tsv"))


class ReportsTest(unittest.TestCase):
    def test_only_the_scenario_lines_are_kept(self) -> None:
        self.assertEqual("scenario: a\nscenario: b\n", judge.scenario_lines("scenario: a\nnoise\nscenario: b\n"))

    def test_the_reproducer_adds_each_slice_relative_to_the_checkout(self) -> None:
        said = judge.reproduction("uk", "/w", "1,2", "/w/test/s1.tsv\n\n/elsewhere/s2.tsv\n")
        self.assertEqual("IdentityDrift uk --seed 1,2; slice: IdentityDrift uk --slice test/s1.tsv --seed 1,2"
                         "; slice: IdentityDrift uk --slice /elsewhere/s2.tsv --seed 1,2", said)
        self.assertEqual("IdentityDrift uk --seed 3", judge.reproduction("uk", "/w", "3", ""))


class StoreTest(unittest.TestCase):
    def test_the_recording_key_moves_with_every_input(self) -> None:
        base = store.recording_digest("uk", ["a", "b", "c"], [b"x"], ["f 1"])
        self.assertEqual(24, len(base))
        self.assertEqual(base, store.recording_digest("uk", ["a", "b", "c"], [b"x"], ["f 1"]))
        for other in (store.recording_digest("us", ["a", "b", "c"], [b"x"], ["f 1"]),
                      store.recording_digest("uk", ["a", "b", "d"], [b"x"], ["f 1"]),
                      store.recording_digest("uk", ["a", "b", "c"], [b"y"], ["f 1"]),
                      store.recording_digest("uk", ["a", "b", "c"], [b"x"], ["f 2"])):
            self.assertNotEqual(base, other)

    def test_a_result_is_stored_once_and_only_when_there_is_a_store_and_something_to_store(self) -> None:
        self.assertTrue(store.worth_keeping("rel", True, 10, False))
        for args in (("", True, 10, False), ("rel", False, 0, False), ("rel", True, 0, False), ("rel", True, 10, True)):
            self.assertFalse(store.worth_keeping(*args), args)

    def test_the_kind_is_the_asset_name_after_drift(self) -> None:
        self.assertEqual("flips", store.asset_kind("drift-flips-uk-1-abc.tsv.gz"))


class GuardTest(unittest.TestCase):
    def test_only_a_running_guard_with_no_reason_is_idle(self) -> None:
        self.assertTrue(replay.guard_idle(False, True))
        self.assertFalse(replay.guard_idle(True, True))
        self.assertFalse(replay.guard_idle(False, False))


class OverFilesTest(unittest.TestCase):
    """What the check's modules read and list through the injected Files (an in-memory one: no temp directory)."""

    def test_the_enrichment_listing_names_each_file_below_the_countrys_directory_with_its_size(self) -> None:
        files = Files.in_memory()
        files.write_text("/fx/enrichment-uk/b/two.json", "xx")
        files.write_text("/fx/enrichment-uk/one.json", "x")
        files.write_text("/fx/enrichment-us/other.json", "xxx")
        self.assertEqual(["b/two.json 2", "one.json 1"], store.enrichment_listing(files, "/fx", "uk"))
        self.assertEqual([], store.enrichment_listing(files, "/fx", "pl"))

    def test_the_tail_is_the_last_lines_of_a_log_and_nothing_for_a_missing_one(self) -> None:
        files = Files.in_memory()
        files.write_text("/o/sbt.log", "a\nb\nc\n")
        self.assertEqual("b\nc\n", replay.tail(files, "/o/sbt.log", 2))
        self.assertEqual("", replay.tail(files, "/o/missing.log"))

    def test_a_memory_guard_reason_counts_only_when_the_file_has_text(self) -> None:
        files = Files.in_memory()
        files.write_text("/o/empty", "")
        files.write_text("/o/why", "oom")
        self.assertEqual([False, False, True], [replay.has_reason(files, p) for p in ("/o/none", "/o/empty", "/o/why")])

    def test_the_new_flip_files_are_the_out_directorys_new_tsvs_sorted_and_none_when_it_is_missing(self) -> None:
        files = Files.in_memory()
        for name in ("new-2.tsv", "new-1.tsv", "flips-uk.tsv", "new-3.txt"):
            files.write_text(f"/out/{name}", "")
        def made(out: str) -> judge.Judge:
            return judge.Judge("/r", "uk", out, {}, tool_process.SubprocessRunner(), tool_actions.Actions({}, io.StringIO(), files), files)

        self.assertEqual(["/out/new-1.tsv", "/out/new-2.tsv"], made("/out").new_flips())
        self.assertEqual([], made("/nowhere").new_flips())


class JudgementSteps(unittest.TestCase):
    def test_a_red_names_its_seeds_else_every_seed_and_any_failure_makes_it_red(self) -> None:
        self.assertEqual("3 4", judge.judged_seeds(["3", "4"], "1 2"))
        self.assertEqual("1 2", judge.judged_seeds([], "1 2"))
        self.assertFalse(judge.is_red(0, 0, 0))
        self.assertTrue(judge.is_red(0, 1, 0))
        self.assertTrue(judge.is_red(0, 0, 2))

    def test_the_differential_log_is_its_lines_and_the_counts_summary_last(self) -> None:
        self.assertEqual(("a\nb\n", "## pl: 1, 2, 3"), judge.diff_lines("a\nb\n## pl: 1, 2, 3\n"))

    def test_a_scenario_status_is_the_same_different_or_unreadable(self) -> None:
        self.assertEqual(["7"], judge.differing("7", 1))
        self.assertEqual([], judge.differing("7", 0))
        self.assertFalse(judge.unreadable_code(0))
        self.assertFalse(judge.unreadable_code(1))
        self.assertTrue(judge.unreadable_code(2))


if __name__ == "__main__":
    unittest.main()
