#!/usr/bin/env python3
"""The pure decisions of infra/bin/backtest-alerts-local (backtest_local_values.py)."""
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import backtest_local_values as v  # noqa: E402
from backtest_local_binary import SyncError  # noqa: E402

ULID_A, ULID_B = "01HZZZZZZZZZZZZZZZZZZZZZZA", "01HZZZZZZZZZZZZZZZZZZZZZZB"


class ValuesTest(unittest.TestCase):
    def test_only_ulid_named_entries_are_blocks_and_only_dot_json_ones_metas(self) -> None:
        self.assertEqual({ULID_A}, v.ulids_in([ULID_A, "incoming", "x"]))
        self.assertEqual({ULID_A}, v.meta_ulids([ULID_A + ".json", "other"]))

    def test_the_newest_generation_with_a_pull_is_taken_and_none_is_an_error(self) -> None:
        names = ["20251101T060000Z", "20251102T060000Z", "20251103T060000Z.partial", "junk"]
        self.assertEqual("20251101T060000Z", v.newest_pulled(names, {"20251101T060000Z", "junk"}, "/c"))
        with self.assertRaises(SyncError):
            v.newest_pulled(names, set(), "/c")

    def test_a_failed_rsync_names_its_arguments_and_the_end_of_its_stderr(self) -> None:
        self.assertEqual("", v.rsync_failure(("-a",), 0, None))
        self.assertEqual("rsync -a x exited 23: boom", v.rsync_failure(("-a", "x"), 23, " boom\n"))
        self.assertEqual("rsync  exited 1: ", v.rsync_failure((), 1, None))

    def test_a_file_loses_its_write_bits_and_stale_lists_are_the_dot_files_from_names(self) -> None:
        self.assertEqual(0o444, v.read_only_mode(0o666))
        self.assertEqual([".files-1"], v.stale_lists([".files-1", "a"]))
        self.assertEqual(["r/a", "r/b", "r/s/c"], v.files_of([("r", ["s"], ["a", "b"]), ("r/s", [], ["c"])]))

    def test_a_prune_drops_what_the_newest_generations_no_longer_list(self) -> None:
        plan = v.prune_plan(["g1", "g2", "g3"], {"g2": {ULID_A}, "g3": {ULID_A}}, {ULID_A, ULID_B},
                            [ULID_A + ".json", ULID_B + ".json", "note"], 2)
        self.assertEqual(([ULID_B], [ULID_B + ".json"], ["g1"]), (plan.blocks, plan.metas, plan.generations))

    def test_the_snapshots_pull_covers_only_the_copied_blocks(self) -> None:
        doc = v.pull_document("t", "g", [ULID_A], [{"minTime": 1000, "maxTime": 7000}, {"minTime": 500, "maxTime": 9000}])
        self.assertEqual((0.5, 9.0), (doc["min_time"], doc["max_time"]))

    def test_the_summary_and_the_window_read_as_the_sync_line(self) -> None:
        metas = {ULID_A: {"minTime": 0, "maxTime": 7200000}}
        self.assertEqual(("1970-01-01T00:00Z", "1970-01-01T02:00Z"), v.window_of(metas, [ULID_A]))
        line = v.sync_summary("g", 3, 1, v.GIB, ("a", "b"), 2.4, "3.12.0")
        self.assertEqual("sync: generation g, 3 block(s) (1 copied, 1.00 GB), a .. b, in 2 s; prometheus 3.12.0", line)

    def test_unknown_blocks_and_files_to_fetch_and_the_venv_refusal(self) -> None:
        self.assertEqual([ULID_B], v.unknown_blocks([ULID_A, ULID_B], {ULID_A}))
        self.assertEqual([ULID_A + "/meta.json"], v.meta_files([ULID_A]))
        self.assertEqual("", v.venv_refusal(0, "x"))
        self.assertIn("cannot build the PyYAML venv: oops", v.venv_refusal(1, "oops\n"))


if __name__ == "__main__":
    unittest.main()
