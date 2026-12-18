"""What a run of scripts/run-script-tests says, decided over values (script_tests_report): the rows a result adds, a
failure's block, and the durations cache read and merged -- no test runs, no file but one temporary cache.
Run: python3 scripts/lib/script_tests/script_tests_report_test.py"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from script_tests.script_tests_pool import TAIL, Result, kept_log, shell_status  # noqa: E402
from script_tests.script_tests_run import failed_status, summary_lines, whole_number  # noqa: E402
from script_tests.script_tests_report import (Report, failure_block, keep_times, longest_first,  # noqa: E402
                                              merged_times, parsed_times, read_lines, recorded)
from seams.tool_files import Files  # noqa: E402


def report(stress: int = 0, files: Files = Files.in_memory(), log_dir: str = "/logs") -> Report:
    return Report(["a_test.py", "b-test.sh"], ["", " (run 2/2)"], ["b-test.sh"], log_dir, stress, lambda: "stamp", files)


class CountedTest(unittest.TestCase):
    def test_a_pass_records_its_time_and_is_no_failure(self) -> None:
        r = report()
        self.assertTrue(r.counted(0, Result(code=0, seconds=7)))
        self.assertEqual(r.rows, ["PASS       7s  a_test.py"])
        self.assertEqual((r.seconds, r.failed, r.failed_paths), ({"a_test.py": 7}, 0, []))

    def test_a_pass_under_stress_records_no_time(self) -> None:
        r = report(stress=4)
        r.counted(0, Result(code=0, seconds=7))
        self.assertEqual(r.seconds, {})

    def test_a_failure_is_counted_and_its_row_names_the_run_and_the_floor(self) -> None:
        r = report()
        self.assertFalse(r.counted(1, Result(code=124, seconds=30)))
        self.assertEqual(r.rows, ["TIMEOUT   30s  b-test.sh (run 2/2) (floor)"])
        self.assertEqual((r.failed, r.failed_paths, r.seconds), (1, ["b-test.sh"], {}))


class KeptLogTest(unittest.TestCase):
    def test_a_kept_log_is_named_for_its_checkout_so_worktrees_never_share_a_name(self) -> None:
        with tempfile.TemporaryDirectory() as d:
            log = os.path.join(d, "run.log")
            open(log, "w").write("x")
            one = kept_log(Files.here(), log, d, "scripts/x-test.sh", "stamp", "wt-one")
            two = kept_log(Files.here(), log, d, "scripts/x-test.sh", "stamp", "wt-two")
        self.assertIn("-wt-one-", one or "")
        self.assertIn("-wt-two-", two or "")
        self.assertNotEqual(one, two)


class FailureBlockTest(unittest.TestCase):
    def test_a_short_log_is_said_whole_under_its_heading_with_where_it_is_kept(self) -> None:
        self.assertEqual(failure_block("FAIL", "a_test.py", 1, ["one", "two"], "/logs/kept.log"),
                         ["\n── FAIL a_test.py (exit 1) ──", "    one", "    two", "    (whole log: /logs/kept.log)"])

    def test_a_long_log_says_its_failing_cases_and_only_its_tail(self) -> None:
        lines = ["FAIL: test_x (Case)"] + [f"line {i}" for i in range(TAIL + 5)]
        block = failure_block("FAIL", "a_test.py", 1, lines, None)
        self.assertIn("    FAIL: test_x (Case)", block)
        self.assertNotIn("    line 4", block[block.index("    last 60 lines:"):])
        self.assertEqual(block[-1], f"    line {TAIL + 4}")
        self.assertFalse(any("(whole log:" in line for line in block))


class DurationsTest(unittest.TestCase):
    def test_rows_without_whole_seconds_are_left_out(self) -> None:
        self.assertEqual(parsed_times("a\t3\nb\tx\nc\n\nd\t12\n"), {"a": 3, "d": 12})

    def test_this_runs_times_come_first_and_replace_the_cached_ones(self) -> None:
        self.assertEqual(merged_times("a\t3\nb\t4\n", {"b": 9, "c": 1}), "b\t9\nc\t1\na\t3\n")

    def test_the_cache_kept_and_read_back(self) -> None:
        files = Files.in_memory()
        durations = "/cache/durations.tsv"
        self.assertEqual(recorded(files, durations), {})
        keep_times(files, durations, {"a": 3})
        keep_times(files, durations, {})
        keep_times(files, durations, {"b": 5})
        self.assertEqual(recorded(files, durations), {"b": 5, "a": 3})
        self.assertEqual(files.list("/cache"), ["durations.tsv"])

    def test_the_slowest_run_first_and_one_with_no_record_before_them_all_the_larger_file_first(self) -> None:
        files = Files.in_memory()
        files.write_text("/cache/durations.tsv", "slow_test.py\t30\nquick_test.py\t2\n")
        files.write_text("/root/big_test.py", "x" * 50)
        files.write_text("/root/small_test.py", "x")
        self.assertEqual(["big_test.py", "small_test.py", "slow_test.py", "quick_test.py"],
                         longest_first(files, "/root", ["quick_test.py", "small_test.py", "slow_test.py", "big_test.py"],
                                       "/cache/durations.tsv"))


class FailureLogTest(unittest.TestCase):
    def test_a_failing_runs_block_reads_its_log_from_the_disk_it_is_given(self) -> None:
        files = Files.in_memory()
        files.write_bytes("/scratch/0.log", b"one\r\ntw\xffo\n")
        self.assertEqual(["one", "tw\ufffdo"], read_lines(files, "/scratch/0.log"))
        with tempfile.TemporaryDirectory() as kept:  # the kept copy is the real disk's (shutil), so it is made in a scratch
            r = report(files=files, log_dir=kept)
            r.add(0, Result(code=1, seconds=2), "/scratch/0.log")
        self.assertIn("    tw\ufffdo", r.failures)


class SummaryTest(unittest.TestCase):
    def test_a_passing_run_says_its_rows_and_all_passed(self) -> None:
        r = report()
        r.counted(0, Result(code=0, seconds=3))
        r.counted(1, Result(code=0, seconds=4))
        self.assertEqual(["PASS       3s  a_test.py", "PASS       4s  b-test.sh (run 2/2) (floor)", "", "all 2 passed (9s)"],
                         summary_lines(r, 2, 0, [], [], "/bin/bash", 9))
        self.assertEqual(0, failed_status(r.failed, []))

    def test_a_changed_run_hints_its_heavy_tests_and_stress_says_its_verdicts_instead(self) -> None:
        r = report()
        r.counted(0, Result(code=1, seconds=3))
        lines = summary_lines(r, 1, 0, ["a_test.py"], [], "/bin/bash", 9)
        self.assertIn("--stress 4 a_test.py", lines[-2])
        self.assertEqual("1 of 2 failed (9s)", lines[-1])
        r = report(stress=4)
        r.counted(0, Result(code=1, seconds=3))
        stressed = summary_lines(r, 1, 4, ["a_test.py"], [], "/bin/bash", 9)
        self.assertIn("STRESS  a_test.py: 1 of 4 run(s) failed", stressed)
        self.assertFalse(any("--stress 4" in line for line in stressed))

    def test_floor_findings_fail_the_run_whatever_its_tests_say(self) -> None:
        self.assertEqual(1, failed_status(0, ["x"]))
        self.assertEqual(1, failed_status(1, []))

    def test_statuses_read_as_a_shell_reads_them(self) -> None:
        self.assertEqual((143, 1, 8, 0), (shell_status(-15), shell_status(1), whole_number(0, "8\n"), whole_number(1, "8")))


if __name__ == "__main__":
    unittest.main()
