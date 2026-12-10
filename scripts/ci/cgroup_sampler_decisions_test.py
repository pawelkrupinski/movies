#!/usr/bin/env python3
"""cgroup_sampler.py's decisions, over values: plain unit tests, no /proc, no files (the black-box cases are
cgroup_sampler_test.py's)."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cgroup_sampler as cs  # noqa: E402


def stat(pid: int, comm: str, ticks: int, threads: int, rss_pages: int) -> str:
    # pid (comm) state ... utime(12) stime(13) ... num_threads(18) ... rss(22), fields counted after the ")"
    after = ["S"] + ["0"] * 21
    after[11], after[12], after[17], after[21] = str(ticks), "0", str(threads), str(rss_pages)
    return f"{pid} ({comm}) " + " ".join(after)


class Decisions(unittest.TestCase):
    def test_df_reads_the_available_column_of_its_data_line(self) -> None:
        self.assertEqual("1234", cs.df_free_column("Filesystem 1K used avail cap\n/dev/x 9 9 1234 5% /\n"))
        self.assertEqual("", cs.df_free_column("Filesystem 1K used avail cap\n"))
        self.assertEqual("/", cs.df_target({}))
        self.assertEqual("/w", cs.df_target({"GITHUB_WORKSPACE": "/w"}))

    def test_a_series_row_follows_the_header_order_and_leaves_gaps_empty(self) -> None:
        cells = cs.series_text({"t": "5", "load1": "0.5"}).rstrip("\n").split("\t")
        self.assertEqual(len(cs.SERIES_HEADER), len(cells))
        self.assertEqual(("5", "0.5", ""), (cells[0], cells[cs.SERIES_HEADER.index("load1")], cells[1]))

    def test_processes_are_summed_per_command_and_each_jvm_pid_is_kept(self) -> None:
        commands, jvms = cs.fold_processes([stat(7, "java", 10, 4, 2560), stat(8, "my cmd", 3, 1, 1),
                                            stat(9, "my cmd", 4, 2, 1), "garbage"], 4096)
        self.assertEqual(["7"], jvms)
        self.assertEqual((1, 10, 4, 10240.0), (commands["java"].count, commands["java"].ticks,
                                              commands["java"].threads, commands["java"].rss_kb))
        self.assertEqual((2, 7, 3), (commands["my_cmd"].count, commands["my_cmd"].ticks, commands["my_cmd"].threads))

    def test_only_big_commands_and_java_and_mongod_are_kept(self) -> None:
        commands, _ = cs.fold_processes([stat(1, "bash", 1, 1, 10), stat(2, "mongod", 1, 1, 10),
                                         stat(3, "big", 1, 1, 10000)], 4096)
        self.assertEqual({"mongod", "big"}, set(cs.kept_commands(commands)))
        self.assertEqual("5\tmongod\t1\t40\t1\t1\n", cs.procs_text("5", {"mongod": commands["mongod"]}))

    def test_maxima_only_rise(self) -> None:
        commands, _ = cs.fold_processes([stat(2, "java", 1, 1, 256)], 4096)
        first = cs.maxima_after({"anon": 0, "shmem": 0, "anon+shmem": 0, "java-rss": 0, "mongod-rss": 0}, 5, 3, commands)
        self.assertEqual((5, 3, 8, 1048576, 0), tuple(first.values()))
        lower = cs.maxima_after(first, 1, 1, {})
        self.assertEqual(first["anon+shmem"], lower["anon+shmem"])
        self.assertEqual(1048576, lower["java-rss"])

    def test_a_header_is_owed_to_a_missing_or_empty_file_and_the_page_size_override_wins(self) -> None:
        self.assertEqual([True, True, False], [cs.needs_header(None), cs.needs_header(0), cs.needs_header(9)])
        self.assertEqual(8192, cs.page_size("8192", 4096))
        self.assertEqual(4096, cs.page_size("", 4096))
        self.assertEqual(4096, cs.page_size("0", 4096))


if __name__ == "__main__":
    unittest.main()
