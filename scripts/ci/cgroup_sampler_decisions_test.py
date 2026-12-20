#!/usr/bin/env python3
"""cgroup_sampler.py's decisions, over values: plain unit tests, no /proc, no files (the black-box cases are
cgroup_sampler_test.py's)."""
from __future__ import annotations

import os
import sys
import unittest
from typing import Callable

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

    def test_the_memory_lines_name_each_file_and_survive_unreadable_ones(self) -> None:
        stat = {"anon": "2000000000", "shmem": "0", "file": "5"}
        lines = cs.memory_lines("max\n", "3000000000\n", "anon 1000000000\n", "low 0\nhigh 0\n", stat)
        self.assertEqual(["[cgroup] memory.max max (unlimited)", "[cgroup] memory.peak 3000000000 (3.00 GB) -- page cache included",
                          "[cgroup] max anon 1000000000 (1.00 GB)", "[cgroup] memory.events: low 0 high 0 ",
                          "[cgroup] now: anon 2.00 GB, shmem 0.00 GB, file 0.00 GB"], lines)
        self.assertEqual("[cgroup] memory.peak ? (0.00 GB) -- page cache included",
                         cs.memory_lines("1000000000", None, None, None, stat)[1])

    def test_pressure_columns_take_some_and_full_totals_where_a_column_exists(self) -> None:
        both = [["some", "avg10=0.00", "total=7"], ["full", "avg10=0.00", "total=9"], []]
        self.assertEqual({"s": "7", "f": "9"}, cs.psi_columns(both, "s", "f"))
        self.assertEqual({"s": "7"}, cs.psi_columns(both, "s", None))
        self.assertEqual({}, cs.psi_columns([], "s", "f"))

    def test_net_totals_sum_every_link_but_loopback_and_say_nothing_without_one(self) -> None:
        def device(name: str, rx: int, tx: int) -> list[str]:
            return [name, str(rx)] + ["0"] * 7 + [str(tx)] + ["0"] * 6
        self.assertEqual({"net_rx_bytes": "30", "net_tx_bytes": "7"},
                         cs.net_totals([device("lo:", 5, 5), device("eth0:", 10, 3), device("eth1:", 20, 4)]))
        self.assertEqual({}, cs.net_totals([device("lo:", 5, 5), ["Inter-|"]]))

    def test_io_lines_give_each_devices_written_bytes_or_zero(self) -> None:
        self.assertEqual(["[cgroup] io.stat 8:0 wbytes 2000000000 (2.00 GB)", "[cgroup] io.stat 8:16 wbytes 0 (0.00 GB)"],
                         cs.io_lines("8:0 rbytes=1 wbytes=2000000000 rios=3\n8:16 rbytes=1\n"))
        self.assertEqual([], cs.io_lines(None))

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

    def test_free_disk_is_the_hosts_df_of_the_workspace(self) -> None:
        host = FakeHost(df="Filesystem 1K used avail cap\n/dev/x 9 9 77 5% /\n")
        self.assertEqual("77", cs.Machine("/proc", {"GITHUB_WORKSPACE": "/data"}, host).free_kb())
        self.assertEqual(["/data"], host.df_targets)
        self.assertEqual("", cs.Machine("/proc", {}, FakeHost(df="")).free_kb())

    def test_a_series_row_reads_the_hosts_proc_files_and_clock(self) -> None:
        host = FakeHost(files={"/p/loadavg": "0.5 0.4 0.3 2/90 7\n", "/p/meminfo": "MemTotal: 10 kB\nMemAvailable: 4 kB\n"},
                        now=42.0)
        cells = cs.Machine("/p", {}, host).series_line().split("\t")
        self.assertEqual(("42", "0.5", "2", "10", "4"), (cells[0], cells[cs.SERIES_HEADER.index("load1")],
                         cells[cs.SERIES_HEADER.index("procs_running")], cells[cs.SERIES_HEADER.index("mem_total_kb")],
                         cells[cs.SERIES_HEADER.index("mem_avail_kb")]))

    def test_processes_are_read_from_every_pid_directory_of_the_host(self) -> None:
        host = FakeHost(files={"/p/7/stat": stat(7, "java", 10, 4, 2560) + "\nsecond line", "/p/8/stat": stat(8, "sh", 1, 1, 1)})
        commands, jvms = cs.process_rows("/p", 4096, host)
        self.assertEqual((["7"], {"java", "sh"}), (jvms, set(commands)))

    def test_headers_are_written_only_to_a_missing_or_empty_file(self) -> None:
        host = FakeHost(files={"/o.series": "has rows\n", "/o.procs": ""})
        cs.Sampler({"CGROUP_SAMPLER_OUT": "/o"}, host).headers()
        self.assertEqual("has rows\n", host.files["/o.series"])
        self.assertEqual(cs.PROCS_HEADER, host.files["/o.procs"])

    def test_each_new_jvm_command_line_is_kept_once_and_maxima_replace_the_file(self) -> None:
        host = FakeHost(files={"/p/7/cmdline": "java\0-Xmx1g", "/c/memory.stat": "anon 5\nshmem 3\n"})
        sampler = cs.Sampler({"CGROUP_SAMPLER_OUT": "/o", "PROC_ROOT": "/p", "CGROUP_ROOT": "/c"}, host)
        sampler.keep_jvms(["7"])
        sampler.keep_jvms(["7"])
        self.assertEqual("7\tjava -Xmx1g\n", host.files["/o.jvms"])
        sampler.keep_maxima({})
        self.assertEqual("anon 5\nshmem 3\nanon+shmem 8\njava-rss 0\nmongod-rss 0\n", host.files["/o"])

    def test_the_gc_summary_reads_its_log_through_the_host(self) -> None:
        log = "Pause Young 8000M->3000M(10240M) 1ms\nPause Full 9000M->2000M(10240M) 9ms\n"
        self.assertIn("2 collections, max after-GC heap 3000 MB, max committed 10240 MB, 1 full",
                      cs.gc_summary("/g", FakeHost(files={"/g": log})))


class Start(unittest.TestCase):
    def test_start_hands_the_loop_to_the_host_and_returns_at_once(self) -> None:
        host = FakeHost()
        sampler = cs.Sampler({}, host)
        self.assertEqual(0, cs.start(sampler, 5.0, host))
        self.assertEqual(1, len(host.detached))  # a detached child runs it: nothing ran here


class FakeHost:
    """cgroup_sampler.Host over a dict of path -> text."""

    def __init__(self, files: "dict[str, str] | None" = None, df: str = "", now: float = 0.0) -> None:
        self.files = dict(files or {})
        self.df_output = df
        self.df_targets: "list[str]" = []
        self.now = now
        self.detached: "list[Callable[[], None]]" = []

    def read(self, path: str) -> "str | None":
        return self.files.get(path)

    def glob(self, pattern: str) -> "list[str]":
        import fnmatch
        return sorted(p for p in self.files if fnmatch.fnmatch(p, pattern))

    def size_of(self, path: str) -> "int | None":
        return len(self.files[path]) if path in self.files else None

    def append(self, path: str, text: str) -> None:
        self.files[path] = self.files.get(path, "") + text

    def write(self, path: str, text: str) -> None:
        self.files[path] = text

    def replace(self, path: str, text: str) -> None:
        self.files[path] = text

    def df(self, target: str) -> str:
        self.df_targets.append(target)
        return self.df_output

    def wall(self) -> float:
        return self.now

    def sleep(self, seconds: float) -> None:
        pass

    def page_size(self) -> int:
        return 4096

    def run_detached(self, task: "Callable[[], None]") -> None:
        self.detached.append(task)


if __name__ == "__main__":
    unittest.main()
