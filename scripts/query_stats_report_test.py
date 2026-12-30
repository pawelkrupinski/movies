#!/usr/bin/env python3
"""scripts/query_stats_report.py, black-box (cli_harness): a REAL `$queryStats` result captured from a throwaway MongoDB
9.0.9 (test/resources/fixtures/query-stats/query-stats-9.0.9.json: 30 `tasks` and 30 `identity_traces` indexed reads, five
sorted `$in` reads, five `$unwind` aggregations, three `identity_traces` reads on an unindexed field, one insert and one update,
sampled at 100%) ranked three ways, and read from a server through a fake mongosh whose URI must never reach its command
line. Run: python3 scripts/query_stats_report_test.py"""
from __future__ import annotations

import os
import sys
import unittest
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from harness import cli_harness  # noqa: E402

FIXTURE = os.path.join(cli_harness.ROOT, "test", "resources", "fixtures", "query-stats", "query-stats-9.0.9.json")
SECRET_URI = "mongodb://reader:s3cret@db.example/admin"


def rows(done: cli_harness.Done) -> List[List[str]]:
    return [line.split("\t") for line in done.stdout.splitlines()[1:]]


class QueryStatsReportTest(cli_harness.ToolCase):
    TOOL = cli_harness.tool_path("scripts/query_stats_report.py")

    def test_the_unindexed_read_is_the_slowest_shape_and_the_worst_scan(self) -> None:
        for order in ("total", "scan"):
            done = self.run_tool("--input", FIXTURE, "--by", order)
            self.assertEqual(0, done.code, done.output)
            first = rows(done)[0]
            self.assertEqual(["us.identity_traces", "find", "3"], first[:3], order)
            self.assertGreater(float(first[6]), 1000, "scanned per returned: a full scan of ~200k documents")
            self.assertEqual('{"filter":{"detail":{"$eq":"?string"}}}', first[7])

    def test_by_count_puts_the_most_repeated_shapes_first_and_top_cuts_the_list(self) -> None:
        done = self.run_tool("--input", FIXTURE, "--by", "count", "--top", "2")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual("namespace\tcommand\texecutions\ttotal_ms\tmean_ms\tmax_ms\tscanned_per_returned\tshape",
                         done.stdout.splitlines()[0])
        self.assertEqual(["30", "30"], [r[2] for r in rows(done)])

    def test_an_indexed_read_scans_about_one_document_per_document_returned(self) -> None:
        done = self.run_tool("--input", FIXTURE, "--top", "50")
        by_shape = {r[7]: r for r in rows(done)}
        sorted_in = by_shape['{"filter":{"film":{"$in":"?array<?number>"}},"sort":{"family":1}}']
        self.assertEqual(1.0, float(sorted_in[6]))

    def test_a_server_is_read_through_mongosh_without_its_uri_on_the_command_line(self) -> None:
        self.fakes.program("mongosh", f'out(open({FIXTURE!r}).read())')
        done = self.run_tool("--uri", SECRET_URI, "--top", "1")
        self.assertEqual(0, done.code, done.output)
        self.assertEqual(["us.identity_traces", "find", "3"], rows(done)[0][:3])
        calls = self.fakes.calls("mongosh")
        self.assertEqual(1, len(calls))
        self.assertNotIn("s3cret", " ".join(calls[0]))
        self.assertIn("$queryStats", " ".join(calls[0]))

    def test_a_failing_mongosh_ends_the_tool_with_its_message(self) -> None:
        self.fakes.program("mongosh", 'err("not authorized")\nexit(2)')
        done = self.run_tool("--uri", SECRET_URI)
        self.assertNotEqual(0, done.code)
        self.assertIn("not authorized", done.output)
        self.assertNotIn("s3cret", done.output)

    def test_a_result_that_is_no_list_reports_no_shapes(self) -> None:
        empty = self.write("empty.json", "{}")
        done = self.run_tool("--input", empty)
        self.assertEqual(0, done.code, done.output)
        self.assertEqual([], rows(done))


if __name__ == "__main__":
    unittest.main()
