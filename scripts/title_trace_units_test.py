"""title_trace's pure decisions, with no JVM and no disk: what TitleTrace is handed, and a batch's output split by billing."""
from __future__ import annotations

import os
import unittest

import title_trace
from cli import tool_cli


def options(**fields: object) -> title_trace.Options:
    o = title_trace.Options()
    for name, value in fields.items():
        setattr(o, name, value)
    return o


class TraceArgsTest(unittest.TestCase):
    def test_a_title_and_country_are_handed_on_with_each_venue(self) -> None:
        o = options(raw="Amator", country="pl", venue=["--venue", "Muza"])
        self.assertEqual(["Amator", "--country", "pl", "--venue", "Muza"], o.args_for(False))

    def test_a_readable_batch_is_handed_on_whole(self) -> None:
        self.assertEqual(["--batch", "/x/b.tsv"], options(batch="/x/b.tsv").args_for(True))

    def test_an_unreadable_batch_is_refused_with_the_usage(self) -> None:
        with self.assertRaises(tool_cli.Refused):
            options(batch="/x/b.tsv").args_for(False)

    def test_a_batch_beside_a_title_is_refused(self) -> None:
        with self.assertRaises(tool_cli.Refused):
            options(batch="/x/b.tsv", raw="Amator").args_for(True)

    def test_no_title_or_no_country_is_refused(self) -> None:
        for o in (options(raw="Amator"), options(country="pl"), options()):
            with self.assertRaises(tool_cli.Refused):
                o.args_for(False)

    def test_more_than_two_refs_are_refused(self) -> None:
        with self.assertRaises(tool_cli.Refused):
            options(raw="a", country="pl", refs=["1", "2", "3"]).args_for(False)

    def test_trace_args_asks_the_disk_about_the_batch(self) -> None:
        self.assertEqual(os.path.isfile("/nonexistent/b.tsv"), False)
        with self.assertRaises(tool_cli.Refused):
            options(batch="/nonexistent/b.tsv").trace_args()


class TracesOfTest(unittest.TestCase):
    def test_lines_are_grouped_under_their_billing_head(self) -> None:
        lines = ["stray\n", "### pl\tMuza\tA\n", "1. ingest\n", "### pl\tMuza\tB\n", "2. peel\n", "3. search\n"]
        self.assertEqual({"pl\tMuza\tA": ["1. ingest\n"], "pl\tMuza\tB": ["2. peel\n", "3. search\n"]},
                         title_trace.traces_of(lines))

    def test_no_head_means_no_billing(self) -> None:
        self.assertEqual({}, title_trace.traces_of(["a\n", "b\n"]))


if __name__ == "__main__":
    unittest.main()
