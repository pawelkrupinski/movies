#!/usr/bin/env python3
"""coupling_report's file reads and writes over an in-memory disk and a scripted runner: --simulate names an existing
file, a failed sbt task says the log's tail, the report is printed and --update writes the fan-out references."""
from __future__ import annotations

import contextlib
import io
import os
import sys
import unittest
from typing import List

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "lib"))
import coupling_report  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402


class ScriptedRunner:
    """Every run exits `code`; every capture answers `refs`."""

    def __init__(self, code: int, refs: str = "") -> None:
        self.code, self.refs = code, refs
        self.ran: List[List[str]] = []

    def run(self, command: tool_process.Command) -> int:
        self.ran.append(list(command.argv))
        return self.code

    def capture(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(0, self.refs, "")


def report(files: Files, code: int, o: coupling_report.Options, refs: str = "") -> coupling_report.CouplingReport:
    return coupling_report.CouplingReport(o, {}, ScriptedRunner(code, refs), "/out", files)


class FilesTest(unittest.TestCase):
    def test_simulate_takes_an_existing_file_by_its_absolute_path(self) -> None:
        files = Files.in_memory()
        files.write_text("moves.tsv", "x\ty\n")
        o = coupling_report.Options()
        coupling_report.read_simulate(o, ["--simulate", "moves.tsv"], 0, files)
        self.assertEqual("/work/moves.tsv", o.simulate)
        with self.assertRaises(coupling_report.Usage):
            coupling_report.read_simulate(coupling_report.Options(), ["--simulate", "none.tsv"], 0, files)

    def test_a_failed_task_says_the_tail_of_its_log(self) -> None:
        files = Files.in_memory()
        files.write_text("/out/sbt.log", "".join(f"line {n}\n" for n in range(40)))
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            self.assertFalse(report(files, 1, coupling_report.Options()).sbt("couplingReport x", "/out/rows.tsv"))
        self.assertEqual(30, len([l for l in err.getvalue().splitlines() if l.startswith("line ")]))
        self.assertIn("line 39", err.getvalue())

    def test_an_empty_output_is_a_failure_a_filled_one_is_not(self) -> None:
        files = Files.in_memory()
        files.write_text("/out/sbt.log", "")
        files.write_text("/out/rows.tsv", "")
        with contextlib.redirect_stderr(io.StringIO()):
            self.assertFalse(report(files, 0, coupling_report.Options()).sbt("couplingReport x", "/out/rows.tsv"))
        files.write_text("/out/rows.tsv", "row\n")
        self.assertTrue(report(files, 0, coupling_report.Options()).sbt("couplingReport x", "/out/rows.tsv"))

    def test_update_writes_the_fanout_references(self) -> None:
        files = Files.in_memory()
        target = os.path.join(coupling_report.ROOT, "test", "resources", "coupling-fanout-refs.tsv")
        with contextlib.redirect_stdout(io.StringIO()):
            self.assertEqual(0, report(files, 0, coupling_report.Options(), "A\tB\n").update("r", "f", "c"))
        self.assertEqual("A\tB\n", files.read_text(target))


class ReportPathsTest(unittest.TestCase):
    def test_the_report_files_sit_under_the_out_directory(self) -> None:
        paths = coupling_report.report_paths("/out")
        self.assertEqual(len(coupling_report.REPORT_FILES), len(paths))
        self.assertTrue(all(p.startswith("/out/") for p in paths))


if __name__ == "__main__":
    unittest.main()
