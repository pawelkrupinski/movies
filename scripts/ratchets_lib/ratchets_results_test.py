#!/usr/bin/env python3
"""ratchets_results.py: every gate runs with RATCHETS_RESULTS_DIR set (and a refusing one does not stop the rest), then the
library's results writer runs once, last, and its exit is the tool's."""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import ratchets_results  # noqa: E402
from ratchets import tool_process  # noqa: E402


class Failing(tool_process.RecordingRunner):
    def __init__(self, refusing: str, writer: int = 0) -> None:
        super().__init__()
        self.refusing, self.writer = refusing, writer

    def ran(self, command: tool_process.Command) -> int:
        if "ratchets.results" in command.argv:
            return self.writer
        return 1 if self.refusing in command.argv[0] else 0


class RatchetsResultsTest(unittest.TestCase):
    def test_every_gate_records_into_the_directory_then_the_document_is_written(self) -> None:
        runner = Failing("none")
        code = ratchets_results.run(runner, {"PATH": "/bin"}, "/d", "out.json", None)
        gates = runner.commands[:-1]
        self.assertEqual(
            (code, len(gates), {c.env["RATCHETS_RESULTS_DIR"] for c in gates}, runner.commands[-1].argv[-4:]),
            (0, len(ratchets_results.GATES), {"/d"}, ["--out", "out.json", "--from-dir", "/d"]))

    def test_a_refusing_gate_does_not_stop_the_others_nor_the_document(self) -> None:
        runner = Failing("py-quality-report")
        code = ratchets_results.run(runner, {}, "/d", "out.json", None)
        self.assertEqual((code, len(runner.commands)), (0, len(ratchets_results.GATES) + 1))

    def test_the_writers_exit_is_the_tools(self) -> None:
        self.assertEqual(ratchets_results.run(Failing("none", writer=2), {}, "/d", "out.json", None), 2)

    def test_the_writer_reads_the_vendored_library(self) -> None:
        command = ratchets_results.results_command({}, "/d", "o")
        self.assertEqual(command.env["PYTHONPATH"], "vendor/ratchets/python")

    def test_the_shell_gate_records_its_rows_when_handed_a_results_directory(self) -> None:
        """The gates that judge through the engine's `check` (shell gate, nosync) record through movies_checkout.record_measured."""
        root = os.path.dirname(os.path.dirname(HERE))
        with tempfile.TemporaryDirectory() as directory:
            env = dict(os.environ, RATCHETS_RESULTS_DIR=directory)
            subprocess.run([sys.executable, "-B", "scripts/design-rules/shell_gate.py", "check"], cwd=root, env=env, capture_output=True)
            recorded = os.path.join(directory, "test", "resources", "shell-baseline.tsv")
            header = open(recorded).readline() if os.path.isfile(recorded) else ""
        self.assertTrue(header.startswith("# ratchets-rows\t1\tgate=shell gate\tbaseline=test/resources/shell-baseline.tsv"), header)

    def test_a_scala_run_adds_the_concept_and_warnings_gates_and_hands_the_scala_gates_to_the_writer(self) -> None:
        runner = Failing("none")
        ratchets_results.run(runner, {}, "/d", "out.json", lambda: ["--gate", "g"])
        self.assertEqual((len(runner.commands), runner.commands[-3].argv[-2], runner.commands[-2].argv[-2], runner.commands[-1].argv[-2:]),
                         (len(ratchets_results.GATES) + 3, "ratchets.concept_gate", "ratchets.scala_warnings", ["--gate", "g"]))

    def test_the_sbt_command_exports_the_rows_the_gates_name(self) -> None:
        completed = subprocess.run([sys.executable, "-B", os.path.join(HERE, "ratchets_results.py"), "--sbt-command", "/d"], capture_output=True, text=True)
        self.assertEqual(("couplingReport /d/coupling.rows" in completed.stdout, "--rows /d/quality.rows" in completed.stdout, "ConceptUnits" in completed.stdout),
                         (True, True, True))


if __name__ == "__main__":
    unittest.main()
