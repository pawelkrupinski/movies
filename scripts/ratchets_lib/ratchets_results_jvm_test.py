#!/usr/bin/env python3
"""ratchets_results_jvm.py: the Scala baselines the registry names become `--gate`s over the exported rows files, minus the ones a python gate
recorded; the sbt command exports every file those gates name."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ratchets_path  # noqa: E402

ratchets_path.enable()
import ratchets_results_jvm  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402


class JvmGatesTest(unittest.TestCase):
    REGISTRY = "table-language\ttest/resources/length-baseline.tsv\tScala\ntable-language\ttest/resources/scala-family-baseline.tsv\tScala\n" \
               "table-language\ttest/resources/synchronized-baseline.tsv\tScala\ntable-language\ttest/resources/scala-mixed-exceptions.tsv\tScala\n" \
               "table-language\ttest/resources/scala-warnings-baseline.tsv\tScala\ntable-language\ttest/resources/scala-safety-baseline.tsv\tScala\n"

    def test_only_scala_baselines_nobody_recorded_become_gates_over_the_one_rows_file(self) -> None:
        files = Files.in_memory()
        files.write_text("ratchets.tsv", self.REGISTRY)
        files.write_text("/rec/test/resources/synchronized-baseline.tsv", "recorded\n")
        arguments = ratchets_results_jvm.scala_gates(files, "/rec", "/j")
        self.assertEqual(arguments, [
            "--gate", "name=scala length,baseline=test/resources/length-baseline.tsv,rows=/j/quality.rows,exceptions=test/resources/quality-exceptions.tsv",
            "--gate", "name=scala scala-family,baseline=test/resources/scala-family-baseline.tsv,rows=/j/quality.rows,exceptions=test/resources/scala-mixed-exceptions.tsv",
            "--gate", "name=scala scala-safety,baseline=test/resources/scala-safety-baseline.tsv,rows=/j/quality.rows,"
                      "exceptions=test/resources/scala-mixed-exceptions.tsv:test/resources/suppress-warnings-exceptions.tsv",
            "--gate", "name=scala coupling,baseline=test/resources/coupling-baseline.tsv,rows=/j/coupling.rows,exceptions=test/resources/coupling-exemptions.tsv:test/resources/quality-exceptions.tsv"])


class SbtCommandTest(unittest.TestCase):
    def test_the_command_exports_the_quality_and_coupling_rows_the_concept_units_and_the_lint_warnings(self) -> None:
        command = ratchets_results_jvm.sbt_command("/d", "/r")
        self.assertEqual(("--rows /d/quality.rows" in command, "couplingReport /d/coupling.rows" in command, "ConceptUnits --root /r" in command,
                          command.split("; ")[-1:]),
                         (True, True, True, ["Lint/ratchetsWarnings"]))


if __name__ == "__main__":
    unittest.main()
