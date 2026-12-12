#!/usr/bin/env python3
"""scripts/convergence-findings.py first_named: the titles a set of logs name, once each, in the order first named."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from seams.tool_files import Files  # noqa: E402
_loader = importlib.machinery.SourceFileLoader("convergence_findings", os.path.join(HERE, "convergence-findings.py"))
_spec = importlib.util.spec_from_loader(_loader.name, _loader)
assert _spec is not None
findings = importlib.util.module_from_spec(_spec)
_loader.exec_module(findings)

SPLIT = "Mixed-film split: '%s'"


class FirstNamedTest(unittest.TestCase):
    def test_a_title_is_listed_once_in_the_order_it_was_first_named_across_logs(self) -> None:
        first = [SPLIT % "Dune", SPLIT % "Alien", SPLIT % "Dune"]
        second = [SPLIT % "Alien", SPLIT % "Brazil"]
        self.assertEqual(["Dune", "Alien", "Brazil"], findings.first_named([first, second]))

    def test_no_logs_name_nothing(self) -> None:
        self.assertEqual([], findings.first_named([]))
        self.assertEqual([], findings.first_named([["nothing to see"]]))


class DistinctTitlesTest(unittest.TestCase):
    def test_the_logs_are_read_in_order_and_a_bad_byte_is_replaced(self) -> None:
        files = Files.in_memory()
        files.write_text("0.log", (SPLIT % "Dune") + "\r\n")
        files.disk.write(files.path("1.log"), (SPLIT % "Alien").encode() + b"\xff\n")
        self.assertEqual(["Dune", "Alien"], findings.distinct_titles(files, ["0.log", "1.log"]))


if __name__ == "__main__":
    unittest.main()
