#!/usr/bin/env python3
"""scripts/convergence-findings.py first_named: the titles a set of logs name, once each, in the order first named."""
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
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
    def test_the_logs_are_read_from_disk_in_order(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as root:
            paths = []
            for index, line in enumerate((SPLIT % "Dune", SPLIT % "Alien")):
                paths.append(os.path.join(root, f"{index}.log"))
                with open(paths[-1], "w") as f:
                    f.write(line + "\n")
            self.assertEqual(["Dune", "Alien"], findings.distinct_titles(paths))


if __name__ == "__main__":
    unittest.main()
