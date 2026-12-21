#!/usr/bin/env python3
"""scripts/class_cycles.py's `cycles_task`: the sbt task that writes the class cycles."""
from __future__ import annotations

import os
import sys
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
sys.path.insert(0, os.path.join(HERE, "ci"))
sys.path.insert(0, HERE)
import class_cycles as c  # noqa: E402


class CyclesTaskTest(unittest.TestCase):
    def test_the_task_names_the_package_and_the_report_file(self) -> None:
        self.assertEqual("couplingClassCycles services.x /t/cycles.md", c.cycles_task(c.Options(package="services.x"), "/t/cycles.md"))

    def test_a_proposed_order_is_appended(self) -> None:
        self.assertEqual("couplingClassCycles services.x /t/c.md a<b", c.cycles_task(c.Options(package="services.x", order="a<b"), "/t/c.md"))


if __name__ == "__main__":
    unittest.main()
