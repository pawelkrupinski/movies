#!/usr/bin/env python3
"""The pure steps of scripts/identity_boot_cost_cli.py's classpath: the sbt used and the line taken from its export."""
from __future__ import annotations

import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import identity_boot_cost_cli as b  # noqa: E402


class ClasspathTest(unittest.TestCase):
    def test_the_sbt_is_the_variable_s_or_this_checkout_s_sbt_warm(self) -> None:
        self.assertEqual("/x/sbt", b.sbt_of({"KINOWO_BOOT_COST_SBT": "/x/sbt"}))
        self.assertTrue(b.sbt_of({}).endswith("/scripts/sbt-warm"))

    def test_the_classpath_is_the_last_path_line_of_the_log(self) -> None:
        self.assertEqual("/b:/c", b.last_path_line("[info] x\n/a:/z\n/b:/c\n[info] done\n"))

    def test_a_log_with_no_path_line_gives_the_empty_string(self) -> None:
        self.assertEqual("", b.last_path_line("[info] x\n"))


if __name__ == "__main__":
    unittest.main()
