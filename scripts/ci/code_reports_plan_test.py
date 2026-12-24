#!/usr/bin/env python3
"""code_reports_plan.py: a scheduled run (empty inputs) writes both reports over every production module; a dispatch
narrows the reports and the modules; an unknown one exits 2. Run: python3 scripts/ci/code_reports_plan_test.py"""
from __future__ import annotations

import contextlib
import io
import json
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import code_reports_plan  # noqa: E402


class CodeReportsPlanTest(unittest.TestCase):
    def test_a_scheduled_run_writes_both_reports_over_every_module(self) -> None:
        outputs = code_reports_plan.plan("", [])
        self.assertEqual((outputs["coverage"], outputs["mutation"]), ("true", "true"))
        self.assertEqual(json.loads(outputs["mutation-modules"]), list(code_reports_plan.PRODUCTION_MODULES))
        self.assertEqual(outputs["coverage-modules"], ",".join(code_reports_plan.PRODUCTION_MODULES))

    def test_a_dispatch_narrows_the_reports_and_the_modules_in_the_build_order(self) -> None:
        outputs = code_reports_plan.plan("mutation", ["web", "base"])
        self.assertEqual((outputs["coverage"], outputs["mutation"]), ("false", "true"))
        self.assertEqual(json.loads(outputs["mutation-modules"]), ["base", "web"])

    def test_an_unknown_report_or_module_exits_2(self) -> None:
        for argv in (["--reports", "speed"], ["--modules", "testkit"]):
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(code_reports_plan.main(argv), 2, argv)

    def test_the_outputs_are_lines_for_github_output(self) -> None:
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            self.assertEqual(code_reports_plan.main(["--reports", "coverage", "--modules", "base"]), 0)
        self.assertEqual(out.getvalue().splitlines(),
                         ["coverage=true", "mutation=false", "coverage-modules=base", 'mutation-modules=["base"]'])


if __name__ == "__main__":
    unittest.main()
