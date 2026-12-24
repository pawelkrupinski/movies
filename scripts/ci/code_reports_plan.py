#!/usr/bin/env python3
# Purpose: The code reports workflow's plan: which reports it writes (coverage, mutation) and over which modules
"""THE CODE REPORTS' PLAN (.github/workflows/code-reports.yml, its plan job): which reports a run writes and over which
production modules (scripts/lib/code_tools/module_reports.py's PRODUCTION_MODULES).

  code_reports_plan.py [--reports coverage|mutation|both] [--modules a,b,...]

prints `coverage=true|false`, `mutation=true|false`, `coverage-modules=<a,b>` (scripts/coverage-report's --modules) and
`mutation-modules=<json list>` (the mutation matrix), for $GITHUB_OUTPUT. Empty flags -- a scheduled run's, whose inputs
are empty -- are both reports over every module. Exit 2 on an unknown report or module.

Tested by code_reports_plan_test.py.
"""
from __future__ import annotations

import argparse
import json
import os
import sys
from typing import Dict, List, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from code_tools.module_reports import PRODUCTION_MODULES  # noqa: E402

REPORTS = {"": ("coverage", "mutation"), "both": ("coverage", "mutation"), "coverage": ("coverage",),
           "mutation": ("mutation",)}


def plan(reports: str, modules: Sequence[str]) -> Dict[str, str]:
    """The plan's outputs; ValueError on an unknown report or module."""
    unknown = [m for m in modules if m not in PRODUCTION_MODULES]
    if reports not in REPORTS or unknown:
        raise ValueError(f"unknown report {reports!r} or module(s) {' '.join(unknown)} "
                         f"(reports: coverage mutation both; modules: {' '.join(PRODUCTION_MODULES)})")
    chosen: List[str] = [m for m in PRODUCTION_MODULES if not modules or m in modules]
    return {"coverage": str("coverage" in REPORTS[reports]).lower(),
            "mutation": str("mutation" in REPORTS[reports]).lower(),
            "coverage-modules": ",".join(chosen),
            "mutation-modules": json.dumps(chosen)}


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(prog="code_reports_plan.py")
    parser.add_argument("--reports", default="")
    parser.add_argument("--modules", default="")
    args = parser.parse_args(argv)
    try:
        outputs = plan(args.reports.strip(), [m for m in args.modules.replace(" ", ",").split(",") if m])
    except ValueError as e:
        print(f"code_reports_plan.py: {e}", file=sys.stderr)
        return 2
    print("\n".join(f"{k}={v}" for k, v in outputs.items()))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
