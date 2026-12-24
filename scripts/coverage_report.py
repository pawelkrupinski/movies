#!/usr/bin/env python3
# Purpose: Statement coverage of every production module under its unit specs (scoverage; a report, never a gate)
"""Statement coverage of every production module under its unit specs (scoverage; a report, never a gate)
STATEMENT COVERAGE OF EVERY PRODUCTION MODULE UNDER ITS UNIT SPECS (scoverage; a report for the shared ratchets
library's coverage gate, never a gate here): coverage turned on in the modules asked (`set <module>/coverageEnabled`,
the Scala 3 compiler's own instrumentation; generated sources under target/ left out), their unit specs run, each
module's scoverage report and the aggregate written where scoverage writes them by default --
`<module>/target/scala-<version>/scoverage-report/scoverage.xml` and the root's
`target/scala-<version>/scoverage-report/scoverage.xml` -- then `session clear`, so the build is uninstrumented again.

  scripts/coverage-report [--modules base,http,...] [--sbt PROGRAM] [--log FILE]

Prints one line a module and one for the aggregate: name, statements, invoked, uncovered, percent (tab-separated, a
header first), then the wall time.

  --modules   the modules (default: every production module, scripts/lib/code_tools/module_reports.py)
  --sbt       the sbt to run (default: scripts/sbt-warm --local, this checkout's kept server; CI passes `sbt`)
  --log       sbt's output (default: coverage-report.log in the temporary directory)

The whole run is one sbt-warm command, charged by the governor. A failing spec fails the run (exit 1) and writes no
report: the next run measures again. Weekly on ci-runner: .github/workflows/code-reports.yml.
"""
from __future__ import annotations

import argparse
import os
import sys
import tempfile
from typing import List, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from code_tools import module_reports  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Runner, SubprocessRunner  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
HEADER = "module\tstatements\tinvoked\tuncovered\tpercent"


def scoverage_xml(files: Files, target: str) -> Optional[str]:
    """The scoverage.xml scoverage wrote under `target` (`scala-<version>/scoverage-report/`); None when it wrote none."""
    versions = [n for n in files.list(target) if n.startswith("scala-")] if files.is_dir(target) else []
    found = [os.path.join(target, v, "scoverage-report", "scoverage.xml") for v in versions]
    return next((p for p in found if files.is_file(p)), None)


def report_paths(files: Files, modules: Sequence[str]) -> List[Tuple[str, str]]:
    """(name, scoverage.xml) of each module and of the aggregate (`all`), where scoverage wrote them."""
    places = [(m, os.path.join(m, "target")) for m in modules] + [("all", "target")]
    found = [(name, scoverage_xml(files, target)) for name, target in places]
    return [(name, path) for name, path in found if path is not None]


def summary(files: Files, modules: Sequence[str]) -> List[str]:
    lines = [module_reports.coverage_line(name, module_reports.coverage_of(files.read_text(path)))
             for name, path in report_paths(files, modules)]
    return [HEADER, *lines]


def parsed(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog="coverage-report", description=(__doc__ or "").splitlines()[0])
    parser.add_argument("--modules", default=",".join(module_reports.PRODUCTION_MODULES))
    parser.add_argument("--sbt", default="")
    parser.add_argument("--log", default=os.path.join(tempfile.gettempdir(), "coverage-report.log"))
    return parser.parse_args(argv)


def main(argv: List[str], files: Files, runner: Runner) -> int:
    args = parsed(argv)
    modules = [m for m in args.modules.split(",") if m]
    sbt = [args.sbt] if args.sbt else [os.path.join(ROOT, "scripts", "sbt-warm"), "--local"]
    started = machine.monotonic()
    status = module_reports.run_then_clear(runner, sbt, dict(machine.environment()), args.log,
                                           module_reports.coverage_commands(modules))
    if status != 0:
        print(f"coverage-report: sbt failed (exit {status}; log: {args.log})", file=sys.stderr)
        return 1
    print("\n".join(summary(files, modules)))
    print(f"wall time: {machine.monotonic() - started:.0f} s")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files(LocalDisk(), ROOT), SubprocessRunner()))
