#!/usr/bin/env python3
# Purpose: Mutation testing of one whole production module under its unit specs (Stryker4s; a report, never a gate)
"""Mutation testing of one whole production module under its unit specs (Stryker4s; a report, never a gate)
MUTATION TESTING OF ONE WHOLE PRODUCTION MODULE UNDER ITS UNIT SPECS (Stryker4s; a report for the shared ratchets
library's mutation gate, never a gate here): every source of `<module>/src/main/scala` mutated (generated sources live
under target/ and are never mutated), the module's own unit specs run against each mutant (Stryker's coverage pass
first, so a mutant runs only the specs that reach it), and the report written where stryker4s writes it by default:
`target/stryker4s-report/<timestamp>/report.json` under its base directory, the repository root (specs read
`test/resources/...` by a root-relative path). The settings are scripts/mutation-check's (`settings`): its
touched-method run, widened to the whole module; the mutated compile drops -Werror (a mutant may warn) and never reaches
the normal build; `session clear` drops the settings afterwards. A source whose mutated form cannot be emitted (a
literal table past the JVM's method size) is left out and the run tried again, the report naming it. stryker4s.conf holds the knobs both share.

  scripts/mutation-report <module> [--concurrency N] [--sbt PROGRAM] [--log FILE]

Prints the report's path, its mutants counted by status (tab-separated), and the wall time.

  --concurrency   Stryker's test runners (forked JVMs; default 2)
  --sbt           the sbt to run (default: scripts/sbt-warm --local, this checkout's kept server; CI passes `sbt`)
  --log           sbt's output (default: mutation-report-<module>.log in the temporary directory)

Hours on a big module (worker, scrapers, common): run it on ci-runner, weekly (.github/workflows/code-reports.yml).
Exit 1 when Stryker failed or wrote no report.
"""
from __future__ import annotations

import argparse
import os
import re
import sys
import tempfile
from typing import Callable, Dict, List, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from code_tools import module_reports  # noqa: E402
from mutation_check import settings  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Runner, SubprocessRunner  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
REPORTS = os.path.join("target", "stryker4s-report")
# A source whose mutated form the compiler cannot emit (a big literal table's static initialiser past the JVM's 64 KB
# method limit: base's TextLanguage) fails the whole run; Stryker names it, and the run is tried again without it.
UNEMITTABLE = re.compile(r"Error while emitting \S*/target/stryker4s-\d+/(\S+\.scala)")
MOST_TRIES = 8


def mutation_commands(module: str, concurrency: str, excluded: Sequence[str]) -> List[str]:
    """scripts/mutation-check's settings over every source of the module but `excluded`, every one of its specs."""
    return settings(module, [f"{module}/src/main/scala/**/*.scala", *(f"!{path}" for path in excluded)], [], concurrency)


def unemittable(log: str) -> List[str]:
    """The sources (root-relative) a run's log says the compiler could not emit once mutated."""
    return sorted(set(UNEMITTABLE.findall(log)))


def excluded_next(status: int, log: str, excluded: Sequence[str], tries_left: int) -> Optional[List[str]]:
    """The sources to leave out of the next run; None when there is none to make (the run passed, named no new source
    it could not emit, or the tries are spent)."""
    more = [p for p in unemittable(log) if p not in excluded]
    return [*excluded, *more] if status != 0 and more and tries_left > 0 else None


def mutated(run: Callable[[Sequence[str]], int], read_log: Callable[[], str], module: str, concurrency: str,
            excluded: Sequence[str] = (), tries_left: int = MOST_TRIES - 1) -> Tuple[int, List[str]]:
    """Stryker over the module (`run` the sbt commands, `read_log` what they said), tried again without each source it
    could not emit: the last run's status and the sources left out."""
    status = run(mutation_commands(module, concurrency, excluded))
    retry = excluded_next(status, read_log(), excluded, tries_left)
    return (status, list(excluded)) if retry is None else mutated(run, read_log, module, concurrency, retry, tries_left - 1)


def counts_lines(counts: Dict[str, int]) -> List[str]:
    return [f"{status}\t{counts[status]}" for status in sorted(counts)] + [f"total\t{sum(counts.values())}"]


def parsed(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog="mutation-report", description=(__doc__ or "").splitlines()[0])
    parser.add_argument("module", choices=module_reports.PRODUCTION_MODULES)
    parser.add_argument("--concurrency", type=int, default=2)
    parser.add_argument("--sbt", default="")
    parser.add_argument("--log", default="")
    return parser.parse_args(argv)


def main(argv: List[str], files: Files, runner: Runner) -> int:
    args = parsed(argv)
    log = args.log or os.path.join(tempfile.gettempdir(), f"mutation-report-{args.module}.log")
    sbt = [args.sbt] if args.sbt else [os.path.join(ROOT, "scripts", "sbt-warm"), "--local"]
    started = machine.monotonic()
    env = dict(machine.environment())
    status, excluded = mutated(lambda commands: module_reports.run_then_clear(runner, sbt, env, log, commands),
                               lambda: files.read_text_or(log, "", errors="replace"), args.module, str(args.concurrency))
    report = module_reports.newest_report(files, REPORTS, "report.json")
    if status != 0 or report is None:
        print(f"mutation-report: Stryker failed (exit {status}; log: {log})", file=sys.stderr)
        return 1
    print(f"report: {files.path(report)}")
    print(f"left out: {' '.join(excluded) or 'none'}")
    print("\n".join(counts_lines(module_reports.mutation_counts(files.read_text(report)))))
    print(f"wall time: {machine.monotonic() - started:.0f} s")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files(LocalDisk(), ROOT), SubprocessRunner()))
