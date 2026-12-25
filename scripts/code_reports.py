#!/usr/bin/env python3
# Purpose: Whole-module coverage (scoverage) and mutation (Stryker4s) reports of the production modules, which the library's report gates judge
"""Whole-module coverage (scoverage) and mutation (Stryker4s) reports of the production modules, which the library's report gates judge
THE WHOLE-MODULE CODE REPORTS, for the shared ratchets library's coverage gate (uncovered statements per file) and
mutation gate (surviving mutants per file) to read; this tool writes them, the weekly workflow runs the gates over
them. Each writes its tool's DEFAULT report, where the gates read it without setup:

  scripts/coverage-report [--modules base,http,...] [--sbt PROGRAM] [--cores N] [--log FILE]
      coverage turned on in the modules asked (`set <module>/coverageEnabled`, the Scala 3 compiler's own instrumentation;
      generated sources -- Twirl views, routes, BuildInfo, all under target/ -- left out), their unit specs run, then
      scoverage's reports: `<module>/target/scala-<version>/scoverage-report/scoverage.xml` and the aggregate's
      `target/scala-<version>/scoverage-report/scoverage.xml`. Prints a line a module and one for the aggregate (`all`):
      name, statements, invoked, uncovered, percent (tab-separated, under a header). A failing spec fails the run.

  scripts/mutation-report <module> [--concurrency N] [--sbt PROGRAM] [--cores N] [--log FILE]
      Stryker4s over every source of `<module>/src/main/scala` and all the module's unit specs (scripts/mutation-check's
      settings, widened to the whole module: the base directory the repository root, -Werror dropped from the mutated
      compile only), its report at `target/stryker4s-report/<timestamp>/report.json`. A source whose mutated form cannot
      be emitted (a literal table past the JVM's method size: base's TextLanguage), or whose mutated compile errors
      Stryker cannot remove (a macro's splice, a Mongo BsonMagnets conversion), is left out and the run tried again;
      a failed initial test run is made once more with the test runners' output logged, to name the failing specs.
      Prints the report's path, the sources left out and its mutants by status (a failed run: the sources left out,
      on stderr). --concurrency: test runners (default 2).

  scripts/code_reports.py plan [--reports coverage|mutation|both] [--modules a,b,...]
      the workflow's plan job: `coverage=true|false`, `mutation=true|false`, `coverage-modules=<a,b>`,
      `mutation-modules=<json list>`, and `coverage-gate` / `mutation-gate` (true when that report runs over EVERY module:
      only a whole report is judged by the library's uncovered and surviving-mutants gates) for $GITHUB_OUTPUT. Empty
      flags (a scheduled run's) are both reports, every module.

  --modules   every production module by default (PRODUCTION_MODULES)
  --sbt       the sbt to run (default: scripts/sbt-warm --local, this checkout's kept server, charged by the governor;
              CI passes `sbt`)
  --log       sbt's output (default: target/<report>-report.log)
  --cores     the cores every JVM of the run may use: `-XX:ActiveProcessorCount=N` in JAVA_TOOL_OPTIONS (sbt, its test
              forks, Stryker's test runners) and one test fork at a time (KINOWO_TEST_FORKS=1). CI passes the runner
              scheduler's measurement budget (runner_scheduling/model.py `job_cpus`): a container has no CPU quota,
              and unbounded, Code reports #2's coverage burnt 12-13 of the measure cpuset's 14 CPUs for hours while
              31 measurement jobs waited on cores (2026-12-25, Ratchets results #2 stuck).

Instrumentation never reaches the normal build: the plugins (project/refactor-tools.sbt) instrument nothing until a `set`
asks, `session clear` drops those settings after each run (a failed one too), and no run publishes its build to
scripts/sbt-warm's shared build cache. Weekly on ci-runner: .github/workflows/code-reports.yml. Exit 1 when sbt failed
or wrote no report; 2 a usage error.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import sys
import xml.etree.ElementTree as ElementTree
from collections import Counter
from typing import Callable, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from mutation_check import newest_report, settings  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402

TOOLS = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# The modules holding production code with unit specs of their own (geodata has none; the kits, e2e, quality and
# repochecks hold no production code).
PRODUCTION_MODULES = ("base", "http", "common", "identity", "scrapers", "web", "worker")
GENERATED = ".*/target/.*"
CLEAR = "session clear"
UNPUBLISHED = {"KINOWO_SBT_CACHE_PUBLISH": "0"}
HEADER = "module\tstatements\tinvoked\tuncovered\tpercent"
REPORTS = os.path.join("target", "stryker4s-report")
UNEMITTABLE = re.compile(r"Error while emitting \S*/target/stryker4s-\d+/(\S+\.scala)")
# Stryker4s' UnableToFixCompilerErrorsException lists each source whose mutated compile errors it could not trace back
# to a mutant, `<module>/src/main/scala/<path>.scala: '<error>` (a quoted macro's splice; a Mongo BsonMagnets implicit
# conversion the mutant switch's `match` hides from its expected type), then fails the whole run (Code reports #5:
# common, identity, web and worker). sbt colours the line, so the path starts after whitespace or a colour escape --
# never inside a word (a debug run's `Removing ... from /abs/common/src/...` would give `mon/src/...`).
UNFIXABLE = re.compile(r"(?:^|\s|\x1b\[[0-9;]*m)([A-Za-z0-9_-]+/src/main/scala/[^\s:']+\.scala): '", re.MULTILINE)
# Each try must leave out a source the run before did not, so the runs end with the module's sources; the bound only
# caps the cost (a round's failed compile takes ~1.5 min). 8 was too few: worker's Mongo stores failed one a round and
# the ninth came after the tries were spent (Code reports #6, run 51783892010).
MOST_TRIES = 40


# ── coverage ─────────────────────────────────────────────────────────────────────────────────────────────────────────
def coverage_commands(modules: Sequence[str]) -> List[str]:
    """Coverage on in `modules` only, their unit specs run, each module's report and the aggregate written."""
    sets = [c for m in modules for c in (f"set {m}/coverageEnabled := true",
                                         f'set {m}/coverageExcludedFiles := "{GENERATED}"')]
    tests = "all " + " ".join(f"{m}/Test/test" for m in modules)
    return sets + [tests] + [f"{m}/coverageReport" for m in modules] + ["coverageAggregate"]


def coverage_line(name: str, xml: str) -> str:
    """A scoverage.xml's totals (its root's statement-count and statements-invoked) as a summary line."""
    root = ElementTree.fromstring(xml)
    statements, invoked = int(root.get("statement-count", "0")), int(root.get("statements-invoked", "0"))
    percent = 100.0 * invoked / statements if statements else 100.0
    return f"{name}\t{statements}\t{invoked}\t{statements - invoked}\t{percent:.2f}"


def scoverage_xml(files: Files, target: str) -> Optional[str]:
    """The scoverage.xml scoverage wrote under `target` (`scala-<version>/scoverage-report/`); None when it wrote none."""
    versions = [n for n in files.list(target) if n.startswith("scala-")] if files.is_dir(target) else []
    found = [os.path.join(target, v, "scoverage-report", "scoverage.xml") for v in versions]
    return next((p for p in found if files.is_file(p)), None)


def coverage_summary(files: Files, modules: Sequence[str]) -> List[str]:
    places = [(m, os.path.join(m, "target")) for m in modules] + [("all", "target")]
    found = [(name, scoverage_xml(files, target)) for name, target in places]
    return [HEADER, *(coverage_line(name, files.read_text(path)) for name, path in found if path is not None)]


# ── mutation ─────────────────────────────────────────────────────────────────────────────────────────────────────────
def mutation_commands(module: str, concurrency: str, excluded: Sequence[str]) -> List[str]:
    """scripts/mutation-check's settings over every source of the module but `excluded`, every one of its specs."""
    return settings(module, [f"{module}/src/main/scala/**/*.scala", *(f"!{path}" for path in excluded)], [], concurrency)


# Stryker's "Initial test run failed" names no test: its runners' own output (each failing spec) is logged only at debug
# level (Code reports #6: common, identity and web), so such a run is made once more to say it, and still fails.
INITIAL_RUN_FAILED = "InitialTestRunFailedException"


def diagnosis_commands(module: str, concurrency: str, excluded: Sequence[str]) -> List[str]:
    """[[mutation_commands]] with the test runners' output logged."""
    *sets, stryker = mutation_commands(module, concurrency, excluded)
    return [*sets, f"set {module}/strykerDebugLogTestRunnerStdout := true",
            f"set {module}/stryker/logLevel := Level.Debug", stryker]


def unemittable(log: str) -> List[str]:
    """The sources (root-relative) a run's log says the compiler could not emit once mutated, or Stryker could not
    compile once mutated."""
    return sorted(set(UNEMITTABLE.findall(log)) | set(UNFIXABLE.findall(log)))


def excluded_next(status: int, log: str, excluded: Sequence[str], tries_left: int) -> Optional[List[str]]:
    """The sources to leave out of the next run; None when there is none to make (the run passed, named no new source
    it could not emit, or the tries are spent)."""
    more = [p for p in unemittable(log) if p not in excluded]
    return [*excluded, *more] if status != 0 and more and tries_left > 0 else None


def mutated(run: Callable[[Sequence[str]], int], read_log: Callable[[], str], module: str, concurrency: str,
            excluded: Sequence[str] = (), tries_left: int = MOST_TRIES - 1) -> Tuple[int, List[str]]:
    """Stryker over the module (`run` the sbt commands, `read_log` what they said), tried again without each source it
    could not emit (a failed initial test run made once more, its runners' output logged): the last run's status and
    the sources left out."""
    status = run(mutation_commands(module, concurrency, excluded))
    log = read_log()
    retry = excluded_next(status, log, excluded, tries_left)
    if retry is not None:
        return mutated(run, read_log, module, concurrency, retry, tries_left - 1)
    if status != 0 and INITIAL_RUN_FAILED in log:
        run(diagnosis_commands(module, concurrency, excluded))  # its log says which specs failed; the run still failed
    return status, list(excluded)


def mutation_counts(report: str) -> List[str]:
    """A stryker4s report.json (the mutation-testing-elements schema): its mutants counted by status, then the total."""
    files: Mapping[str, Mapping[str, List[Mapping[str, str]]]] = json.loads(report).get("files", {})
    counts = Counter(m.get("status", "?") for f in files.values() for m in f.get("mutants", []))
    return [f"{status}\t{counts[status]}" for status in sorted(counts)] + [f"total\t{sum(counts.values())}"]


# ── the workflow's plan ──────────────────────────────────────────────────────────────────────────────────────────
PLANNED = {"": ("coverage", "mutation"), "both": ("coverage", "mutation"), "coverage": ("coverage",),
           "mutation": ("mutation",)}


def plan(reports: str, modules: Sequence[str]) -> List[str]:
    """The plan job's output lines; ValueError on an unknown report or module."""
    unknown = [m for m in modules if m not in PRODUCTION_MODULES]
    if reports not in PLANNED or unknown:
        raise ValueError(f"unknown report {reports!r} or module(s) {' '.join(unknown)} "
                         f"(reports: coverage mutation both; modules: {' '.join(PRODUCTION_MODULES)})")
    chosen = [m for m in PRODUCTION_MODULES if not modules or m in modules]
    every = len(chosen) == len(PRODUCTION_MODULES)  # a gate judges a whole report: a narrowed one would read as files gone
    return [f"coverage={str('coverage' in PLANNED[reports]).lower()}",
            f"mutation={str('mutation' in PLANNED[reports]).lower()}",
            f"coverage-modules={','.join(chosen)}", f"mutation-modules={json.dumps(chosen)}",
            f"coverage-gate={str('coverage' in PLANNED[reports] and every).lower()}",
            f"mutation-gate={str('mutation' in PLANNED[reports] and every).lower()}"]


def planned(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(prog="code_reports.py plan")
    parser.add_argument("--reports", default="")
    parser.add_argument("--modules", default="")
    args = parser.parse_args(argv)
    try:
        print("\n".join(plan(args.reports.strip(), [m for m in args.modules.replace(" ", ",").split(",") if m])))
    except ValueError as e:
        print(f"code_reports.py plan: {e}", file=sys.stderr)
        return 2
    return 0


# ── running ──────────────────────────────────────────────────────────────────────────────────────────────────────────
def capped(env: Mapping[str, str], cores: int) -> Mapping[str, str]:
    """`env` with every JVM held to `cores` (0: unchanged): the flag appended to JAVA_TOOL_OPTIONS, which sbt's test
    forks and Stryker's runners inherit, and the test forks run one at a time, so the run's JVMs share the cores."""
    if cores <= 0:
        return env
    options = " ".join(o for o in (env.get("JAVA_TOOL_OPTIONS", ""), f"-XX:ActiveProcessorCount={cores}") if o)
    return {**env, "JAVA_TOOL_OPTIONS": options, "KINOWO_TEST_FORKS": "1"}


def run_then_clear(runner: Runner, sbt: Sequence[str], env: Mapping[str, str], log: str, commands: Sequence[str]) -> int:
    """`commands` in one sbt call, its output to `log`; then `session clear` in a call of its own, whatever the first
    answered (in a kept server a failed command leaves the sets behind). Neither publishes to the shared build cache."""
    unpublished = {**env, **UNPUBLISHED}
    status = runner.run(Command([*sbt, *commands], unpublished, log=log))
    runner.run(Command([*sbt, CLEAR], unpublished, log=log, append=True))
    return status


def parsed(report: str, argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog=f"{report}-report", description=(__doc__ or "").splitlines()[0])
    if report == "coverage":
        parser.add_argument("--modules", default=",".join(PRODUCTION_MODULES))
    else:
        parser.add_argument("module", choices=PRODUCTION_MODULES)
        parser.add_argument("--concurrency", type=int, default=2)
    parser.add_argument("--sbt", default="")
    parser.add_argument("--cores", type=int, default=0)
    parser.add_argument("--log", default=os.path.join(TOOLS, "target", f"{report}-report.log"))
    return parser.parse_args(argv)


def report_text(report: str, args: argparse.Namespace, run: Callable[[Sequence[str]], int], files: Files
                ) -> Tuple[int, List[str]]:
    """(status, the lines to print) of one report."""
    if report == "coverage":
        modules = [m for m in args.modules.split(",") if m]
        return (1, []) if run(coverage_commands(modules)) != 0 else (0, coverage_summary(files, modules))
    status, excluded = mutated(run, lambda: files.read_text_or(args.log, "", errors="replace"), args.module,
                               str(args.concurrency))
    found = newest_report(files, REPORTS)
    left_out = f"left out: {' '.join(excluded) or 'none'}"
    if status != 0 or found is None:
        return 1, [left_out]
    return 0, [f"report: {files.path(found)}", left_out, *mutation_counts(files.read_text(found))]


def main(argv: List[str], files: Files, runner: Runner, env: Mapping[str, str]) -> int:
    if argv[:1] == ["plan"]:
        return planned(argv[1:])
    report, args = argv[0], parsed(argv[0], argv[1:])
    sbt = [args.sbt] if args.sbt else [os.path.join(TOOLS, "scripts", "sbt-warm"), "--local"]
    jvm_env = capped(env, args.cores)
    started = machine.monotonic()
    status, lines = report_text(report, args, lambda commands: run_then_clear(runner, sbt, jvm_env, args.log, commands),
                                files)
    if status != 0:
        print("\n".join([*lines, f"{report}-report: sbt failed or wrote no report (log: {args.log})"]), file=sys.stderr)
        return status
    print("\n".join([*lines, f"wall time: {machine.monotonic() - started:.0f} s"]))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files(LocalDisk(), TOOLS), SubprocessRunner(), dict(machine.environment())))
