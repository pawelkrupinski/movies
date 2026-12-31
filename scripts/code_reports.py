#!/usr/bin/env python3
# Purpose: Whole-module coverage (scoverage) and mutation (Stryker4s) reports of the production modules, which the library's report gates judge
"""Whole-module coverage (scoverage) and mutation (Stryker4s) reports of the production modules, which the library's report gates judge
THE WHOLE-MODULE CODE REPORTS, for the shared ratchets library's coverage gate (uncovered statements per file) and
mutation gate (surviving mutants per file) to read; this tool writes them, the weekly workflow runs the gates over
them. Each writes its tool's DEFAULT report, where the gates read it without setup:

  scripts/coverage-report [--modules base,http,...] [--no-integration] [--sbt PROGRAM] [--cores N] [--log FILE]
      coverage turned on in the modules asked (`set <module>/coverageEnabled`, the Scala 3 compiler's own instrumentation;
      generated sources -- Twirl views, routes, BuildInfo, all under target/ -- left out), their unit specs and the integration
      suites of web and worker (`<module>/IntegrationTest/test`, what `itAll` runs; they need MONGODB_URI / MONGODB_DB
      on a replica set, scripts/ci/start-mongo-replset.sh; --no-integration skips them) run, then
      scoverage's reports: `<module>/target/scala-<version>/scoverage-report/scoverage.xml` and the aggregate's
      `target/scala-<version>/scoverage-report/scoverage.xml`. Prints a line a module and one for the aggregate (`all`):
      name, statements, invoked, uncovered, percent (tab-separated, under a header). A failing spec fails the run.

  scripts/mutation-report <module> [--shard I/N] [--previous-report DIR] [--level operator|method] [--concurrency N]
                          [--compile fresh|kept] [--sbt PROGRAM] [--cores N] [--log FILE]
      Stryker4s over every source of `<module>/src/main/scala` and all the module's unit specs (scripts/mutation-check's
      settings, widened to the whole module: the base directory the repository root, -Werror, -source:future and -Yexplicit-nulls dropped
      from the mutated compile only), its report at `target/stryker4s-report/<timestamp>/report.json`. Prints the report's path and its
      mutants by status. --shard I/N: only the I-th of N groups of the module's sources, pinned by test/resources/mutation-shards.tsv (SHARDED_MODULES: the
      identity module outgrew one 6 h job), every spec still run but MUTATION_EXCLUDED_SPECS' (identity's three
      whole-resolve harnesses, paid once a mutant); the shards' reports name disjoint files, which the surviving-mutants gate
      merges. --previous-report: the newest report.json under DIR, an earlier run's of the same row, handed to the fork
      (`strykerPreviousReport`: each mutant's covering test files run its earlier killer first; upstream has no such
      setting, so only the workflow passes it; none found sets nothing). --level method: the fork's method level (extreme
      mutation: one mutant a method, its body replaced by a default of its result type), a cheap first pass, NOT the
      operator run: no previous report, its report moved to `target/method-level-report/<timestamp>/report.json`, where the
      surviving-mutants gate never reads, and its summary's first line says so. Beside it `worklist.tsv` (METHOD_WORKLIST): `file<TAB>line<TAB>status<TAB>method` of each method
      whose replacement Survived or had NoCoverage. The scheduled run does this pass first, then the operator run. --concurrency: test runners (default 2).
      --compile kept: the mutated compile in a place of its own, incremental across runs (CompileMode); fresh, the default,
      recompiles the module and its tests. --coverage-analysis perTest / --mutant-order longest-first: the fork's
      settings of those names (mutation_tuning), off by default. The
      weekly workflow runs it under the stryker4s fork
      (.github/stryker4s-fork/: sbt-stryker4s from GitHub Packages, its one version there), which mutates every source
      upstream 1.1.2 could not (a switch past the JVM's method size, a mutated compile's warnings, inline defs) and names
      the specs a failed initial test run failed, so every source is mutated, none left out; this checkout's own build
      keeps upstream (project/stryker4s.sbt). Run locally (no --sbt) it lays the same fork in for the run and puts the
      build's files back after (mutation_check.fork_laid); it needs STRYKER4S_PACKAGES_TOKEN, else exit 2:
      `secrets run movies STRYKER4S_PACKAGES_TOKEN -- scripts/mutation-report <module>`.

  scripts/code_reports.py plan [--reports coverage|mutation|both] [--modules a,b,...] [--level operator|method]
                               [--repository O/R --run ID]
      the workflow's plan job: `coverage=true|false`, `mutation=true|false`, `coverage-modules=<a,b>`,
      `mutation-rows=<json list of {module, shard, name, previous}>` (a row a module, a SHARDED_MODULES module a row a
      shard; `previous` the newest other run of the repository still keeping the row's `mutation-report-<name>` artifact,
      empty for none or when gh cannot say), and `coverage-gate` / `mutation-gate` (true when that report runs over EVERY module:
      only a whole report is judged by the library's uncovered and surviving-mutants gates), `mutation-level`
      (--level, operator when empty; method: a mutation report alone, no previous report, never gated) for $GITHUB_OUTPUT. Empty
      flags (a scheduled run's) are both reports, every module. A module may be named by one of its rows
      (`identity-2of12`): that row alone.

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
import shlex
import sys
import xml.etree.ElementTree as ElementTree
from contextlib import nullcontext
from collections import Counter
from typing import Any, Callable, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from mutation_check import fork_laid, fork_token_absent, newest_report, settings  # noqa: E402
from mutation_tuning import (  # noqa: E402
    Tuning, compile_flag, fresh_static_copy, mutated_copy_settings, tuning_of, tuning_settings)
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_process import Command, Runner, SubprocessRunner  # noqa: E402
from vcs.tool_github import GitHub  # noqa: E402

TOOLS = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# The modules holding production code with unit specs of their own (geodata has none; the kits, e2e, quality and
# repochecks hold no production code).
PRODUCTION_MODULES = ("base", "http", "common", "identity", "scrapers", "web", "worker")
# The modules with an `it` config (build.sbt `.configs(IntegrationTest)`): their integration suites run as `itAll` does, so
# the statements they alone reach count (scoverage writes each statement into its owning module's data whichever project's
# tests ran it, so unit and integration measurements merge in one `coverageReport`). They need Mongo (MONGODB_URI), as CI's
# `integration-test` rows do.
INTEGRATION_MODULES = ("common", "identity", "web", "worker")
# The modules whose mutation run is cut into this many jobs, each mutating its size-balanced share of the sources: identity's
# one job hit the 6 h limit (Code reports #13, 51959643455) and a killed job writes no report at all; its six shards did too
# (run 52017996763: 1of6 and 2of6 cut at 6 h, so the module is 36 h or more of one runner). Twelve, with the harnesses below
# left out (1.6x fewer seconds a mutant), puts a shard at 36 h x 6/12 / 1.6 = 113 min or more: probe: a code-reports
# dispatch of identity alone, base: not yet measured. The rows run one at a time, so a shard more costs only its setup.
# common, scrapers, web and worker too (2026-12-31, Code reports 52637982434): common's one row took 323 of its 360 minutes
# (both passes, 8869 operator mutants, 46% of the runner time in 41 Timeouts), and web and worker (18 and 45 thousand lines
# against common's 36) never finished a row in any run; scrapers' one row took 98-193 min of the operator pass alone before
# the method pass. Each shard is sized to about 2 h at common's rate, a third of the 360-minute ceiling.
SHARDED_MODULES = {"common": 3, "identity": 12, "scrapers": 2, "web": 2, "worker": 4}
# WHICH SHARD HOLDS WHICH SOURCE is pinned here (module, shard, path), generated once from the size balancing of 2026-12-28: size
# balancing alone moved 21 of 24 files of identity's shard 2 between two weeks, so no shard's numbers compared across runs. A
# source not listed (new) joins the lightest shard, a deleted one drops out; CodeReportsTest holds every source in exactly one.
SHARD_FILE = os.path.join("test", "resources", "mutation-shards.tsv")
# THE SPECS A MUTATION RUN LEAVES OUT (2026-12-27; Stryker's testFilter, `!<suite>`): Stryker4s runs, for each mutant, every
# test covering its line, so a slow harness that covers the whole resolver is paid once a mutant. identity's three
# equivalence and budget harnesses replay whole resolves (Main run 52091751868, a `test` row: 243, 107 and 98 s, its three
# slowest suites) and cover every resolver mutant. probe: Stryker over AcceptanceRule.scala alone, unit specs, concurrency 2,
# 4 cores (scripts/gov-run, the laptop at load ~15-30), base: 2026-12-27 at 3b196ce94c, 345 s for its 12 mutants, initial
# run 135 s; after: 214 s, initial run 73 s (each mutant's timeout 4m36 -> 2m31), every mutant's status the same (8 killed,
# none by these three; 4 survived). The module's behaviour specs, which kill, still run. Coverage keeps them: one run.
MUTATION_EXCLUDED_SPECS = {"identity": ("services.identity.agreement.IncrementalWholeEquivalenceSpec",
                                        "services.identity.agreement.LateInputEquivalenceSpec",
                                        "services.identity.agreement.RoundAllocationBudgetsSpec")}
GENERATED = ".*/target/.*"
LIVE_SITES_TAG = "integration.LiveSites"  # build.sbt's LiveSitesTag: a canary of a third-party site, never run in a report
CLEAR = "session clear"
UNPUBLISHED = {"KINOWO_SBT_CACHE_PUBLISH": "0"}
HEADER = "module\tstatements\tinvoked\tuncovered\tpercent"
REPORTS = os.path.join("target", "stryker4s-report")
# THE METHOD LEVEL (the fork's `strykerMutationLevel`, since 1.1.2-bitcashier.10): one mutant a method, its body replaced by a
# default of its result type -- a cheap first pass for pseudo-tested methods, NOT the operator run. Its report moves out of
# REPORTS (ratchets.tsv `mutants-reports` reads target/stryker4s-report/*/report.json) to here, so no gate ever reads it.
LEVELS = ("operator", "method")
METHOD_REPORTS = os.path.join("target", "method-level-report")
METHOD_WORKLIST = os.path.join(METHOD_REPORTS, "worklist.tsv")
SURVIVING = ("Survived", "NoCoverage")
METHOD_LEVEL_NOTE = ("level: method -- extreme mutation, one mutant a method body: NOT the operator run, never read by the "
                     "surviving-mutants gate")


# ── coverage ─────────────────────────────────────────────────────────────────────────────────────────────────────────
def coverage_commands(modules: Sequence[str], integration: bool = True) -> List[str]:
    """Coverage on in `modules` only, their unit specs and (`integration`) the integration suites of those that have
    them run, each module's report and the aggregate written."""
    sets = [c for m in modules for c in (f"set {m}/coverageEnabled := true",
                                         f'set {m}/coverageExcludedFiles := "{GENERATED}"')]
    tests = "all " + " ".join(f"{m}/Test/test" for m in modules)
    its = [m for m in modules if integration and m in INTEGRATION_MODULES]
    integration_tests = ["all " + " ".join(f"{m}/IntegrationTest/test" for m in its)] if its else []
    return sets + [tests] + integration_tests + [f"{m}/coverageReport" for m in modules] + ["coverageAggregate"]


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
def integration_widening(module: str) -> List[str]:
    """Session settings widening the module's Test run to its integration suites too (the stryker4s fork's runners take the
    mutated module's Test fullClasspath, testGrouping, envVars and testOptions), so what only they reach is not NoCoverage.
    `it` is a config of the same project that extends Test, so its envVars and testOptions delegate to Test's: reading
    them back into Test is a cycle, and the two additions are written out (the live-sites tag the `it` config always
    excludes, build.sbt; a database prefix a runner JVM). Its classpath is read without its unmanagedClasspath (which holds
    Test's own fullClasspath, another cycle; the rest of it is build.sbt's integrationOnlyClasspath, read here) and without
    its exportedProducts, which waits on the it compile, which waits on Test's fullClasspath: a deadlock; the class directory
    is a setting, and testGrouping compiles it before any test runs."""
    test, it = f"{module} / Test", f"{module} / IntegrationTest"
    classpath = " ++ ".join([f"({it} / {k}).value" for k in ("managedClasspath", "internalDependencyClasspath")] +
                            [f"Seq(Attributed.blank(({it} / {k}).value))" for k in ("classDirectory", "resourceDirectory")] +
                            [f"({module} / integrationOnlyClasspath).value"])
    return [f"set {test} / fullClasspath := (({test} / fullClasspath).value ++ {classpath}).distinct",
            f"set {test} / testGrouping := ({test} / testGrouping).value ++ ({it} / testGrouping).value",
            f'set {test} / envVars += ("TEST_DATABASE_PER_JVM" -> "true")',
            f'set {test} / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-l", "{LIVE_SITES_TAG}")']


def shard_of(sources: Sequence[Tuple[str, int]], index: int, count: int, pinned: Mapping[str, int]) -> List[str]:
    """The `index`-th (1-based) of `count` groups of `sources` (path, size): a source PINNED (SHARD_FILE) to a shard of the
    count stays there, so a shard's members move only when its own files do; each unpinned one (new since the pinning) joins
    the lightest group by bytes, the largest first (ties by index, then path); a pinned path no longer a source is dropped."""
    groups: List[List[str]] = [[] for _ in range(count)]
    weights = [0] * count
    fresh: List[Tuple[str, int]] = []
    for path, size in sources:
        home = pinned.get(path, 0)
        if 1 <= home <= count:
            groups[home - 1].append(path)
            weights[home - 1] += size
        else:
            fresh.append((path, size))
    for path, size in sorted(fresh, key=lambda source: (-source[1], source[0])):
        lightest = weights.index(min(weights))
        groups[lightest].append(path)
        weights[lightest] += size
    return sorted(groups[index - 1])


def pinned_shards(text: str, module: str) -> Mapping[str, int]:
    """SHARD_FILE's rows (module, shard, path; `#` lines aside) of `module`: path -> shard."""
    rows = [line.split("\t") for line in text.splitlines() if line and not line.startswith("#")]
    return {path: int(shard) for m, shard, path in rows if m == module}


def parsed_shard(text: str) -> Tuple[int, int]:
    """`I/N` as (I, N); ValueError unless 1 <= I <= N."""
    index, _, count = text.partition("/")
    if not (index.isdigit() and count.isdigit() and 1 <= int(index) <= int(count)):
        raise ValueError(f"--shard wants I/N with 1 <= I <= N, not {text!r}")
    return int(index), int(count)


def mutation_commands(module: str, concurrency: str, sources: Sequence[str] = (), previous: Optional[str] = None,
                      level: str = "operator", tuning: Tuning = Tuning()) -> List[str]:
    """scripts/mutation-check's settings over every source of the module (`sources`: only these, a shard's), every one of its
    specs (and, for a module with an `it` config, its integration suites: they need Mongo, MONGODB_URI); `previous`, an
    earlier run's report.json, handed to the stryker4s fork, which runs a mutant's earlier killing test file first;
    `level` method, the fork's method level (its mutant ids are not the operator run's, so no previous report); `tuning`,
    the mutated compile's place and the specs run (only those named, the excluded ones still left out)."""
    excluded = [f"!{spec}" for spec in MUTATION_EXCLUDED_SPECS.get(module, ())]
    commands = settings(module, list(sources) or [f"{module}/src/main/scala/**/*.scala"], [*excluded, *tuning.tests],
                        concurrency)
    widening = integration_widening(module) if module in INTEGRATION_MODULES else []
    keep = mutated_copy_settings(module, tuning) + (
        [f'set {module}/strykerMutationLevel := "method"'] if level == "method" else
        [f'set {module}/strykerPreviousReport := file("{previous}")'] if previous else [])
    return commands[:-1] + keep + tuning_settings(module, tuning) + widening + commands[-1:]


def mutation_counts(report: str) -> List[str]:
    """A stryker4s report.json (the mutation-testing-elements schema): its mutants counted by status, then the total."""
    files: Mapping[str, Mapping[str, List[Mapping[str, str]]]] = json.loads(report).get("files", {})
    counts = Counter(m.get("status", "?") for f in files.values() for m in f.get("mutants", []))
    return [f"{status}\t{counts[status]}" for status in sorted(counts)] + [f"total\t{sum(counts.values())}"]


# ── the workflow's plan ──────────────────────────────────────────────────────────────────────────────────────────
PLANNED = {"": ("coverage", "mutation"), "both": ("coverage", "mutation"), "coverage": ("coverage",),
           "mutation": ("mutation",)}


def mutation_rows(modules: Sequence[str]) -> List[Mapping[str, str]]:
    """The mutation job's matrix rows: a row a module, a SHARDED_MODULES module a row a shard (`shard` is `I/N`, empty for
    a whole module; `name` names the job and its artifact; `previous`, the run keeping its last report, empty: the plan's)."""
    rows: List[Mapping[str, str]] = []
    for module in modules:
        count = SHARDED_MODULES.get(module, 0)
        rows += ([{"module": module, "shard": f"{i}/{count}", "name": f"{module}-{i}of{count}"} for i in range(1, count + 1)]
                 if count else [{"module": module, "shard": "", "name": module}])
    return [{**row, "previous": ""} for row in rows]


def chosen_rows(modules: Sequence[str]) -> List[Mapping[str, str]]:
    """The rows `modules` names: every row of a module named, and a row named by its own name (`identity-2of12`)."""
    return [row for row in mutation_rows(PRODUCTION_MODULES)
            if not modules or row["module"] in modules or row["name"] in modules]


def refuse_unknown(reports: str, modules: Sequence[str]) -> None:
    """ValueError on an unknown report, or a name that is neither a module nor one of its rows."""
    names = set(PRODUCTION_MODULES) | {row["name"] for row in mutation_rows(PRODUCTION_MODULES)}
    unknown = [m for m in modules if m not in names]
    if reports not in PLANNED or unknown:
        raise ValueError(f"unknown report {reports!r} or module(s) {' '.join(unknown)} "
                         f"(reports: coverage mutation both; modules: {' '.join(PRODUCTION_MODULES)}, or a row: "
                         f"identity-1of{SHARDED_MODULES['identity']})")


def refuse_level(reports: str, level: str) -> None:
    """ValueError on an unknown level, or the method level asked with a coverage report: it is a mutation report alone."""
    if level not in LEVELS or (level == "method" and reports not in ("", "mutation")):
        raise ValueError(f"unknown level {level!r} or the method level asked with {reports!r} (levels: {' '.join(LEVELS)}; "
                         f"the method level is a mutation report alone)")


def plan(reports: str, modules: Sequence[str], previous: Optional[Mapping[str, str]] = None, level: str = "operator"
         ) -> List[str]:
    """The plan job's output lines; ValueError on an unknown report, module, row or level. The method level is a mutation
    report alone (empty reports: mutation), never gated and handed no previous report."""
    refuse_unknown(reports, modules)
    refuse_level(reports, level)
    method = level == "method"
    rows = planned_rows(modules, {} if method else previous or {})
    chosen = [m for m in PRODUCTION_MODULES if m in {row["module"] for row in rows}]
    # a gate judges a whole report: a narrowed one (a module, or a row of one, left out) would read as files gone; the
    # method level is never judged
    every = len(rows) == len(mutation_rows(PRODUCTION_MODULES)) and not method
    coverage, mutation = "coverage" in PLANNED[reports] and not method, "mutation" in PLANNED[reports]
    return [f"coverage={str(coverage).lower()}", f"mutation={str(mutation).lower()}",
            f"coverage-modules={','.join(chosen)}", f"mutation-rows={json.dumps(rows)}", f"mutation-level={level}",
            f"coverage-gate={str(coverage and every).lower()}", f"mutation-gate={str(mutation and every).lower()}"]


def planned_rows(modules: Sequence[str], previous: Mapping[str, str]) -> List[Mapping[str, str]]:
    """The rows `modules` names, each with its run keeping its previous report (empty for none)."""
    return [{**row, "previous": previous.get(row["name"], "")} for row in chosen_rows(modules)]


def newest_other_run(listed: object, run: str) -> str:
    """The run of the newest unexpired artifact in an artifacts listing (the REST API's `{"artifacts": [...]}`) that is
    not `run`'s own (a re-run's earlier attempt); empty for none or an answer of another shape."""
    artifacts = listed.get("artifacts", []) if isinstance(listed, dict) else []
    kept = [(str(a.get("created_at", "")), str(a.get("workflow_run", {}).get("id", ""))) for a in artifacts
            if isinstance(a, dict) and not a.get("expired", True)]
    return max(((at, kept_run) for at, kept_run in kept if kept_run and kept_run != run), default=("", ""))[1]


def previous_runs(gh: GitHub, repository: str, run: str, names: Sequence[str]) -> Mapping[str, str]:
    """Each row name's run keeping its last `mutation-report-<name>` artifact. One listing a row: the artifacts API filters
    by an exact name only, and the repository keeps ~25 000 artifacts, so no single listing holds them (26 rows at most)."""
    return {name: newest_other_run(gh.json(["api", f"repos/{repository}/actions/artifacts?name=mutation-report-{name}"
                                                   f"&per_page=20"], 30, quiet=True), run) for name in names}


def planned(argv: List[str], gh: GitHub) -> int:
    parser = argparse.ArgumentParser(prog="code_reports.py plan")
    parser.add_argument("--reports", default="")
    parser.add_argument("--modules", default="")
    parser.add_argument("--repository", default="", help="O/R: look up each row's previous report there")
    parser.add_argument("--run", default="", help="this run's id, whose own artifacts are no previous report")
    parser.add_argument("--level", default="", help="operator (empty: the weekly gate's) or method (a first pass, ungated)")
    args = parser.parse_args(argv)
    modules = [m for m in args.modules.replace(" ", ",").split(",") if m]
    level = args.level.strip() or "operator"
    try:
        reports = args.reports.strip()
        looked_up = args.repository and level == "operator" and "mutation" in PLANNED.get(reports, ())
        names = [row["name"] for row in chosen_rows(modules)] if looked_up else []
        print("\n".join(plan(reports, modules, previous_runs(gh, args.repository, args.run, names), level)))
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


def sbt_flags(parser: argparse.ArgumentParser, log: str) -> None:
    """The flags of every run of sbt here (scripts/mutation-changed's too): the sbt, its JVMs' cores, its log."""
    parser.add_argument("--sbt", default="")
    parser.add_argument("--cores", type=int, default=0)
    parser.add_argument("--log", default=log)


def sbt_program(sbt: str) -> List[str]:
    """The sbt to run: `sbt` when given (a command line: `scripts/ci/stamp-lines.sh sbt` stamps the log), else this checkout's kept server."""
    return shlex.split(sbt) if sbt else [os.path.join(TOOLS, "scripts", "sbt-warm"), "--local"]


def parsed(report: str, argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(prog=f"{report}-report", description=(__doc__ or "").splitlines()[0])
    if report == "coverage":
        parser.add_argument("--modules", default=",".join(PRODUCTION_MODULES))
        parser.add_argument("--no-integration", action="store_true", help="unit specs only (no Mongo needed)")
    else:
        parser.add_argument("module", choices=PRODUCTION_MODULES)
        parser.add_argument("--concurrency", type=int, default=2)
        compile_flag(parser)
        parser.add_argument("--shard", default="", help="I/N: the I-th of N groups of the module's sources")
        parser.add_argument("--previous-report", default="", help="DIR holding an earlier run's report.json (the fork's)")
        parser.add_argument("--level", choices=LEVELS, default="operator",
                            help="the fork's mutation level: operator (the gate's) or method (a first pass, its report "
                                 f"moved to {METHOD_REPORTS}, never gated; no previous report)")
    sbt_flags(parser, os.path.join(TOOLS, "target", f"{report}-report.log"))
    args = parser.parse_args(argv)
    if getattr(args, "shard", ""):
        try:
            parsed_shard(args.shard)
        except ValueError as e:
            parser.error(str(e))
    return args


def shard_sources(files: Files, module: str, shard: str) -> List[str]:
    """The repository-relative sources of `module`'s shard `I/N`; none for no shard (the whole module)."""
    if not shard:
        return []
    index, count = parsed_shard(shard)
    root = files.path("")
    found = [p for p in files.under(f"{module}/src/main/scala") if p.endswith(".scala")]
    pinned = pinned_shards(files.read_text(SHARD_FILE), module) if files.is_file(SHARD_FILE) else {}
    return shard_of([(os.path.relpath(p, root), files.size(p)) for p in found], index, count, pinned)


def report_text(report: str, args: argparse.Namespace, run: Callable[[Sequence[str]], int], files: Files
                ) -> Tuple[int, List[str]]:
    """(status, the lines to print) of one report."""
    if report == "coverage":
        modules = [m for m in args.modules.split(",") if m]
        return (1, []) if run(coverage_commands(modules, not args.no_integration)) != 0 else (0, coverage_summary(files, modules))
    return mutation_text(args, run, files)


def mutation_text(args: argparse.Namespace, run: Callable[[Sequence[str]], int], files: Files) -> Tuple[int, List[str]]:
    """(status, the lines to print) of one mutation report; the method level's moved off the gate's reports first."""
    method = args.level == "method"
    previous = newest_report(files, args.previous_report) if args.previous_report and not method else None
    tuning = tuning_of(args)
    fresh_static_copy(files, tuning)
    status = run(mutation_commands(args.module, str(args.concurrency), shard_sources(files, args.module, args.shard),
                                   files.path(previous) if previous else None, args.level, tuning))
    found = newest_report(files, REPORTS)
    if status != 0 or found is None:
        return 1, []
    if not method:
        return 0, [f"report: {files.path(found)}", *mutation_counts(files.read_text(found))]
    report = moved_off_the_gate(files, found)
    worklist = method_worklist(files.read_text(report))
    files.write_text(METHOD_WORKLIST, "".join(f"{line}\n" for line in worklist))
    return 0, [METHOD_LEVEL_NOTE, f"report: {files.path(report)}", *mutation_counts(files.read_text(report)),
               f"worklist: {files.path(METHOD_WORKLIST)} ({len(worklist)} methods)"]


def method_worklist(report: str) -> List[str]:
    """THE WORKLIST of a method-level report.json: a line `file<TAB>line<TAB>status<TAB>method` for each method body whose
    replacement Survived or had NoCoverage -- a method no test pins -- by file, then line. `method` is the report's own
    description of the mutant (the fork's: what was replaced), else its mutator and replacement."""
    files: Mapping[str, Mapping[str, List[Mapping[str, Any]]]] = json.loads(report).get("files", {})
    rows = sorted((path, int(m.get("location", {}).get("start", {}).get("line", 0)), str(m.get("status")),
                   str(m.get("description") or f"{m.get('mutatorName', '')} -> {m.get('replacement', '')}"))
                  for path, entry in files.items() for m in entry.get("mutants", []) if m.get("status") in SURVIVING)
    return [f"{path}\t{line}\t{status}\t{method}" for path, line, status, method in rows]


def moved_off_the_gate(files: Files, found: str) -> str:
    """The method level's report.json moved, with its timestamp directory, from REPORTS to METHOD_REPORTS: its new path."""
    moved = os.path.join(METHOD_REPORTS, os.path.basename(os.path.dirname(found)))
    files.make_directories(METHOD_REPORTS)
    files.move(os.path.dirname(found), moved)
    return os.path.join(moved, "report.json")


def main(argv: List[str], files: Files, runner: Runner, env: Mapping[str, str]) -> int:
    if argv[:1] == ["plan"]:
        return planned(argv[1:], GitHub(runner, env, files))
    report, args = argv[0], parsed(argv[0], argv[1:])
    local_fork = report == "mutation" and not args.sbt  # CI passes --sbt and has laid the fork in itself
    absent = fork_token_absent(env) if local_fork else ""
    if absent:
        print(f"mutation-report: {absent}", file=sys.stderr)
        return 2
    sbt = sbt_program(args.sbt)
    jvm_env = capped(env, args.cores)
    started = machine.monotonic()
    with fork_laid(files, files.path(""), files.path("")) if local_fork else nullcontext():
        status, lines = report_text(report, args, lambda commands: run_then_clear(runner, sbt, jvm_env, args.log, commands),
                                    files)
    if status != 0:
        print("\n".join([*lines, f"{report}-report: sbt failed or wrote no report (log: {args.log})"]), file=sys.stderr)
        return status
    print("\n".join([*lines, f"wall time: {machine.monotonic() - started:.0f} s"]))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files(LocalDisk(), TOOLS), SubprocessRunner(), dict(machine.environment())))
