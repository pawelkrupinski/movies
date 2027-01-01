#!/usr/bin/env python3
"""Mutation testing of the methods a change touches (Stryker4s; a report, never a gate)
MUTATION TESTING OF THE METHODS A CHANGE TOUCHES (Stryker4s; a report, never a gate): whether the specs that reach
the touched production methods would catch a change of behaviour in them. Run it on the range a refactor is about to
rewrite, BEFORE the refactor: every surviving mutant is a behaviour the pinning tests do not pin (2026-11-20: a
"behaviour-preserving" scraper lane widened two venues' genre parsing and every test stayed green).

  scripts/mutation-check <base>..<head> [--out DIR] [--max-specs N] [--concurrency N]

Over a throwaway worktree at <head> (scripts/lib/code_tools/touched_tree.py; the caller's checkout and its build are never
touched): the touched methods (a hunk's line inside a `def`: scripts/touched_methods.py over ratchets.quality.MethodSpans) and
the specs that reach them (`touchedSpecs`: a spec of the method's source, or of a production caller using its name);
then, a module at a time, Stryker4s mutates ONLY the sources holding a touched method (`strykerMutate`) and runs ONLY
that module's reaching specs (`strykerTestFilter`; Stryker's own coverage pass then runs, per mutant, only the specs
that executed it). The report counts each touched method's mutants -- killed, survived, not covered -- and names every
survivor (line, mutator, replacement); mutants of the same files outside the touched methods are counted apart, not
reported. A spec of ANOTHER module (a worker spec over a common class) cannot kill a mutant: Stryker runs a module's
own specs. The mutated compile drops -Werror (a mutant may warn) and -source:future (scalameta prints a mutated `if` in the
old syntax it refuses) and -Yexplicit-nulls (a mutated null check loses its flow typing) and never reaches the normal build. Stryker's base
directory is the repository root, which its test JVMs run in: specs read `test/resources/...` by a root-relative path
(project/ForkedTests.scala).

  --out DIR         keep touched.tsv, specs.txt, the sbt logs, every Stryker report.json and report.md in DIR
                    (default: a temporary directory, removed)
  --max-specs N     refuse a module whose reaching specs number more than N (default 60): scope the range tighter, or
                    raise it knowingly -- each spec runs once whole, then per mutant it covers
  --concurrency N   Stryker's test runners (forked JVMs; default 2)

Exit 0 with the report (also when nothing is touched); 1 when a step failed; 2 a usage error or no STRYKER4S_PACKAGES_TOKEN (the
run uses the stryker4s fork CI uses, .github/stryker4s-fork/; run it as `secrets run movies STRYKER4S_PACKAGES_TOKEN -- scripts/mutation-check ...`). Each module's run holds
one governor ticket (scripts/gov-run --job mutation-check).
"""
from __future__ import annotations

import os
import re
import sys
from typing import Iterable, Mapping, List, NamedTuple, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from cli import tool_cli  # noqa: E402
from code_tools import touched_tree  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from code_tools.touched_tree import CommandLine, Failed, TouchedTree, quoted  # noqa: E402

TOOL = "mutation-check"

# THE STRYKER4S FORK the mutation runs use, laid over a build from ONE place, .github/stryker4s-fork/: CI copies those two files into
# the build (code-reports.yml, mutation-changed.yml); the local runners (scripts/mutation-report without --sbt, this tool) lay in the same
# two, so the fork's version and resolver are written once (stryker_fork_test.py holds it). No token: exit 2, never upstream.
FORK_DIR = os.path.join(".github", "stryker4s-fork")
# (file of FORK_DIR, where CI and the local runners lay it in the build)
LAID = (("plugins.sbt", os.path.join("project", "stryker4s.sbt")), ("resolvers.sbt", "stryker4s-fork.sbt"))
TOKEN = "STRYKER4S_PACKAGES_TOKEN"
FORK_VERSION = re.compile(r'"sbt-stryker4s"\s*%\s*"([^"]+)"')


def fork_token_absent(env: Mapping[str, str]) -> str:
    """Why the fork cannot be resolved, "" when its token is in `env`. Never a fallback to upstream: its settings differ."""
    if env.get(TOKEN):
        return ""
    return (f"{TOKEN} is not set: the local mutation run uses the stryker4s fork from GitHub Packages, as CI does "
            f"(.github/stryker4s-fork/). Run it as: secrets run movies {TOKEN} -- <the same command>")


def fork_version(files: Files, tools: str) -> str:
    found = FORK_VERSION.search(files.read_text(os.path.join(tools, FORK_DIR, LAID[0][0])))
    return found.group(1) if found else ""


class fork_laid:
    """The fork's two files copied over `root`'s build for a with-block; on leaving, each target is what it was (a tracked file restored, a new one removed)."""

    def __init__(self, files: Files, tools: str, root: str) -> None:
        self.files, self.tools, self.root = files, tools, root
        self.before: List[Tuple[str, Optional[str]]] = []

    def __enter__(self) -> None:
        for source, target in LAID:
            path = os.path.join(self.root, target)
            self.before.append((path, self.files.read_text(path) if self.files.exists(path) else None))
            self.files.copy_file(os.path.join(self.tools, FORK_DIR, source), path)

    def __exit__(self, *_: object) -> None:
        for path, text in self.before:
            if text is None:
                self.files.remove(path)
            else:
                self.files.write_text(path, text)


def measure(tree: TouchedTree, line: CommandLine) -> int:
    if not tree.methods():
        print(f"{TOOL}: the range touches no production method")
        return 0
    tree.specs()
    reports: List[str] = []
    notes: List[str] = []
    with fork_laid(tree.files, tree.tools, tree.tree):  # the fork CI runs, not the worktree's upstream plugin
        for module in tree.modules():
            report = mutated(tree, line, module, notes)
            if report is not None:
                reports += ["--report", report]
    text = ""
    if reports:
        text = tree.touched_methods("the mutation report failed", "mutation", "--touched", tree.at("touched.tsv"),
                                    "--root", tree.tree, *reports)
    return tree.finish(text, notes)


def mutated(tree: TouchedTree, line: CommandLine, module: str, notes: List[str]) -> Optional[str]:
    """Stryker over `module`'s touched sources and reaching specs: its kept report.json; None (a note said why) when
    no spec of the module reaches them."""
    plan = mutation_plan(module, tree.touched_rows(), tree.reaching_specs(), int(line.flags["--max-specs"]),
                         tree.at("specs.txt"))
    if plan.note:
        notes.append(plan.note)
        return None
    files, specs = plan.files, plan.specs
    print(f"{TOOL}: {module} -- {len(files)} source(s) mutated, {len(specs)} spec(s) run", flush=True)
    log = tree.at(f"stryker-{module}.log")
    reports = os.path.join(tree.tree, "target", "stryker4s-report")
    tree.files.remove_tree(reports)
    rc = tree.governed(TOOL, 4, 6, log, settings(module, files, specs, line.flags["--concurrency"]))
    report = newest_report(tree.files, reports)
    if rc != 0 or report is None:
        tree.fail_with_log(log, 30, f"{module}: Stryker failed (exit {rc}; log: {log})")
    kept = tree.at(f"report-{module}.json")
    tree.files.copy_file(report, kept)
    return kept


class MutationPlan(NamedTuple):
    files: List[str]
    specs: List[str]
    note: str  # why nothing is mutated ("" when something is)


def mutation_plan(module: str, touched: Iterable[Sequence[str]], reaching: Iterable[Tuple[str, str]], most: int,
                  spec_list: str) -> MutationPlan:
    """`module`'s touched sources and the specs reaching them; a note when none does. Failed when more than `most`
    do (`spec_list` is where they are listed)."""
    files = sorted({row[0] for row in touched if row[0].startswith(f"{module}/")})
    specs = [spec for m, spec in reaching if m == module]
    if not specs:
        return MutationPlan(files, specs, f"{module}: no spec of {module} reaches the touched methods -- none can kill a "
                                          "mutant there; write the pinning tests first")
    if len(specs) > most:
        raise Failed(f"{module}: {len(specs)} specs reach the touched methods, over --max-specs {most} "
                     f"(list: {spec_list})")
    return MutationPlan(files, specs, "")


# Log calls BELOW ERROR are reported Ignored by mutation (the owner, 2026-12-28 "1b": logs below ERROR are untested; ERROR and alert
# texts stay mutated and asserted). The fork matches a call by METHOD NAME alone, so no production method of ours is named so (a test
# holds it). ONE source for CI and local runs: `settings` sets it on every run; the list REPLACES the fork's default (quote,
# run, query, querySchema: Quill's macros, which movies does not use).
IGNORED_LOG_CALLS = ("trace", "debug", "info", "warn")


# tools.costs.MeasuresPerformance (testkit): the tag of a test case measuring allocation or CPU; MeasuresPerformanceTaggedSpec holds every such case to it
MEASURES_PERFORMANCE_TAG = "tools.costs.MeasuresPerformance"


def settings(module: str, files: Sequence[str], specs: Sequence[str], concurrency: str) -> List[str]:
    return [f"set ThisBuild / strykerMacroCalls := Seq({quoted(IGNORED_LOG_CALLS)})",
            f"set {module}/strykerBaseDir := (LocalRootProject / baseDirectory).value",
            f"set {module}/strykerMutate := Seq({quoted(files)})",
            f"set {module}/strykerTestFilter := Seq({quoted(specs)})",
            f'set {module}/strykerReporters := Seq("json", "console")',
            f"set {module}/strykerConcurrency := {concurrency}",
            f"set {module}/strykerOpenReport := false",
            f'set {module}/scalacOptions ~= (_.filterNot(_ == "-Werror"))',
            # Compile's own (build.sbt sourceFuture): it refuses the old `if (c) a else b` scalameta prints every mutated
            # `if` in (Code reports 52275865594); a filter of the unscoped key above never reaches a Compile-scoped `+=`
            f'set {module}/Compile/scalacOptions ~= (_.filterNot(_ == "-source:future"))',
            # And build.sbt's explicitNulls: a mutated null check (`if (true) .. else f(m)`) loses the flow typing the code after it
            # relies on, an error on a line no mutant owns, which the fork cannot roll back (Mutation of changed files #40)
            f'set {module}/Compile/scalacOptions ~= (_.filterNot(_ == "-Yexplicit-nulls"))',
            # A case that measures the JVM (allocation, CPU) is meaningless beside stryker's own instrumentation, and one that fails
            # in the initial test run aborts the module's job (Code reports 52976613528, ListingKeySpec): excluded from every run
            f'set {module}/Test/testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-l", "{MEASURES_PERFORMANCE_TAG}")',
            f"{module}/stryker"]


def newest_report(files: Files, reports: str) -> Optional[str]:
    """The last (by path) `report.json` under `reports`, None when there is none or no directory."""
    found = files.under(reports) if files.is_dir(reports) else []
    return next((p for p in reversed(found) if os.path.basename(p) == "report.json"), None)


def checked(line: CommandLine) -> CommandLine:
    if not (touched_tree.is_number(line.flags["--max-specs"]) and touched_tree.is_number(line.flags["--concurrency"])):
        raise tool_cli.UsageError("--max-specs and --concurrency want whole numbers")
    return line


def main(argv: List[str]) -> int:
    absent = fork_token_absent(machine.environment())
    if absent and not {"-h", "--help"} & set(argv):
        print(f"{TOOL}: {absent}", file=sys.stderr)
        return 2
    return touched_tree.main(TOOL, argv, __doc__ or "", {"--max-specs": "60", "--concurrency": "2"}, measure, machine.environment(),
                             check=checked)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
