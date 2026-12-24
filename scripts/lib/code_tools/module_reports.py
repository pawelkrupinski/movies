"""THE WHOLE-MODULE COVERAGE AND MUTATION REPORTS (scripts/coverage_report.py, scripts/mutation_report.py; reports for the
shared ratchets library's coverage and mutation gates, never gates here): the sbt commands each runs, how it runs them,
and what the reports they leave say. Both write their tools' DEFAULT reports, where the library's gates read them:
scoverage's `<module>/target/scala-<version>/scoverage-report/scoverage.xml` (the aggregate the root's
`target/scala-<version>/scoverage-report/scoverage.xml`) and stryker4s's `target/stryker4s-report/<timestamp>/report.json`.

Instrumentation is never on in the normal build: the plugins (project/refactor-tools.sbt) instrument nothing until a
command's `set` asks, and `session clear` drops those settings again, so the checkout's kept sbt server (scripts/sbt-warm)
builds as before once the report is written."""
from __future__ import annotations

import json
import os
import xml.etree.ElementTree as ElementTree
from collections import Counter
from typing import Dict, List, Mapping, NamedTuple, Optional, Sequence

from seams.tool_files import Files
from tool_process import Command, Runner

# The modules holding production code with unit specs of their own (geodata has none; the kits, e2e, quality and
# repochecks hold no production code).
PRODUCTION_MODULES = ("base", "http", "common", "identity", "scrapers", "web", "worker")
# Generated sources (Twirl views, Play's routes, BuildInfo) live under a module's target/: never counted.
GENERATED = ".*/target/.*"
# Drops every `set` a report made, so the kept server builds uninstrumented again.
CLEAR = "session clear"
# An instrumented build is never put into scripts/sbt-warm's shared build cache, which other checkouts seed from.
UNPUBLISHED = {"KINOWO_SBT_CACHE_PUBLISH": "0"}


def coverage_commands(modules: Sequence[str]) -> List[str]:
    """Coverage on in `modules` only, their unit specs run, each module's report and the aggregate written."""
    sets = [c for m in modules for c in (f"set {m}/coverageEnabled := true",
                                         f'set {m}/coverageExcludedFiles := "{GENERATED}"')]
    tests = "all " + " ".join(f"{m}/Test/test" for m in modules)
    return sets + [tests] + [f"{m}/coverageReport" for m in modules] + ["coverageAggregate"]


class Coverage(NamedTuple):
    statements: int
    invoked: int

    @property
    def uncovered(self) -> int:
        return self.statements - self.invoked

    @property
    def percent(self) -> float:
        return 100.0 * self.invoked / self.statements if self.statements else 100.0


def coverage_of(xml: str) -> Coverage:
    """A scoverage.xml's totals (its root element's statement-count and statements-invoked)."""
    root = ElementTree.fromstring(xml)
    return Coverage(int(root.get("statement-count", "0")), int(root.get("statements-invoked", "0")))


def coverage_line(name: str, coverage: Coverage) -> str:
    return f"{name}\t{coverage.statements}\t{coverage.invoked}\t{coverage.uncovered}\t{coverage.percent:.2f}"


def mutation_counts(report: str) -> Dict[str, int]:
    """A stryker4s report.json (the mutation-testing-elements schema): its mutants counted by status."""
    files: Mapping[str, Mapping[str, List[Mapping[str, str]]]] = json.loads(report).get("files", {})
    return dict(Counter(m.get("status", "?") for f in files.values() for m in f.get("mutants", [])))


def newest_report(files: Files, directory: str, name: str) -> Optional[str]:
    """The last (by path: stryker4s names its directories by time) `name` under `directory`; None when none is."""
    found = files.under(directory) if files.is_dir(directory) else []
    return next((p for p in reversed(found) if os.path.basename(p) == name), None)


def run_then_clear(runner: Runner, sbt: Sequence[str], env: Mapping[str, str], log: str, commands: Sequence[str]) -> int:
    """`commands` in one sbt call, its output to `log`; then `session clear` in a call of its own, whatever the first
    answered (in a kept server a failed command leaves the sets behind). The first call's status. Neither publishes its
    build to the shared build cache."""
    unpublished = {**env, **UNPUBLISHED}
    status = runner.run(Command([*sbt, *commands], unpublished, log=log))
    runner.run(Command([*sbt, CLEAR], unpublished, log=log, append=True))
    return status
