#!/usr/bin/env python3
# Purpose: How a Stryker4s mutation run is made cheaper without changing what it judges (the mutated compile's place, the specs run)
"""How a Stryker4s mutation run is made cheaper without changing what it judges: the mutated compile's place and the specs
it runs, as session settings over the weekly run's (code_reports.mutation_commands) and the flag that picks the compile.
Each tuning is off by default and turned on only once a run with it agrees, mutant for mutant, with one without it on
the same commit (docs/design/mutation-speedup.md)."""
from __future__ import annotations

import argparse
import os
from enum import Enum
from typing import List, NamedTuple, Tuple

from seams.tool_files import Files


class CompileMode(Enum):
    """Where the mutated compile writes. FRESH (the default): the module's own target, whose classes and zinc analysis
    were made from the real sources under the build's own scalacOptions, so the mutated compile -- other source paths
    (Stryker's copy), other options -- recompiles the whole module and its tests every run (run 52438186394: identity's
    295 main and 316 test sources, 108 s). KEPT: the fork's static copy (`strykerStaticTmpDir`, STATIC_TMP: the same
    source paths every run) and a crossTarget of its own (STRYKER_COMPILE under the module's target), whose analysis is
    the last mutated compile's own, under the same options: kept between runs (the workflows cache it), zinc
    recompiles only the sources that differ from that compile."""
    FRESH = "fresh"
    KEPT = "kept"


# The fork's static copy of the sources (MutantRunner: `target/stryker4s-tmpDir` under the base directory, the repository
# root); it refuses to start when the directory exists, so a run removes it first (`fresh_static_copy`).
STATIC_TMP = os.path.join("target", "stryker4s-tmpDir")
# The mutated compile's own crossTarget under the module's target (CompileMode.KEPT): `<module>/target/stryker4s-compile`.
STRYKER_COMPILE = "stryker4s-compile"


class CoverageAnalysis(Enum):
    """The fork's `strykerCoverageAnalysis` (1.1.2-bitcashier.11; .12 runs each test alone to cover it): a mutant runs the whole spec files that covered it
    (PER_TEST_FILE, the default) or only the ScalaTest tests that did (PER_TEST)."""
    PER_TEST_FILE = "perTestFile"
    PER_TEST = "perTest"


class MutantOrder(Enum):
    """The fork's `strykerMutantOrder` (1.1.2-bitcashier.11): the mutants as found (SOURCE, the default) or the longest
    expected first (LONGEST_FIRST), so a long one does not start last."""
    SOURCE = "source"
    LONGEST_FIRST = "longest-first"


class TimeoutScope(Enum):
    """The fork's `strykerTimeoutScope` (1.1.2-bitcashier.8): every mutant gets the global timeout (GLOBAL, the default:
    timeout-factor x the initial run's net time + 5 s) or one of its own (PER_MUTANT: the factor x the initial-run time of
    the covering tests it runs + 5 s, never past the global one). PER_MUTANT sets the factor to PER_MUTANT_FACTOR."""
    GLOBAL = "global"
    PER_MUTANT = "per-mutant"


# The timeout factor of a per-mutant timeout: a Survived mutant's run took up to 2.46x its covering tests' initial-run
# time (FamilyClosure.scala:70, identity-2of12 run 52613703559's mutant-timings.tsv; Killed ones end at their first
# failure), so 2, the factor the global timeout uses, would turn it into a Timeout.
# probe: python3 over a run's target/stryker4s-report/mutant-timings.tsv, max elapsed_ms / expected_ms of Survived rows
# base: 2026-12-29 run 52613703559 (fork .12, perTestFile), 2.46
PER_MUTANT_FACTOR = 3.0


class Tuning(NamedTuple):
    """How a mutation run is made cheaper without changing what it judges: where the mutated compile writes, the specs
    it runs (`tests`: fully qualified suite names; none: every spec of the module), which tests a mutant runs and the
    order the mutants go in."""
    compile: CompileMode = CompileMode.FRESH
    tests: Tuple[str, ...] = ()
    analysis: CoverageAnalysis = CoverageAnalysis.PER_TEST_FILE
    order: MutantOrder = MutantOrder.SOURCE
    timeout: TimeoutScope = TimeoutScope.GLOBAL


def tuning_settings(module: str, tuning: Tuning) -> List[str]:
    """The session settings of `tuning`: none for the defaults."""
    kept = [f"set {module}/strykerStaticTmpDir := true",
            f'set {module}/crossTarget := ({module}/target).value / "{STRYKER_COMPILE}"']
    analysis = [f'set {module}/strykerCoverageAnalysis := "{tuning.analysis.value}"']
    order = [f'set {module}/strykerMutantOrder := "{tuning.order.value}"']
    timeout = [f'set {module}/strykerTimeoutScope := "{tuning.timeout.value}"',
               f"set {module}/strykerTimeoutFactor := {PER_MUTANT_FACTOR}"]
    return ((kept if tuning.compile is CompileMode.KEPT else [])
            + (analysis if tuning.analysis is not CoverageAnalysis.PER_TEST_FILE else [])
            + (order if tuning.order is not MutantOrder.SOURCE else [])
            + (timeout if tuning.timeout is TimeoutScope.PER_MUTANT else []))


def mutated_copy_settings(module: str, tuning: Tuning) -> List[str]:
    """Whether the fork leaves its target/stryker4s-* copy of the sources behind. FRESH: yes, stryker4s deletes it even
    after a failure and the workflow uploads it from a failed job. KEPT: no, its default. The fork drops the mutants that do
    not compile and runs again, and that second attempt refuses the static copy the first left (Mutation of changed
    files #38: FileAlreadyExistsException, and no report)."""
    return [f"set {module}/strykerCleanTmpDir := false"] if tuning.compile is CompileMode.FRESH else []


def fresh_static_copy(files: Files, tuning: Tuning) -> None:
    """Remove the fork's static copy of an earlier run (CompileMode.KEPT): the fork refuses an existing one."""
    if tuning.compile is CompileMode.KEPT:
        files.remove_tree(STATIC_TMP)


def tuning_of(args: argparse.Namespace, tests: Tuple[str, ...] = ()) -> Tuning:
    """The Tuning `compile_flag`'s flags ask for, running `tests` (none: every spec)."""
    return Tuning(CompileMode(args.compile), tests, CoverageAnalysis(args.coverage_analysis), MutantOrder(args.mutant_order),
                  TimeoutScope(args.timeout_scope))


def compile_flag(parser: argparse.ArgumentParser) -> None:
    """--compile fresh|kept: where the mutated compile writes (CompileMode); --coverage-analysis, --mutant-order and
    --timeout-scope: the fork's CoverageAnalysis, MutantOrder and TimeoutScope."""
    parser.add_argument("--coverage-analysis", choices=[m.value for m in CoverageAnalysis],
                        default=CoverageAnalysis.PER_TEST_FILE.value)
    parser.add_argument("--mutant-order", choices=[m.value for m in MutantOrder], default=MutantOrder.SOURCE.value)
    parser.add_argument("--timeout-scope", choices=[m.value for m in TimeoutScope], default=TimeoutScope.GLOBAL.value)
    parser.add_argument("--compile", choices=[m.value for m in CompileMode], default=CompileMode.FRESH.value,
                        help="fresh (default): the module's own target, a whole recompile; kept: the fork's static copy and "
                             f"<module>/target/{STRYKER_COMPILE}, incremental when an earlier run's is there")
