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


class Tuning(NamedTuple):
    """How a mutation run is made cheaper without changing what it judges: where the mutated compile writes, and the
    specs it runs (`tests`: fully qualified suite names; none: every spec of the module)."""
    compile: CompileMode = CompileMode.FRESH
    tests: Tuple[str, ...] = ()


def tuning_settings(module: str, tuning: Tuning) -> List[str]:
    """The session settings of `tuning`: none for the defaults."""
    if tuning.compile is not CompileMode.KEPT:
        return []
    return [f"set {module}/strykerStaticTmpDir := true",
            f'set {module}/crossTarget := ({module}/target).value / "{STRYKER_COMPILE}"']


def fresh_static_copy(files: Files, tuning: Tuning) -> None:
    """Remove the fork's static copy of an earlier run (CompileMode.KEPT): the fork refuses an existing one."""
    if tuning.compile is CompileMode.KEPT:
        files.remove_tree(STATIC_TMP)


def compile_flag(parser: argparse.ArgumentParser) -> None:
    """--compile fresh|kept: where the mutated compile writes (CompileMode)."""
    parser.add_argument("--compile", choices=[m.value for m in CompileMode], default=CompileMode.FRESH.value,
                        help="fresh (default): the module's own target, a whole recompile; kept: the fork's static copy and "
                             f"<module>/target/{STRYKER_COMPILE}, incremental when an earlier run's is there")
