#!/usr/bin/env python3
# Purpose: The JVM half of Main's ratchets results artifact: the one sbt command that exports the Scala rows, and the --gate arguments that hand them to ratchets.results
"""THE JVM ROWS OF THE RATCHETS RESULTS ARTIFACT (scripts/ratchets_results.py; CLAUDE.md, "Shared ratchets library"). The Scala ratchets
are measured by sbt, not by a python gate that records its own rows, so the library takes them as exported row files
(`ratchets.results --gate name=N,baseline=PATH,rows=FILE[,exceptions=PATH]`):

  quality.rows    ratchets.quality.QualityReport: every Scala baseline of the registry (`table-language <path> Scala` rows of ratchets.tsv)
                  but the ones a python gate already recorded (nosync's); one --gate each, over the one rows file
  coupling.rows   `sbt couplingReport`: the coupling baseline, its exceptions the coupling exemptions and the quality exceptions, both tables named
  the concept gate's Scala units (target/self/concept-units.json), which the library's concept gate records its own rows from
  the lint compile's warnings files (target/ratchets/<module>.lint.warnings.tsv), which the Scala warnings gate records its own rows from

Pure: the command and the arguments are values over what the registry says."""
from __future__ import annotations

import os
from typing import List

from ratchets.seams.tool_files import Files

QUALITY_ROWS = "quality.rows"
COUPLING_ROWS = "coupling.rows"
COUPLING_BASELINE = "test/resources/coupling-baseline.tsv"
COUPLING_EXCEPTIONS = ("test/resources/coupling-exemptions.tsv", "test/resources/quality-exceptions.tsv")
QUALITY_EXCEPTIONS = "test/resources/quality-exceptions.tsv"
MIXED_EXCEPTIONS = "test/resources/scala-mixed-exceptions.tsv"
SUPPRESS_EXCEPTIONS = "test/resources/suppress-warnings-exceptions.tsv"  # the `suppress-warnings` kind of scala-safety-baseline.tsv is kept here
RECORDED_BY_PYTHON = ("test/resources/scala-warnings-baseline.tsv",)  # Scala baselines a python gate records itself, never over quality.rows
IN_QUALITY_TABLE = ("complexity", "length", "test-length")  # the baselines whose kept keys are quality-exceptions rows (quality_ratchet.py's table_kept)
UNITS = "target/self/concept-units.json"


def sbt_command(directory: str, root: str) -> str:
    """The one sbt run: the compiles and exports the quality and coupling rows read, the concept gate's Scala units and the
    lint compile's warnings."""
    out = lambda name: os.path.join(directory, name)  # noqa: E731
    return "; ".join([
        "qualityTastyInputs",
        f"effectSites {out('effects.tsv')} {out('touches.tsv')} {out('construction.tsv')}",
        f"quality/runMain ratchets.quality.QualityReport --root {root} --rows {out(QUALITY_ROWS)} --tasty-inputs target/quality/tasty-inputs.tsv "
        f"--effects {out('effects.tsv')} --touches {out('touches.tsv')} --construction {out('construction.tsv')} "
        "--collaborators test/resources/coupling-collaborators.tsv",
        f"couplingReport {out(COUPLING_ROWS)}",
        f"quality/runMain ratchets.quality.ConceptUnits --root {root} --out {UNITS}",
        "Lint/ratchetsWarnings"])  # the lint compile's warnings, one per source, line, offset and message (pre_push_sbt.LINT_WARNINGS)


def scala_baselines(registry: str) -> List[str]:
    """The baselines the registry says are written in Scala (`table-language <path> Scala`), in its order."""
    cells = (line.split("\t") for line in registry.splitlines() if line.startswith("table-language\t"))
    return [c[1] for c in cells if len(c) > 2 and c[2].strip() == "Scala" and c[1].endswith("-baseline.tsv") and c[1] not in RECORDED_BY_PYTHON]


def exceptions_for(baseline: str) -> str:
    name = os.path.basename(baseline).removesuffix("-baseline.tsv")
    if name == "scala-safety":
        return f"{MIXED_EXCEPTIONS}:{SUPPRESS_EXCEPTIONS}"
    return QUALITY_EXCEPTIONS if name in IN_QUALITY_TABLE else MIXED_EXCEPTIONS


def gate(name: str, baseline: str, rows: str, exceptions: str) -> str:
    return f"name={name},baseline={baseline},rows={rows},exceptions={exceptions}"


def scala_gates(files: Files, directory: str, jvm: str) -> List[str]:
    """Each Scala gate as a `--gate` pair, called once the python gates recorded: the quality baselines over quality.rows (one a baseline,
    none a python gate recorded already: `directory` holds those), the coupling baseline over coupling.rows. The coupling exceptions are
    the exemptions and the quality exceptions, both handed to ratchets.results (`exceptions=a:b`, the library's several tables)."""
    quality = os.path.join(jvm, QUALITY_ROWS)
    gates = [gate(f"scala {os.path.basename(path).removesuffix('-baseline.tsv')}", path, quality, exceptions_for(path))
             for path in scala_baselines(files.read_text("ratchets.tsv")) if not files.is_file(os.path.join(directory, path))]
    gates.append(gate("scala coupling", COUPLING_BASELINE, os.path.join(jvm, COUPLING_ROWS), ":".join(COUPLING_EXCEPTIONS)))
    return [word for g in gates for word in ("--gate", g)]
