"""THE REGISTRY OF EVERY EXCEPTION TABLE (docs/design/ratchet-unification.md, "How to add a table"): the one list the
weekly report reads (weekly_exceptions.py, run by .github/workflows/coupling-exemptions.yml). A table is an
`exemptions.Table`: its path, the kinds its rows may hold, its why lint and the trailer a row added or loosened needs;
each tool that checks one keeps owning its `Table` (it knows the measure the table is judged against), and this module
only collects them, so a table missing here is a table the owner is never shown.

`WATCHED` are the ratchet baselines and rules a trailer admits rows of although they are no exception table: a commit
carrying `Design: <why>` is listed with the rows it added to them."""
from __future__ import annotations

import os
import sys
from typing import Dict, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # the tools beside it, under `python3 -I` too
import coupling_exemptions  # noqa: E402
import data_tables  # noqa: E402
import design_entry  # noqa: E402
import exemptions  # noqa: E402
import fanout_lint  # noqa: E402
import family_exceptions  # noqa: E402
import mixed_exceptions  # noqa: E402
import opt_in_kinds  # noqa: E402
import shell_gate  # noqa: E402
import sleep_rule  # noqa: E402

BASELINE = "test/resources/design-baseline.tsv"  # the registry's design-baseline
DESIGN_EXEMPTIONS = exemptions.Table(exemptions.setting("design-exemptions"), trailers=design_entry.library("design_check").TRAILERS)  # the library gate's kinds and trailers
SLEEP_EXCEPTIONS = sleep_rule.sleep_table(exemptions.setting("sleep-table"))
CONCURRENCY_EXCEPTIONS = sleep_rule.concurrency_table(exemptions.setting("concurrency-table"))
DESIGN_INTRODUCTIONS = exemptions.Table("test/resources/design-introductions.tsv", trailers={"Design": ("scope",)})
CONCEPT_EXCEPTIONS = exemptions.Table(exemptions.setting("concept-exceptions"), trailers={"Duplication": ("concepts",)},
                                      standing="Files whose concept duplicates are kept on purpose")  # scripts/concept-gate's table
WARNINGS_EXCEPTIONS = exemptions.Table(exemptions.setting("scala-warnings-exceptions"),
                                       trailers={"Design": ("wart-to-string", "wart-iterable-ops", "wart-return", "wart-var", "wart-any")},
                                       standing="Scala compiler and WartRemover warnings kept after review")  # the Scala warnings gate's table
MUTANTS_EXCEPTIONS = exemptions.Table(exemptions.setting("mutants-exceptions"), trailers={"Mutation": ("surviving-mutants",)},
                                     standing="Surviving mutants kept on purpose")  # the surviving-mutants gate's table (code-reports.yml)
SUPPRESS_EXCEPTIONS = exemptions.Table(exemptions.setting("suppress-warnings-exceptions"), trailers={"Design": ("suppress-warnings",)},
                                       standing="Sources whose warning suppression a fatal-warnings compile needs")  # the suppress-warnings kind's table
TABLES: Tuple[exemptions.Table, ...] = (
    coupling_exemptions.TABLE, DESIGN_EXEMPTIONS, DESIGN_INTRODUCTIONS, SLEEP_EXCEPTIONS, CONCURRENCY_EXCEPTIONS, shell_gate.KEEPS_TABLE, data_tables.TABLE,
    fanout_lint.ALLOW_TABLE, mixed_exceptions.TABLE, family_exceptions.TABLE, data_tables.QUALITY_TABLE, CONCEPT_EXCEPTIONS, WARNINGS_EXCEPTIONS,
    MUTANTS_EXCEPTIONS, SUPPRESS_EXCEPTIONS)
# a commit carrying one is listed whether or not it adds a table row (the owner, 2026-12-07: every trailer that admits a rise)
ESCAPE_TRAILERS: Tuple[str, ...] = ("Design", "Coupling", "Complexity", "Length", "Duplication", "Typing", "Naming", "Mutation", "Coverage")
WATCHED: Dict[str, Tuple[str, ...]] = {
    "Design": (BASELINE, "test/resources/design-rules.tsv", "test/resources/scala-mixed-baseline.tsv",
               "test/resources/scala-safety-baseline.tsv", "test/resources/scala-typed-ids-baseline.tsv",
               "test/resources/scala-hand-json-baseline.tsv", "test/resources/scala-value-class-baseline.tsv", *(o.baseline for o in opt_in_kinds.OPT_INS), "test/resources/scala-point-markers-baseline.tsv", "test/resources/scala-ports-baseline.tsv", "test/resources/scala-source-rules-baseline.tsv",
               "test/resources/synchronized-baseline.tsv"),
    "Coupling": ("test/resources/coupling-baseline.tsv",),
    "Complexity": ("test/resources/complexity-baseline.tsv", "test/resources/js-quality-baseline.tsv",
                   "test/resources/py-quality-baseline.tsv"),
    "Length": ("test/resources/length-baseline.tsv",),
    "Duplication": ("test/resources/duplication-baseline.tsv",),
    "Typing": ("test/resources/py-types-baseline.tsv",),
    "Naming": (BASELINE,),
    "Coverage": ("test/resources/uncovered-baseline.tsv",),
    "Mutation": ("test/resources/mutants-baseline.tsv",)}
