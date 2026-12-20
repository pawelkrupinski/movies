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
import exemptions  # noqa: E402
import fanout_lint  # noqa: E402
import family_exceptions  # noqa: E402
import mixed_exceptions  # noqa: E402
import shell_gate  # noqa: E402
import sleep_rule  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, os.path.join(ROOT, "scripts", "ratchets_lib"))
import ratchets_path  # noqa: E402
ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import design_check as library_design  # noqa: E402

BASELINE = "test/resources/design-baseline.tsv"  # the registry's design-baseline
DESIGN_EXEMPTIONS = exemptions.Table(exemptions.TABLE, trailers=library_design.TRAILERS)  # the library gate's kinds and trailers
DESIGN_INTRODUCTIONS = exemptions.Table("test/resources/design-introductions.tsv", trailers={"Design": ("scope",)})
TABLES: Tuple[exemptions.Table, ...] = (
    coupling_exemptions.TABLE, DESIGN_EXEMPTIONS, DESIGN_INTRODUCTIONS, sleep_rule.EXCEPTIONS, sleep_rule.CONCURRENCY, shell_gate.KEEPS_TABLE, data_tables.TABLE,
    fanout_lint.ALLOW_TABLE, mixed_exceptions.TABLE, family_exceptions.TABLE, data_tables.QUALITY_TABLE)
# a commit carrying one is listed whether or not it adds a table row (the owner, 2026-12-07: every trailer that admits a rise)
ESCAPE_TRAILERS: Tuple[str, ...] = ("Design", "Coupling", "Complexity", "Length", "Duplication", "Typing", "Naming")
WATCHED: Dict[str, Tuple[str, ...]] = {
    "Design": (BASELINE, "test/resources/design-rules.tsv", "test/resources/scala-mixed-baseline.tsv",
               "test/resources/scala-safety-baseline.tsv", "test/resources/scala-typed-ids-baseline.tsv",
               "test/resources/scala-hand-json-baseline.tsv", "test/resources/scala-value-class-baseline.tsv", "test/resources/scala-point-markers-baseline.tsv", "test/resources/scala-ports-baseline.tsv",
               "test/resources/synchronized-baseline.tsv"),
    "Coupling": ("test/resources/coupling-baseline.tsv",),
    "Complexity": ("test/resources/complexity-baseline.tsv", "test/resources/js-quality-baseline.tsv",
                   "test/resources/py-quality-baseline.tsv"),
    "Length": ("test/resources/length-baseline.tsv",),
    "Duplication": ("test/resources/duplication-baseline.tsv",),
    "Typing": ("test/resources/py-quality-baseline.tsv",),
    "Naming": (BASELINE,)}
