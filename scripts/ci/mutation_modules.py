# Purpose: the production modules a mutation run mutates, which of them are sharded, and the checked-in pinning of their sources to shards
"""THE MUTATION ROWS' MODULES AND SHARDS, one place for the tools that plan the rows (scripts/code_reports.py, scripts/mutation_changed.py)
and the one that judges whether a run measured them all (scripts/ci/report_gate_falls.py)."""
from __future__ import annotations

import os
from typing import Mapping

# The modules holding production code with unit specs of their own (geodata has none; the kits, e2e, quality and
# repochecks hold no production code).
PRODUCTION_MODULES = ("base", "http", "common", "identity", "scrapers", "web", "worker")
# The modules whose mutation run is cut into this many jobs, each mutating its size-balanced share of the sources: identity's
# one job hit the 6 h limit (Code reports #13, 51959643455) and a killed job writes no report at all; its six shards did too
# (run 52017996763: 1of6 and 2of6 cut at 6 h, so the module is 36 h or more of one runner). Twelve, with the harnesses below
# left out (1.6x fewer seconds a mutant), puts a shard at 36 h x 6/12 / 1.6 = 113 min or more: probe: a code-reports
# dispatch of identity alone, base: not yet measured. The rows run one at a time, so a shard more costs only its setup.
# common, scrapers, web and worker too (2026-12-31, Code reports 52637982434): common's one row took 323 of its 360 minutes
# (both passes, 8869 operator mutants, 46% of the runner time in 41 Timeouts), and web and worker (18 and 45 thousand lines
# against common's 36) never finished a row in any run; scrapers' one row took 98-193 min of the operator pass alone before
# the method pass. Each shard holds an equal share of its module's source bytes (mutation-shards.tsv).
SHARDED_MODULES = {"common": 3, "identity": 12, "scrapers": 2, "web": 2, "worker": 4}
# WHICH SHARD HOLDS WHICH SOURCE is pinned here (module, shard, path), generated once from the size balancing of 2026-12-28: size
# balancing alone moved 21 of 24 files of identity's shard 2 between two weeks, so no shard's numbers compared across runs. A
# source not listed (new) joins the lightest shard, a deleted one drops out; CodeReportsTest holds every source in exactly one.
SHARD_FILE = os.path.join("test", "resources", "mutation-shards.tsv")


def pinned_shards(text: str, module: str) -> Mapping[str, int]:
    """SHARD_FILE's rows (module, shard, path; `#` lines aside) of `module`: path -> shard."""
    rows = [line.split("\t") for line in text.splitlines() if line and not line.startswith("#")]
    return {path: int(shard) for m, shard, path in rows if m == module}
