# Purpose: The Scala ratchets movies opted in to from the shared library (kinds, baseline, header, hint): one table every tool reads
"""THE OPT-IN SCALA RATCHETS: the library's kinds that are off until quality/baselines/measure-rules.tsv holds their
`opt-in` row. Each is one entry here, and quality_ratchet.py, mixed_exceptions.py, ratchet_specs.py, quality_metrics.py,
exception_tables.py and ratchet_explain.py read this table: a new opt-in is an entry, its measure-rules row and its
registry rows of ratchets.tsv. Every one is frozen at its introduction, only falls, and keeps a site only as a dated row
of test/resources/scala-mixed-exceptions.tsv under `Design: <why>`. No imports of this repository: any tool may read it."""
from __future__ import annotations

from dataclasses import dataclass
from typing import Tuple


@dataclass(frozen=True)
class OptIn:
    name: str
    kinds: Tuple[str, ...]
    header: str
    hint: str

    @property
    def baseline(self) -> str:
        return f"test/resources/scala-{self.name}-baseline.tsv"


def _header(title: str, found: str, kinds: str) -> str:
    return (f"# THE SCALA {title} BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).\n"
            f"{found}\n{kinds}")


OPT_INS: Tuple[OptIn, ...] = (
    OptIn("hand-release", ("hand-release",),
          _header("HAND-RELEASE",
                  "# Every Scala source -- main and test -- holding a `finally` that releases by hand what its own method opened\n"
                  "# (ratchets.quality.HandReleases, the library's v0.75.0; the owner, 2027-01-02: \"resources opened in a method are\n"
                  "# released by a closure\"), frozen to be converted and only falling:",
                  "#   limit hand-release 0; hand-release <path>, its such `finally` blocks"),
          "Let a closure own the release: `scala.util.Using.resource` / `Using.Manager`, or a loan helper built on them"
          " (an executor: one that shuts down with a bounded wait, never `Using.resource(pool)`)"),
    OptIn("implicit-use", ("implicit-use",),
          _header("IMPLICIT-USE",
                  "# Every Scala source -- main and test -- using an implicit of its own (a `using` / `implicit` clause, a context bound,\n"
                  "# an `Ordering` given, a conversion, a context function, an implicit class; ratchets.quality.ImplicitUses, the library's\n"
                  "# v0.77.0; the owner, 2027-01-02: \"explicit by default\"; JSON codec and CanEqual givens allowed), only falling:",
                  "#   limit implicit-use 0; implicit-use <path>, its such uses"),
          "Pass the value as an ordinary parameter, name the ordering at the sort, write an `extension`"),
    OptIn("mutable-sink", ("mutable-sink",),
          _header("MUTABLE-SINK",
                  "# Every production source with a parameter it reports into instead of returning (ratchets.quality.MutableSinks, the\n"
                  "# library's v0.78.0; the owner, 2027-01-02), only falling:",
                  "#   limit mutable-sink 0; mutable-sink <path>, its such parameters"),
          "Return what the callee finds (failures beside the result) and let the caller commit it"),
    OptIn("pass-through", ("pass-through-type", "pass-through-context", "pass-through-chain"),
          _header("PASS-THROUGH",
                  "# The values production methods only hand on to the next (ratchets.quality.PassThroughs, the library's v0.79.0; the\n"
                  "# owner, 2027-01-02), only falling:",
                  "#   pass-through-type <type>, its forwarding frames (a type passed on far more than read)\n"
                  "#   pass-through-context <path>, its `using` / clock chains of 2+ frames; pass-through-chain <path>, its other chains of 4+"),
          "Compute what the deep method needs where the value is read, near the root, and pass that, or hold it where it is read"),
    OptIn("object-state", ("object-state",),
          _header("OBJECT-STATE",
                  "# Every production source whose singleton `object` holds state the whole JVM shares (ratchets.quality.MutableStates, the\n"
                  "# library's v0.80.0; the owner, 2027-01-02), only falling:",
                  "#   limit object-state 0; object-state <path>, its such fields"),
          "Hold the state in a class instance the composition root builds and injects"),
    OptIn("mutable-signature", ("mutable-signature",),
          _header("MUTABLE-SIGNATURE",
                  "# Every production source with a method or constructor taking or answering a mutable collection\n"
                  "# (ratchets.quality.MutableStates, the library's v0.80.0; the owner, 2027-01-02; the driver's BSON types are the\n"
                  "# `mutable-allowed` rows of quality/baselines/measure-rules.tsv), only falling:",
                  "#   limit mutable-signature 0; mutable-signature <path>, its such parameters and results"),
          "Take and answer an immutable collection, keeping the mutable one inside the method"),
)

KINDS: Tuple[str, ...] = tuple(kind for entry in OPT_INS for kind in entry.kinds)
BASELINE_OF = {kind: entry.baseline for entry in OPT_INS for kind in entry.kinds}
