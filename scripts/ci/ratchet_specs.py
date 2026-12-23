"""THE REGISTRY OF THE RATCHETS (docs/design/ratchet-unification.md, "How to add a ratchet"): every baseline the ratchet
diff shows, as a `Family` -- its baseline, its kinds, the engine `Spec` that holds it (None for the coupling ratchet's own
engine) and how its rows print and follow a move. `scripts/ci/ratchet_diff.py` reads this list, not a list of its own: a
ratchet registered here shows in `scripts/ratchet-diff`, in its table, its `--<family>-rows` flag and its totals.

The shell gate is a family too, but its `Spec` lives in scripts/design-rules (a layer over this one), so it is registered
here by the baseline and kinds the gate imports back (`SHELL_BASELINE`, `SHELL_KINDS`)."""
from __future__ import annotations

import inspect
from dataclasses import dataclass
from typing import Callable, Dict, List, Optional, Tuple

import coupling_ratchet
import estimate_lint
import nosync_report
import quality_gates
import quality_ratchet

from ratchets import baseline_ratchet, concept_gate, nosync_measure  # noqa: E402  (on the path since nosync_report imported trailers)

SHELL_BASELINE = "test/resources/shell-baseline.tsv"
SHELL_KINDS = ("shell-lines", "shell-decisions", "shell-function-lines", "shell-nesting", "run-lines")
DESIGN_BASELINE = "test/resources/design-baseline.tsv"
# every row kind the design baseline holds (its header lists them; `limit` rows are limits, never a metric; optional-boolean:
# vendor/ratchets/python/ratchets/optional_booleans.py): a kind left out shows a fall of its rows as "No ratchet row changed"
DESIGN_KINDS = ("suffix", "abbreviation", "optional-boolean", "thread-local", "effect", "state", "import-io", "mixed",
                "unplaced", "dircycle", "layer", "fanout", "databag", "datafanout", "distance")
# the kinds the design baseline shares with the coupling one are limited by the design baseline's own `limit` rows, not 0
DESIGN_LIMITED = ("fanout", "databag", "datafanout", "distance")
FILE_ORDER = ("kotlin", "swift", "nix", "terraform", "twirl")  # the order the diff prints them in
CLONE = "clone-tokens"  # a limit row, not a frozen row: never a metric of the diff


@dataclass(frozen=True)
class Family:
    """One baseline file of one ratchet, as the diff reads it."""
    name: str                            # the table's prefix (`js cognitive`) and the `--<name>-rows` flag
    baseline: str
    kinds: Tuple[str, ...]               # the frozen kinds, in the order the table prints them
    spec: Optional[baseline_ratchet.Spec] = None  # the engine's spec; None: the coupling ratchet's own engine, or a layer above
    prefixed: bool = True                # printed `<name> <kind>`: apart from the Scala rows of one kind
    path_keyed: bool = True              # rows keyed by source path: a renamed source's move credit
    scala: bool = False                  # whole-number rows of the Scala ratchets (coupling_rows), not the engine's
    zero_limit: Tuple[str, ...] = ()     # kinds whose limit is 0: every row is over it (a clone group, a cycle edge)
    measured: bool = True                # a measure writes its rows (`--<name>-rows`): False for the committed baseline alone


def _quality() -> List[Family]:
    return [Family("quality", r.baseline, r.kinds, r.spec, prefixed=False, scala=True, path_keyed=r.name != "family",  # a family is keyed by its root's FQN
                   zero_limit=tuple(kind for kind in ("copies", "test-clone-lines") + quality_ratchet.FAMILY_COMPONENTS if kind in r.kinds))
            for r in (quality_ratchet.RATCHETS[name] for name in ("complexity", "length", "duplication", "mixed", "safety", "typed-ids", "hand-json", "value-class", "point-markers", "ports", "construction", "test-duplication", "test-length", "family"))]


def _frozen(kinds: Tuple[str, ...]) -> Tuple[str, ...]:
    return tuple(kind for kind in kinds if kind != CLONE)


def build() -> List[Family]:
    coupling = coupling_ratchet.BASELINE_PATH
    return [
        *_quality(),
        Family("coupling", coupling, ("fanout", "distance", "cycle-edge", "ce", "databag", "datafanout", "module-edge", "logic-fanout",
                                         "collaborator-distance"), prefixed=False, path_keyed=False, scala=True,
               zero_limit=("cycle-edge",)),
        Family("js", quality_gates.js_row().baseline, _frozen(quality_gates.JS_KINDS), path_keyed=False,
               zero_limit=quality_gates.FAMILY_KINDS[1:]),  # a family's smell components: every row is past 0
        *[Family(language, spec.baseline, _frozen(quality_gates.file_kinds(language)), spec)  # the library's file-level gates, by the registry's rows
          for language, spec in sorted(quality_gates.file_specs().items(), key=lambda item: FILE_ORDER.index(item[0]))],
        Family("py", quality_gates.py_spec().baseline, quality_gates.py_spec().kinds, quality_gates.py_spec(),
               zero_limit=("copies", "cycle") + quality_gates.FAMILY_KINDS[1:], measured=False),
        Family("types", quality_gates.types_spec().baseline, quality_gates.types_kinds(), quality_gates.types_spec(),
               zero_limit=quality_gates.types_kinds(), measured=False),
        Family("sync", nosync_report.SPEC.baseline, nosync_measure.KINDS, nosync_report.SPEC, zero_limit=nosync_measure.KINDS),
        Family("design", DESIGN_BASELINE, DESIGN_KINDS, zero_limit=tuple(k for k in DESIGN_KINDS if k not in DESIGN_LIMITED), measured=False),
        Family("concepts", quality_gates.registry().setting("concept-baseline"), (concept_gate.TOTAL, concept_gate.FILES),
               _concept_spec(), path_keyed=False, zero_limit=(concept_gate.TOTAL, concept_gate.FILES),
               measured=False),  # the one repo-wide total is the verdict; its file rows say where the members are, never judged
        Family("estimates", estimate_lint.BASELINE, (estimate_lint.KIND,), estimate_lint.SPEC, zero_limit=(estimate_lint.KIND,), measured=False),
        Family("shell", SHELL_BASELINE, SHELL_KINDS, prefixed=False, measured=False),
    ]


def _concept_spec() -> baseline_ratchet.Spec:
    """The concept gate's spec under v0.39.0 (one argument) and v0.40.0 (which adds the languages an old `all` total covered; none read here)."""
    spec_for: Callable[..., baseline_ratchet.Spec] = concept_gate.spec_for
    extra = (lambda: (),) if "covered" in inspect.signature(spec_for).parameters else ()
    return spec_for(quality_gates.registry(), *extra)


FAMILIES: List[Family] = build()


def measured_names() -> List[str]:
    """The families a measure writes rows for, once each, in table order (the `--<name>-rows` flags)."""
    return list(dict.fromkeys(f.name for f in FAMILIES if f.measured))


def family_named(name: str) -> Family:
    return next(f for f in FAMILIES if f.name == name)


def metrics() -> List[Tuple[str, str, str]]:
    """(kind, baseline, family name) of every metric the diff prints, in the order of its tables."""
    return [(kind, f.baseline, f.name) for f in FAMILIES for kind in f.kinds]


def by_metric() -> Dict[Tuple[str, str], Family]:
    return {(f.name, kind): f for f in FAMILIES for kind in f.kinds}
