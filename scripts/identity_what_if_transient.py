"""THE TRANSIENT (scripts/identity_what_if_cli.py; the owner, 2026-12-04): what a worker booting with nothing kept SERVES
while its agreement stage settles, not only what it settles on. Each side's final take is a cold start's applies to the
fixpoint (services.identity.WhatIfResolve.settled); each apply's served films are recorded, and judged by the one rule
every replay asserts (services.identity.TakeFlips.unsteady): while only answers come in, a listing's served film changes
AT MOST ONCE, from none straight to its settled take. A side writes

  unsteady.tsv   key, films, takes: each listing whose served film changed more than once (an in-between film, a film
                 dropped and given back, a film left and gone back to)
  transient.tsv  apply, servedNone: each apply's listings serving no film where the settled take has one

and this judges the head against the base, per country:

  UNSTEADY       listings changing more than once, at each side; NEW = unsteady at the head, steady at the base.
                 The verdict FAILS on any new one (`transient-failed`: no stamp carries it). One already unsteady at the
                 base is reported, not failed. The takes rows' verdict judges their cold starts the same way
                 (judged_texts; scripts/ci/identity_takes_check_verdict.py), at 0 on both sides since R1.
  SERVED NONE    the series' peak, its area (listing-applies) and the applies until it reaches the settled count (0).
                 FLAGGED, never failed, when the head's peak or area exceeds the base's by more than 5% + 10: R1 trades
                 a wrong film for no film by design, so more waiting is a cost to see, not an error; the 5% absorbs live
                 answers one side had and the other did not, the 10 a small country's noise. Owner-tunable (TOLERANCE).

Compared over the corpus only when both sides settled every family (a whole verdict); a selection's head settled its
re-resolved families alone, so its unsteady listings are the head's there and the base's elsewhere, and its series is not
compared."""
from __future__ import annotations

from dataclasses import dataclass
from typing import Dict, List, Optional, Set, Tuple

# served-none growth flagged past base * (1 + RELATIVE) + ABSOLUTE
RELATIVE, ABSOLUTE = 0.05, 10


@dataclass(frozen=True)
class Side:
    """One side's transient: its unsteady listings (key -> films) and its served-none series, apply by apply."""
    unsteady: Dict[str, str]
    served_none: List[int]

    @property
    def peak(self) -> int:
        return max(self.served_none, default=0)

    @property
    def area(self) -> int:
        return sum(self.served_none)

    @property
    def settles_at(self) -> int:
        """The first apply from which the served-none count stays at its settled (last) value."""
        last = self.served_none[-1] if self.served_none else 0
        at = len(self.served_none)
        while at > 0 and self.served_none[at - 1] == last:
            at -= 1
        return at + 1 if self.served_none else 0


@dataclass(frozen=True)
class Judged:
    cc: str
    base: Side
    head: Side
    new: Dict[str, str]
    whole: bool

    @property
    def failed(self) -> bool:
        return bool(self.new)

    @property
    def flags(self) -> List[str]:
        if not self.whole:
            return []
        return [f"served-none {name} {h} > base {b} + {int(RELATIVE * 100)}% + {ABSOLUTE}"
                for name, b, h in (("peak", self.base.peak, self.head.peak), ("area", self.base.area, self.head.area))
                if h > b * (1 + RELATIVE) + ABSOLUTE]


def side(unsteady_rows: List[Dict[str, str]], series_rows: List[Dict[str, str]]) -> Side:
    return Side({r["key"]: r["films"] for r in unsteady_rows}, [int(r["servedNone"]) for r in series_rows])


def judge(cc: str, base: Side, head: Side, re_resolved: Optional[Set[str]]) -> Judged:
    """`re_resolved`: the keys the head settled when it settled a selection (None: every family)."""
    if re_resolved is not None:
        kept = {k: v for k, v in base.unsteady.items() if k not in re_resolved}
        head = Side({**kept, **{k: v for k, v in head.unsteady.items() if k in re_resolved}}, head.served_none)
    new = {k: v for k, v in head.unsteady.items() if k not in base.unsteady}
    return Judged(cc, base, head, new, re_resolved is None)


def render(j: Judged, examples: int = 6) -> List[str]:
    b, h = j.base, j.head
    lines = [f"== {j.cc} transient (cold start, apply by apply): unsteady base {len(b.unsteady)} head {len(h.unsteady)} "
             f"(new {len(j.new)}, gone {len(set(b.unsteady) - set(h.unsteady))})"]
    if j.whole:
        lines.append(f"   served none: peak base {b.peak} head {h.peak}; area base {b.area} head {h.area} listing-applies; "
                     f"settles at apply base {b.settles_at} head {h.settles_at} (of {len(b.served_none)} / {len(h.served_none)})")
    else:
        lines.append("   served none: not compared (the head settled a selection)")
    lines += [f"   NEW unsteady: {films}  [{key.replace(chr(0x1e), ' | ')}]" for key, films in sorted(j.new.items())[:examples]]
    if j.failed:
        lines.append(f"TRANSIENT FAILED {j.cc}: {len(j.new)} listing(s) the head serves more than one value on the way to "
                     "its settled take (R1: keep the previous take or none, never a provisional film)")
    lines += [f"TRANSIENT FLAG {j.cc}: {flag}" for flag in j.flags]
    if not j.failed and not j.flags:
        lines.append(f"TRANSIENT OK {j.cc}")
    return lines


def measures(j: Judged) -> List[Tuple[str, int, int]]:
    """Each measure at both sides (the head's `failed` / `flags` against 0): what a verdict publishes."""
    b, h = j.base, j.head
    return [("unsteady", len(b.unsteady), len(h.unsteady)), ("new-unsteady", 0, len(j.new)),
            ("served-none-peak", b.peak, h.peak), ("served-none-area", b.area, h.area),
            ("settles-at-apply", b.settles_at, h.settles_at), ("whole", int(j.whole), int(j.whole)),
            ("failed", 0, int(j.failed)), ("flags", 0, len(j.flags))]


def rows(j: Judged) -> List[List[str]]:
    """transient-<cc>.tsv, published with the verdict: each measure at both sides, then each new unsteady listing."""
    return ([["measure", "base", "head"]] + [[m, str(x), str(y)] for m, x, y in measures(j)]
            + [["new", key, films] for key, films in sorted(j.new.items())])


def figures(j: Judged) -> Dict[str, object]:
    """The judged transient as JSON: its measures at each side, the flags, whether it failed, each new unsteady listing."""
    return {"failed": j.failed, "flags": j.flags, "measures": {m: {"base": x, "head": y} for m, x, y in measures(j)},
            "new": dict(sorted(j.new.items()))}


def side_of(unsteady_lines: List[str], series_lines: List[str]) -> Side:
    """A side's transient from its files' lines, headers first (`unsteady.tsv`, `transient.tsv`)."""
    return side(_rows(unsteady_lines), _rows(series_lines))


def judged_texts(cc: str, base_text: str, head_text: str) -> Optional[Judged]:
    """`cc`'s cold starts judged from both sides' `ratchet-transient.tsv` texts (the takes check's); None when a side wrote
    none (empty: a base from before `--transient`, takes that could not move)."""
    if not (base_text and head_text):
        return None
    return judge(cc, side_of_ratchet(base_text, cc), side_of_ratchet(head_text, cc), None)


def verdict_lines(judged: Optional[Judged], error: str) -> List[str]:
    """`judged` rendered for a verdict, its failure line prefixed `error` (a workflow annotation); none when unjudged."""
    lines = render(judged) if judged else []
    return [error + line if line.startswith("TRANSIENT FAILED") else line for line in lines]


def _rows(lines: List[str]) -> List[Dict[str, str]]:
    table = [line.split("\t") for line in lines if line]
    return [dict(zip(table[0], cols)) for cols in table[1:]]


def side_of_ratchet(text: str, cc: str) -> Side:
    """`cc`'s side from a `ratchet-transient.tsv`'s text (the takes check's cold start, UnmatchedClustersRatchet --transient):
    rows of kind, country, key, value, takes -- `none` rows the served-none series (key: the apply), `unsteady` rows the
    listings. Split at newlines only: a listing's key holds \x1e, which str.splitlines() reads as a line end."""
    table = [r for r in _rows(text.split("\n")) if r["country"] == cc]
    return Side({r["key"]: r["value"] for r in table if r["kind"] == "unsteady"},
                [int(r["value"]) for r in table if r["kind"] == "none"])
