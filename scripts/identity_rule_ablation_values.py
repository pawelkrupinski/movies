"""THE VALUES of scripts/identity_rule_ablation.py: how its input files read, how a progress line shows, how an sbt run is
gated, how a process group's wait ends, and the report's text. No IO here: the tool reads and writes."""
from __future__ import annotations

import enum
import json
import os
import re
from typing import Any, Callable, Dict, Iterable, List, Optional, Set, Tuple

HARMFUL = ("right-lost", "right->wrong", "new-wrong")
REPORT_COLUMNS = ["moved", "cure", "gained-right", "right-lost", "right->wrong", "new-wrong", "to-right", "unjudged", "gained-unjudged"]
PROGRESS = re.compile(r"^(?:\[(?:info|error)\] )?(\[ablation [^\]]*\] .*|\[[^\]]+\] FAILED: .*)$")


def parse_title_rules(lines: Iterable[str]) -> Dict[str, Optional[Set[str]]]:
    """{"title:<id>": set of country codes, or None for every country} from title-rules.tsv's lines."""
    out: Dict[str, Optional[Set[str]]] = {}
    for line in filter(str.strip, lines):
        rid, _scope, countries = line.rstrip("\n").split("\t")
        out["title:" + rid] = None if countries == "*" else set(countries.split(","))
    return out


def parse_fired(lines: Iterable[str]) -> Dict[str, int]:
    """{rule: listings it fired for} from the baseline's `<rule>\\t<n>` lines."""
    pairs = (line.rstrip("\n").rsplit("\t", 1) for line in lines if line.strip())
    return {rule: int(n) for rule, n in pairs}


def parse_moves(lines: Iterable[str]) -> Tuple[List[Dict[str, Any]], List[Dict[str, Any]]]:
    """(baseline takes, head takes) of a moves-<cc>.jsonl's lines, as identity_measure's classification reads them."""
    moved = [json.loads(line) for line in lines if line.strip()]
    return take_rows(moved, "base"), take_rows(moved, "head")


def take_rows(moved: List[Dict[str, Any]], side: str) -> List[Dict[str, Any]]:
    return [{"key": m["key"], "venue": m["venue"], "rawTitle": m["rawTitle"], "film": m[side]["film"],
             "filmTitle": m[side]["filmTitle"], "basis": m[side]["basis"]} for m in moved]


def countries_in(names: Iterable[str]) -> List[str]:
    """The countries of a recording's `enrichment-<cc>` directories."""
    return sorted(n[len("enrichment-"):] for n in names if n.startswith("enrichment-"))


def progress_text(line: str) -> str:
    """The progress an sbt output line shows (IdentityRuleAblation's `[ablation <cc>] ...` and `[<cc>] FAILED: ...`), or
    nothing for any other line."""
    m = PROGRESS.match(line.rstrip("\n"))
    return m.group(1) if m else ""


def gate_argv(lock: str, is_runner: bool) -> List[str]:
    """What an sbt run is wrapped in: an executable --lock file is a slot runner (`<runner> <command...>`), any other
    path a lockf(1) file, none nothing."""
    if not lock:
        return []
    return [lock] if is_runner else ["lockf", "-t", "7200", lock]


class GroupWait(enum.Enum):
    GONE = "gone"
    GAVE_UP = "gave up"
    KEEP_WAITING = "keep waiting"


def group_wait(alive: bool, now: float, until: float) -> GroupWait:
    """Whether a process group, polled once, is gone, has outlived its wait or is worth another look."""
    if not alive:
        return GroupWait.GONE
    return GroupWait.GAVE_UP if now > until else GroupWait.KEEP_WAITING


def reach(config: Dict[str, Any], ccs: List[str]) -> List[str]:
    return [cc for cc in ccs if not config.get("countries") or cc in config["countries"]]


def moves_paths(configs: List[Dict[str, Any]], round_dir: str, countries: Dict[str, List[str]]) -> List[Tuple[str, str, str, str]]:
    """(config id, `<recording>/<cc>`, cc, moves file) of every configuration over every recording and the countries it reaches."""
    return [(c["id"], f"{rec}/{cc}", cc, os.path.join(round_dir, rec, c["id"], f"moves-{cc}.jsonl"))
            for rec, ccs in countries.items() for c in configs for cc in reach(c, ccs)]


def noisy_labels(round_dir: str, countries: Dict[str, List[str]], nonempty: Callable[[str], bool]) -> List[str]:
    """`<recording>/<cc>` of each second-baseline moves file that holds a move."""
    return [f"{rec}/{cc}" for rec, ccs in countries.items() for cc in ccs
            if nonempty(os.path.join(round_dir, rec, "base-again", f"moves-{cc}.jsonl"))]


def total(outcome: Dict[str, Any]) -> int:
    return outcome["moved"]


def harm_only(outcome: Dict[str, Any]) -> bool:
    """Does switching the rule off fix wrong takes and cost no right one: the rule only ever does harm?"""
    return outcome["cure"] > 0 and all(outcome[b] == 0 for b in HARMFUL) and outcome["right->right"] == 0


def report_text(state: Dict[str, Any]) -> str:
    settled = state["settled"]
    movers = sorted((r for r, o in settled.items() if total(o)), key=lambda r: -settled[r]["moved"])
    zero = sorted(set(settled) - set(movers))
    harm = [r for r in movers if harm_only(settled[r])]
    lines = [f"rules settled: {len(settled)}; move takes: {len(movers)}; move none: {len(zero)}; only harm: {len(harm)}", "",
             "| rule | fired | " + " | ".join(REPORT_COLUMNS) + " |", "|" + "---|" * (len(REPORT_COLUMNS) + 2)]
    lines += _report_rows(settled, state.get("fired", {}), movers)
    lines += _report_sections(state, harm, zero)
    return "\n".join(lines) + "\n"


def _report_rows(settled: Dict[str, Any], fired: Dict[str, int], movers: List[str]) -> List[str]:
    return [f"| `{r}` | {fired.get(r, 0)} | " + " | ".join(str(settled[r][c]) for c in REPORT_COLUMNS) + " |" for r in movers]


def _report_sections(state: Dict[str, Any], harm: List[str], zero: List[str]) -> List[str]:
    settled, fired = state["settled"], state.get("fired", {})
    return (["", "## Only harm", ""] + [f"- `{r}`: " + "; ".join(settled[r]["examples"][:3]) for r in harm]
            + ["", "## Interactions", ""] + [f"- {', '.join('`' + r + '`' for r in i['rules'])}: moved {i['outcome']['moved']}"
                                             for i in state["interactions"]]
            + ["", "## Move nothing", ""] + [f"- `{r}` (fired {fired.get(r, 0)})" for r in zero])
