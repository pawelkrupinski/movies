#!/usr/bin/env python3
"""Which title rules fire on prod's live listings, beside the recordings: dead in prod vs dead in the recordings.

  scripts/rule-firing-prod [--window 7d] [--country cc] [--all-kinds] [--tsv]

Reads, over `--window`:
  Prometheus   kinowo_worker_identity_rule_fires_total{rule}: the live listings each rule fired on, added up over every
               written whole-corpus projection (RuleFiringCount), and _rule_counted_listings_total, the listings counted
               (over ssh monitoring-1, read-only; $RULE_FIRING_MONITORING_HOST overrides)
  title-rules.tsv            common/src/main/resources/: every title rule's id, kind and season
  the consolidation inventory docs/investigations/2026-10-22-rule-consolidation.md: each row's firing counts in the
                             ablation's recordings (its `recordings (by country)` column)

and sorts every title-rules.tsv row into: DEAD IN BOTH (fired on no live listing and in no recording), DEAD IN PROD ONLY,
DEAD IN RECORDINGS ONLY, LIVE IN BOTH, and rows the inventory does not list (added or merged since). A seasonal row
(its `season` column) is marked: a window outside its season cannot see it. `--all-kinds` also lists the model's and the
later stages' rule ids (accept:, veto:, apart:, stage:, …) by their firings, the zero ones first. `--tsv`: one row a rule.
Exit 2 when Prometheus has counted no listing over the window (the counter not deployed yet, or the window too short).
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shlex
import sys
from functools import partial
from typing import Callable, Dict, List, Mapping, Optional, Sequence, Tuple

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib")]
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from tool_process import TIMED_OUT, Captured, Command, Runner, SubprocessRunner  # noqa: E402

Rule = Tuple[str, str]  # a title rule: its kind and its season
Classified = Tuple[str, str, str, str, int, str]  # class, rule id, kind, season, prod firings, recordings column

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RULES_TSV = os.path.join(REPO, "common/src/main/resources/title-rules.tsv")
INVENTORY = os.path.join(REPO, "docs/investigations/2026-10-22-rule-consolidation.md")
PROMETHEUS = "http://10.20.0.11:9090/api/v1/query"


def monitoring_host(env: Mapping[str, str]) -> str:
    return env.get("RULE_FIRING_MONITORING_HOST", "monitoring-1")


def title_rules(text: str) -> Dict[str, Rule]:
    """title-rules.tsv's rows: id -> (kind, season)."""
    rows: Dict[str, Rule] = {}
    for line in text.splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        cells = line.split("\t")
        rows[cells[0]] = (cells[1] if len(cells) > 1 else "", cells[6] if len(cells) > 6 else "")
    return rows


def inventory(text: str) -> Dict[str, str]:
    """The consolidation inventory's per-row table: id -> its recordings column ('pl:92, uk:3', '' for none)."""
    recorded: Dict[str, str] = {}
    for line in text.splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if len(cells) == 10 and re.fullmatch(r"`[^`]+`", cells[0]) and re.fullmatch(r"\d+", cells[5]):
            recorded[cells[0].strip("`")] = cells[6]
    return recorded


def fired_in_recordings(column: str) -> bool:
    """Whether a recordings column names any firing ('pl:92' yes, '' or 'pl:0' no)."""
    return any(int(n) > 0 for n in re.findall(r":\s*(\d+)", column))


def selector(country: str) -> str:
    return f'{{country="{country}"}}' if country else ""


def queries(window: str, country: str) -> Tuple[str, str]:
    sel = selector(country)
    return (f"sum by (rule) (increase(kinowo_worker_identity_rule_fires_total{sel}[{window}]))",
            f"sum(increase(kinowo_worker_identity_rule_counted_listings_total{sel}[{window}]))")


def vector(response: str) -> Dict[str, float]:
    """A Prometheus instant vector as {rule (or ''): value}."""
    data = json.loads(response)
    if data.get("status") != "success":
        raise ValueError(f"Prometheus said {data.get('status')}: {data.get('error', '')}")
    return {r["metric"].get("rule", ""): float(r["value"][1]) for r in data["data"]["result"]}


def classify(rules: Mapping[str, Rule], recorded: Mapping[str, str], prod: Mapping[str, float]) -> List[Classified]:
    """Each title rule's class, from its prod firings (`prod`: 'title:<id>' -> listings) and the inventory."""
    out: List[Classified] = []
    for rule_id, (kind, season) in sorted(rules.items()):
        live_prod = prod.get(f"title:{rule_id}", 0) > 0
        if rule_id not in recorded:
            cls = "NOT IN INVENTORY (live in prod)" if live_prod else "NOT IN INVENTORY (dead in prod)"
        else:
            live_rec = fired_in_recordings(recorded[rule_id])
            cls = {(False, False): "DEAD IN BOTH", (False, True): "DEAD IN PROD ONLY",
                   (True, False): "DEAD IN RECORDINGS ONLY", (True, True): "LIVE IN BOTH"}[(live_prod, live_rec)]
        out.append((cls, rule_id, kind, season, round(prod.get(f"title:{rule_id}", 0)), recorded.get(rule_id, "")))
    return out


ORDER = ["DEAD IN BOTH", "DEAD IN PROD ONLY", "DEAD IN RECORDINGS ONLY", "NOT IN INVENTORY (dead in prod)",
         "NOT IN INVENTORY (live in prod)", "LIVE IN BOTH"]


def render(rows: Sequence[Classified], counted: float, window: str, others: Optional[Mapping[str, float]] = None) -> str:
    lines = [f"rule-firing-prod: {len(rows)} title rules over {window}, {round(counted)} listings counted"]
    for cls in ORDER:
        lines += class_lines(cls, [r for r in rows if r[0] == cls])
    if others is not None:
        lines.append(f"\nOTHER RULES ({len(others)}), fewest firings first")
        lines += [f"  {rule}  prod {round(fires)}" for rule, fires in sorted(others.items(), key=lambda kv: (kv[1], kv[0]))]
    return "\n".join(lines)


def class_lines(cls: str, members: List[Classified]) -> List[str]:
    """The class's heading and, but for the rules live in both, a line per rule."""
    lines = [f"\n{cls} ({len(members)})"]
    if cls != "LIVE IN BOTH":
        lines += [f"  {rule_id}  [{kind}{', season ' + season if season else ''}]  prod {fires}  recordings {rec or '-'}"
                  for _, rule_id, kind, season, fires, rec in members]
    return lines


def ask_command(host: str, query: str) -> List[str]:
    """BatchMode: a passphrase / Touch ID prompt fails at once instead of hanging; curl -f fails on an HTTP error
    (a plain -s swallowed it into an empty answer) and --max-time bounds the query inside the ssh timeout."""
    return ["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10", host,
            f"curl -sf --max-time 30 {PROMETHEUS} --data-urlencode {shlex.quote('query=' + query)}"]


def answer_of(host: str, done: Captured) -> str:
    """The query's answer text; RuntimeError when ssh timed out or failed."""
    if done.code == TIMED_OUT:
        raise RuntimeError(f"ssh {host} timed out after 120 s")
    if done.code != 0:
        raise RuntimeError(f"ssh {host} failed: {done.stderr.strip()[:300]}")
    return done.stdout


def ask(runner: Runner, host: str, query: str) -> str:
    return answer_of(host, runner.capture(Command(ask_command(host, query), {}, timeout=120)))


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: Optional[Sequence[str]], ask: Callable[[str], str], files: Files) -> int:
    parser = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    parser.add_argument("--window", default="7d")
    parser.add_argument("--country", default="")
    parser.add_argument("--all-kinds", action="store_true")
    parser.add_argument("--tsv", action="store_true")
    args = parser.parse_args(argv)
    fires_q, counted_q = queries(args.window, args.country)
    prod = vector(ask(fires_q))
    counted = sum(vector(ask(counted_q)).values())
    if counted <= 0:
        print(f"rule-firing-prod: Prometheus counted no listing over {args.window}: the counter is not deployed yet, or the "
              "window is shorter than a whole-corpus projection", file=sys.stderr)
        return 2
    rows = classify(title_rules(files.read_text(RULES_TSV)), inventory(files.read_text(INVENTORY)), prod)
    if args.tsv:
        print("class\trule\tkind\tseason\tprod\trecordings")
        for row in rows:
            print("\t".join(str(c) for c in row))
    else:
        others = {r: v for r, v in prod.items() if not r.startswith("title:")} if args.all_kinds else None
        print(render(rows, counted, args.window, others))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], partial(ask, SubprocessRunner(), monitoring_host(machine.environment())), Files.here()))
