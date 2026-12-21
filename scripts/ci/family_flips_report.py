#!/usr/bin/env python3
"""THE FAMILY EXPLORER'S BOOKKEEPING (the owner, 2026-11-06, option A: the per-family convergence check is a NIGHTLY
explorer outside the gate; .github/workflows/identity-family-explorer.yml). Each walk row writes the flips of its shard
of one country's families (services.identity.FamilyConvergence, `family-flips-<cc>.tsv`, identity-flip-backlog.tsv's row
shape, kind `family`, the rules a listing's walk fired in the note). This joins them:

  family-flips-<cc>.tsv     one a country, its shards joined, sorted -- published only when EVERY shard of it is here
  family-flips-ranked.tsv   every country's flips by deciding rule, the rule with most listings first: the list structural
                            fix 2 (the rule burn-down) reads. Columns: rank, rule, listings (of this rule), country,
                            venue, rawTitle, shape (stage kind), tier, witness. A listing is under every DECIDING rule it
                            fired (accept/pooled/veto/join/apart): never a `refused:*` one -- Acceptance.refusals
                            records every alone rule that did not take a node, so every flip through `none` carries the
                            same dozen and they would top the ranking while deciding nothing (dated-title, 37 of 46
                            flips, 2026-11-08). A listing that fired only refusals is under REFUSALS_ONLY. The
                            country's file keeps every rule.
  family-flips-new.tsv      the flips last night's file for the country did not hold (the first night has no such file:
                            it is the baseline, nothing is new) -- reported, never filed as a backlog row: production
                            rarely reaches these states
A country with a shard missing keeps last night's file and its place in the ranking (said); nothing is half-published.

  family_flips_report.py --shards DIR --expect de=4,uk=4 --previous DIR --out DIR
      DIR/<any>/identity-family-<cc>-<i>of<n>/family-flips-<cc>.tsv are the walks' artifacts; --previous holds last
      night's family-flips-<cc>.tsv; prints a markdown summary on stdout. Exit 0, 2 on unreadable input.

Tested by family_flips_report_test.py.
"""
from __future__ import annotations

import argparse
import os
import re
import sys
from dataclasses import asdict, dataclass
from itertools import chain
from typing import Dict, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import header_tsv  # noqa: E402

BACKLOG_COLUMNS = ["kind", "country", "seed", "slice", "venue", "rawTitle", "takes", "firstSeen", "owner", "note"]
RANKED_COLUMNS = ["rank", "rule", "listings", "country", "venue", "rawTitle", "shape", "tier", "witness"]
NO_RULE = "(no rule recorded)"
REFUSALS_ONLY = "(refusals only)"
REFUSAL = "refused:"
# a note: "<stage kind>, ... [<tier>] <family> rules: <rule> <rule>" (FamilyConvergence.flipsTsv)
NOTE = re.compile(r"^(?P<shape>.*?) (?P<tier>\[[^\]]*\]) (?P<family>.*?)(?: rules: (?P<rules>.*))?$")


Row = Dict[str, str]  # one flip: BACKLOG_COLUMNS


@dataclass(frozen=True)
class Ranked:
    """One (listing, deciding rule) row of family-flips-ranked.tsv: RANKED_COLUMNS."""
    rank: int
    rule: str
    listings: int
    country: str
    venue: str
    rawTitle: str
    shape: str
    tier: str
    witness: str


def require_backlog_header(path: str, header: Sequence[str]) -> None:
    """Raise unless the file's header is the backlog's columns."""
    if list(header) != BACKLOG_COLUMNS:
        raise ValueError(f"{path}: header {list(header) or None}, not {BACKLOG_COLUMNS}")


def present_shards(found: Mapping[int, Sequence[str]]) -> Tuple[List[str], List[int]]:
    """(the first file of each shard that has one, the shards (1-based) that have none)."""
    return ([files[0] for files in found.values() if files], [i for i, files in found.items() if not files])


def read_rows(path: str) -> List[Row]:
    header, rows = header_tsv.table(ci_machine.lines(path, encoding="utf-8"))
    require_backlog_header(path, header)
    return rows


def key(row: Row) -> Tuple[str, str, str]:
    return (row["country"], row["venue"], row["rawTitle"])


def parse_note(note: str) -> Tuple[str, str, List[str]]:
    m = NOTE.match(note)
    if not m:
        return note, "", []
    return m["shape"], m["tier"], (m["rules"] or "").split()


def deciding(rules: Sequence[str]) -> List[str]:
    """The rules a listing ranks under: its non-refusal ones; REFUSALS_ONLY when it fired only refusals."""
    if not rules:
        return [NO_RULE]
    return [rule for rule in rules if not rule.startswith(REFUSAL)] or [REFUSALS_ONLY]


def ranked(rows: Sequence[Row]) -> List[Ranked]:
    """The rows of RANKED_COLUMNS: a row a (listing, deciding rule), the rules with most listings first."""
    by_rule: Dict[str, List[Dict[str, str]]] = {}
    for row in rows:
        shape, tier, rules = parse_note(row.get("note", ""))
        for rule in deciding(rules):
            by_rule.setdefault(rule, []).append({"country": row["country"], "venue": row["venue"], "rawTitle": row["rawTitle"],
                                                 "shape": shape, "tier": tier, "witness": row.get("takes", "")})
    order = sorted(by_rule, key=lambda rule: (-len(by_rule[rule]), rule in (NO_RULE, REFUSALS_ONLY), rule))
    out: List[Ranked] = []
    for rank, rule in enumerate(order, 1):
        for listing in sorted(by_rule[rule], key=lambda r: (r["country"], r["venue"], r["rawTitle"])):
            out.append(Ranked(rank, rule, len(by_rule[rule]), **listing))
    return out


def joined(shards_dir: str, code: str, count: int) -> Tuple[List[Row], List[int]]:
    """(rows, missing): the country's shards' flips, and which shards (1-based) are not here."""
    found = {i: ci_machine.glob(os.path.join(shards_dir, "**", f"identity-family-{code}-{i}of{count}",
                                             f"family-flips-{code}.tsv"), recursive=True) for i in range(1, count + 1)}
    files, missing = present_shards(found)
    return sorted(chain.from_iterable(map(read_rows, files)), key=key), missing


def _new_rows_of(rows: List[Row], previous: List[Row]) -> List[Row]:
    """The rows of `rows` whose listing the previous night's file did not hold."""
    held = {key(r) for r in previous}
    return [r for r in rows if key(r) not in held]


def _country_row(code: str, count: int, rows: List[Row], previous: Optional[List[Row]], new_rows: List[Row]) -> str:
    """The report table's row of one country, its new flips counted among the report's `new_rows` so far."""
    new = sum(1 for r in new_rows if r["country"] == code) if previous is not None else "baseline"
    return f"| {code} | {count} | {len(rows)} | {new} |"


def _summary(lines: List[str], notes: List[str], current: List[Row], new_rows: List[Row]) -> str:
    """The markdown report: the table, the notes, the top rules and the new flips."""
    top: Dict[Tuple[int, str], int] = {}
    for r in ranked(current):
        top.setdefault((r.rank, r.rule), r.listings)
    out = ["### Family explorer: flips by country", "", "| country | shards | flipping listings | new since last night |", "|---|---|---|---|", *lines, ""]
    out += [f"- {n}" for n in notes] + ([""] if notes else [])
    out += ["Top rules (listings): " + (", ".join(f"{rule} {n}" for (_, rule), n in sorted(top.items())[:8]) or "none"), ""]
    if new_rows:
        out += ["New since last night:", "", "```", *(f"{r['country']} | {r['venue']} | {r['rawTitle']}: {r['takes']}" for r in new_rows), "```"]
    return "\n".join(out)


Rows = List[Row]
Table = Tuple[str, List[str], Sequence[Mapping[str, object]]]  # (file name, its columns, its rows)


def published(expect: Dict[str, int], inputs: Dict[str, Tuple[Tuple[Rows, List[int]], Optional[Rows]]]) -> Tuple[List[Table], str]:
    """(the tables to publish, the markdown report) from each expected country's (joined shards, missing shards) and
    last night's rows (None: no earlier file). A country missing a shard publishes nothing and keeps last night's rows."""
    lines: List[str] = []
    current: Rows = []
    new_rows: Rows = []
    notes: List[str] = []
    tables: List[Table] = []
    for code, count in expect.items():
        (rows, missing), previous = inputs[code]
        if missing:
            notes.append(f"{code}: shard(s) {' '.join(map(str, missing))} of {count} missing -- last night's file kept, nothing published")
            current += previous or []
            continue
        tables.append((f"family-flips-{code}.tsv", BACKLOG_COLUMNS, rows))
        current += rows
        if previous is None:
            notes.append(f"{code}: no file from an earlier night -- this one is the baseline, nothing is new")
        else:
            new_rows += _new_rows_of(rows, previous)
        lines.append(_country_row(code, count, rows, previous, new_rows))
    tables += [("family-flips-ranked.tsv", RANKED_COLUMNS, [asdict(r) for r in ranked(current)]), ("family-flips-new.tsv", BACKLOG_COLUMNS, new_rows)]
    return tables, _summary(lines, notes, current, new_rows)


def _previous_rows(previous_dir: str, code: str) -> Optional[Rows]:
    before = os.path.join(previous_dir, f"family-flips-{code}.tsv")
    return read_rows(before) if ci_machine.is_file(before) else None


def _write_tables(out_dir: str, tables: List[Table]) -> None:
    ci_machine.make_directories(out_dir)
    for name, columns, rows in tables:
        header_tsv.write(os.path.join(out_dir, name), columns, rows)


def report(shards_dir: str, expect: Dict[str, int], previous_dir: str, out_dir: str) -> str:
    tables, summary = published(expect, {code: (joined(shards_dir, code, count), _previous_rows(previous_dir, code))
                                         for code, count in expect.items()})
    _write_tables(out_dir, tables)
    return summary


def main(argv: Optional[Sequence[str]] = None) -> int:
    p = argparse.ArgumentParser(description="the family explorer's report")
    p.add_argument("--shards", required=True)
    p.add_argument("--expect", required=True, help="cc=shards,cc=shards")
    p.add_argument("--previous", required=True)
    p.add_argument("--out", required=True)
    a = p.parse_args(argv)
    try:
        expect = {c: int(n) for c, n in (pair.split("=") for pair in a.expect.split(",") if pair)}
        print(report(a.shards, expect, a.previous, a.out))
    except (ValueError, OSError) as e:
        print(f"family_flips_report.py: {e}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
