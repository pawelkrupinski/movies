#!/usr/bin/env python3
# Purpose: The code-quality ratchets (the pre-push sbt check's quality step)
# THE CODE-QUALITY RATCHETS (the pre-push sbt check's quality step; CLAUDE.md, "Code quality ratchets"): the production
# code's measures (`quality/runMain quality.QualityReport`, scripts/quality-report) may not grow past their checked-in
# baselines -- the coupling ratchet's model (scripts/ci/coupling_ratchet.py) over other measures. Each ratchet holds
# some row kinds to its own baseline, under its own trailer:
#
#   complexity   cognitive / cyclomatic / inner-defs of a method    test/resources/complexity-baseline.tsv   Complexity:
#   length       method-lines of a method, file-lines of a source   test/resources/length-baseline.tsv       Length:
#   duplication  copies of the clone groups over a set of files     test/resources/duplication-baseline.tsv  Duplication:
#                (and clone-tokens, a limit only: the shortest clone counted)
#   mixed        a method performing an effect and deciding         test/resources/scala-mixed-baseline.tsv  Design:
#                (its cyclomatic complexity; quality.MixedMethods over `sbt effectSites`: CLAUDE.md, "Side effects
#                live at the leaves"), and clock-reads: a method reading the wall clock twice (CLAUDE.md, "Read once"),
#                and repeat-reads: a call chain fetching one source twice
#
# THE DATA TABLES (test/resources/quality-data-tables.tsv; quality.DataTables): the hand-written tables kept as Scala
# literals that the length ratchet does not hold. The measure writes `data-table<TAB>key<TAB>lines` for each declared
# table it read as data (a member val of an object of literals, constructors and collections: no def, branch, lambda or
# block) and `not-data-table<TAB>key<TAB>line` for one it did not (the line logic sits on; 0: no such member). Every
# declared table must be read as data, every row's why is linted (as the coupling exemptions': specific, no generic
# phrase) with its `added` date, and a row added lands only in a commit carrying `Length: <why>`.
#
# A row is `kind<TAB>key<TAB>value`, `limit<TAB>kind<TAB>value` a kind's limit; `#` lines are comments. The measure
# writes a row for each key past its kind's limit. A key with a baseline row may not rise past it; a key without one
# fails (a NEW method over a limit) -- unless it is a MOVE: a baseline row gone from the measure whose source git's
# rename detection (`git diff -M`, content similarity) followed to this key's source, the method or class name unchanged,
# at or above it (a source moved to another package re-keys its rows; the move carries the value over and may lower it,
# never raise it -- a higher moved row is a rise, and a same-named source git does not call a rename is no move). The
# measure's limit may not rise past the baseline's. The baseline itself may grow
# (a row added or raised, a limit raised) only in a commit changing it that carries the ratchet's trailer
# (`Complexity: <why>`, `Length: <why>`, `Duplication: <why>`) -- the commit whose own step raises it: in a batch push,
# one change's trailer never excuses another's rise (trailers.py, THE ATTRIBUTION RULE). A fall needs none: `update`
# writes the measured rows, every fall included.
#
#   quality_ratchet.py check --current <rows> [--ratchet NAME ...] [--range A..B ...]
#       violations: measured rows past a baseline (exit 1), and, for each range, a baseline grown between A and B by a
#       commit of the range not carrying its trailer (exit 1), and falls not yet recorded (exit 1: THE FALL LOCK,
#       baseline_ratchet.refused_falls -- `scripts/quality-report --update` records them, no trailer).
#   quality_ratchet.py update --current <rows> [--ratchet NAME ...]
#       each ratchet's baseline rewritten from the measured rows (a rise is then committed with its trailer).
from __future__ import annotations

import argparse
import os
import re
import subprocess
import sys
from dataclasses import dataclass
from typing import Dict, List, Optional, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # baseline_ratchet.py and trailers.py beside it, under `python3 -I` too
import baseline_ratchet  # noqa: E402
import trailers  # noqa: E402
from trailers import text_at as file_at  # noqa: E402
from coupling_reasons import GENERIC_REASONS, ISO_DATE  # noqa: E402
from coupling_rows import Rows, of_kind, parse  # noqa: E402  (the Scala ratchets' integer rows, the coupling ratchet's too)

UPDATE_COMMAND = "scripts/quality-report --update"


@dataclass(frozen=True)
class Ratchet:
    name: str
    baseline: str
    trailer: str
    kinds: Tuple[str, ...]
    header: str
    hint: str

    @property
    def spec(self) -> baseline_ratchet.Spec:
        """The ratchet as the engine's spec: its kinds under its trailer, every row held."""
        return baseline_ratchet.Spec(
            title=self.name.upper(), tool=self.name, baseline=self.baseline, header=self.header, hint=self.hint,
            update_command=UPDATE_COMMAND, held_rows="rows past a limit", trailers={self.trailer: self.kinds},
            held=lambda _: True)


RATCHETS: Dict[str, Ratchet] = {r.name: r for r in (
    Ratchet("complexity", "test/resources/complexity-baseline.tsv", "Complexity", ("cognitive", "cyclomatic", "inner-defs"),
            """# THE COMPLEXITY BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production method (*/src/main of a deployed module, quality.MethodMeasures) past a limit, frozen at its value:
#   limit       cognitive / cyclomatic / inner-defs: a method without a row stays at or below it
#   cognitive   <path>:<Owner.method>, its cognitive complexity (SonarSource's, nesting increments included)
#   cyclomatic  <path>:<Owner.method>, its cyclomatic complexity (McCabe)
#   inner-defs  <path>:<Owner.method>, the defs nested in it (CLAUDE.md: refactor past two inner methods)
# A row may only fall (--update records it, no trailer); a row added or raised, or a limit raised, lands only in a
# commit carrying `Complexity: <why>` (CLAUDE.md, "Code quality ratchets").""",
            "Split the method (extract the branches, name the inner defs as methods), or record it: scripts/quality-report"
            " --update, committed with a `Complexity: <why>` trailer."),
    Ratchet("duplication", "test/resources/duplication-baseline.tsv", "Duplication", ("copies", "clone-tokens"),
            """# THE DUPLICATION BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every clone group in the production sources (*/src/main of a deployed module; PMD CPD, `package`/`import` lines blanked),
# frozen:
#   limit   copies 0: a file set without a row holds no clone; clone-tokens: the shortest token run counted as a clone
#           (raising it hides clones, so it is held like any limit)
#   copies  <path>|<path>..., the files a clone group spans (sorted), and the copies of every group spanning exactly
#           them: a new group adds a row or raises one, a group gaining a copy too; an edit moving a clone's lines
#           leaves its row
# A row may only fall (--update records it, no trailer); a row added or raised lands only in a commit carrying
# `Duplication: <why>` (CLAUDE.md, "Code quality ratchets").""",
            "Extract the copied block (CLAUDE.md: extract at two uses; scripts/quality-report lists every group and its"
            " lines), or record it: scripts/quality-report --update, committed with a `Duplication: <why>` trailer."),
    Ratchet("mixed", "test/resources/scala-mixed-baseline.tsv", "Design", ("mixed", "clock-reads", "repeat-reads"),
            """# THE SCALA MIXED BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production method (*/src/main of a deployed module) that performs an effect AND decides, frozen at its cyclomatic
# complexity (CLAUDE.md, "Side effects live at the leaves"; docs/design/compute-then-commit.md):
#   limit  mixed 0: a method without a row performs no effect, or stays under the design rules' `mixed-cyclomatic`
#   mixed  <path>:<Owner.method>, its cyclomatic complexity: it holds an effect site (`sbt effectSites`,
#          project/MixedEffects.scala -- a call reaching IO outside an adapter or composition root) and reaches the limit
#   limit  clock-reads 1: a method without a row reads the wall clock on one line at most (CLAUDE.md, "Read once")
#   clock-reads  <path>:<Owner.method>, how many of its effect sites end in a wall-clock read (quality.MixedMethods)
#   limit  repeat-reads 1: a call chain reads one source (an adapter's read entry point) on one source line at most
#   repeat-reads  <path>:<Owner.method>, the chain's root, and how many of its reads repeat one (`// reread: <why>` marks a deliberate one)
# A row may only fall (--update records it, no trailer); a row added or raised lands only in a commit carrying
# `Design: <why>` (CLAUDE.md, "Side effects live at the leaves").""",
            "Split it -- compute, then commit: a pure decision returning a value, a thin orchestrator doing read, decide,"
            " write (docs/design/compute-then-commit.md) -- or record it: scripts/quality-report --update, committed with"
            " a `Design: <why>` trailer."),
    Ratchet("length", "test/resources/length-baseline.tsv", "Length", ("method-lines", "file-lines"),
            """# THE LENGTH BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production method and source (*/src/main of a deployed module) past its length limit, frozen at its length:
#   limit         method-lines / file-lines: a method or source without a row stays at or below it
#   method-lines  <path>:<Owner.method>, the lines from its `def` (or member `val`/`var`/given alias) to its body's end
#   file-lines    <path>, the source's lines
# A row may only fall (--update records it, no trailer); a row added or raised, or a limit raised, lands only in a
# commit carrying `Length: <why>` (CLAUDE.md, "Code quality ratchets").""",
            "Split the method or the source (a class, an object, a file of its own), or record it: scripts/quality-report"
            " --update, committed with a `Length: <why>` trailer."),
)}


DATA_TABLES = "test/resources/quality-data-tables.tsv"
DATA_TABLE_TRAILER = "Length"
TABLE_REASON_MIN_CHARS, TABLE_REASON_MIN_WORDS = 40, 6
TABLE_REASON_SHAPE = ("`<what the table holds>: <what reads it, and why it is hand-written>`, e.g. `per-host HTTP policies:"
                      " each host's pace and timeouts, with the incident behind each value beside it`")


def _table_row(n: int, line: str, rows: Dict[str, List[str]]) -> Tuple[Optional[List[str]], List[str]]:
    """The columns of one data-table row (None when malformed) and what is wrong with it."""
    cols = line.split("\t")
    where = f"{DATA_TABLES}:{n}"
    if len(cols) != 4 or cols[0] != "table" or ":" not in cols[1]:
        return None, [f"{where}: not `table<TAB><path>:<Owner.member><TAB>added<TAB>why`: {line!r}"]
    problems = []
    if cols[1] in rows:
        problems.append(f"{where}: {cols[1]} declared twice")
    if not ISO_DATE.match(cols[2]):
        problems.append(f"{where}: no `added` date (the third column, YYYY-MM-DD: the day it is added)")
    return cols, problems + [f"{where}: {cols[1]}'s why: {p}" for p in table_reason_problems(cols[1], cols[3])]


def declared_tables(text: str) -> Tuple[Dict[str, List[str]], List[str]]:
    """The data-table file's rows, key -> columns, and what is wrong with each malformed one (its columns, its `added`
    date, its why)."""
    rows: Dict[str, List[str]] = {}
    problems: List[str] = []
    for n, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        cols, found = _table_row(n, line, rows)
        problems += found
        if cols:
            rows[cols[1]] = cols
    return rows, problems


def table_reason_problems(key: str, why: str) -> List[str]:
    """Why `why` is no SPECIFIC reason for a data table: it leads with what the table holds, says 40+ characters and 6+
    words besides the member's name, and no generic phrase."""
    text = why.strip()
    out = []
    held, sep, _ = text.partition(":")
    if not sep or not held.strip():
        out.append(f"lead with what the table holds: {TABLE_REASON_SHAPE}")
    member = key.rpartition(":")[2]
    rest = text
    for name in sorted({member, member.rsplit(".", 1)[-1]}, key=len, reverse=True):
        rest = rest.replace(name, " ")
    if len(rest.strip()) < TABLE_REASON_MIN_CHARS or len(rest.split()) < TABLE_REASON_MIN_WORDS:
        out.append(f"too short: {TABLE_REASON_MIN_CHARS}+ characters and {TABLE_REASON_MIN_WORDS}+ words besides the member's name")
    lowered = text.lower()
    out += [f"`{phrase}` is generic: say what the table holds and what reads it" for rx, phrase in GENERIC_REASONS
            if re.search(rx, lowered)]
    return out


def table_violations(current: Rows, declared: Dict[str, List[str]]) -> List[str]:
    """Each declared table the measure did not read as data, one sentence each."""
    data, not_data = of_kind(current, "data-table"), of_kind(current, "not-data-table")
    out = []
    for key in sorted(declared):
        if key in data:
            continue
        line = not_data.get(key, 0)
        out.append(f"{key}: line {line} holds a def, branch, lambda or block -- logic, not data" if line
                   else f"{key}: no member val of an object by that name")
    return out


def tables_added(old: str, new: str) -> List[str]:
    """The data tables `new` declares that `old` does not: each loosens the length ratchet."""
    before = declared_tables(old)[0]
    return [f"data table {key} added" for key in sorted(declared_tables(new)[0]) if key not in before]


def check_tables(current: Rows, ranges: List[str]) -> bool:
    """The data tables held: each row well formed, each table read as data, each row added under its trailer."""
    text = open(DATA_TABLES).read() if os.path.exists(DATA_TABLES) else ""
    declared, problems = declared_tables(text)
    problems += table_violations(current, declared)
    for rng in ranges:
        old = file_at(rng.split("..")[0], DATA_TABLES)
        added = tables_added(old, text)
        refused = trailers.unjustified_rises(rng, DATA_TABLES, DATA_TABLE_TRAILER, tables_added) if added else []
        if refused:
            problems.append(f"{'; '.join(added)} in {rng}, with no `{DATA_TABLE_TRAILER}: <why>` trailer on the commit"
                            f" adding it: {'; '.join(refused)}")
    if problems:
        print(f"THE DATA TABLES of {DATA_TABLES} do not hold:")
        for p in problems:
            print(f"  - {p}")
        print("  A table is a member val of an object built only of literals, names, constructors and collections: move"
              " the logic out of it (a val or def of its own beside it), or drop its row and split it.")
        return False
    print(f"data tables: {len(declared)} declared, every one read as data")
    return True


# Renames -- git's rename detection followed to a key's source -- and the rows' violations, growth and falls are
# baseline_ratchet's, which the Python and JS/TS ratchets share: every Scala row is held (no path is reported only).
from baseline_ratchet import Renames  # noqa: E402


def violations(ratchet: Ratchet, current: Rows, baseline: Rows, renames: Renames) -> List[str]:
    """The measured rows past the baseline, one sentence each."""
    return baseline_ratchet.violations(ratchet.spec, _floats(current), _floats(baseline), renames)


def growth(ratchet: Ratchet, old: Rows, new: Rows, renames: Renames) -> List[str]:
    """How the baseline grew from `old` to `new`: a limit raised, a row added past the old limit or raised."""
    return baseline_ratchet.growth(ratchet.spec, ratchet.kinds, _floats(old), _floats(new), renames)


def falls(ratchet: Ratchet, current: Rows, baseline: Rows) -> List[str]:
    """The baseline rows the measured code is below (or no longer past the limit): falls `update` would record."""
    return baseline_ratchet.falls(ratchet.spec, _floats(current), _floats(baseline))


def _floats(rows: Rows) -> baseline_ratchet.Rows:
    """The integer rows as the engine's (an int is a float to it: `show` prints it unchanged)."""
    return {key: float(value) for key, value in rows.items()}


def _print_violations(ratchet: Ratchet, found: List[str]) -> None:
    print(f"{ratchet.name.upper()} GREW past {ratchet.baseline}:")
    for v in found:
        print(f"  - {v}")
    print(f"  {ratchet.hint}")
    print("  (A moved source keeps its rows only when git sees a rename -- `git mv`, the content mostly unchanged --"
          " and no value rises in the move.)")


def _range_grew_unjustified(ratchet: Ratchet, rng: str, baseline: Rows, renames: Renames) -> bool:
    """Whether the baseline grew in `rng` in a commit without the ratchet's trailer (said, with the rises)."""
    old = file_at(rng.split("..")[0], ratchet.baseline)
    grown = growth(ratchet, parse(old), baseline, renames) if old else []
    unjustified = trailers.unjustified_rises(rng, ratchet.baseline, ratchet.trailer, lambda a, b: growth(
        ratchet, parse(a), parse(b), renames)) if grown else []
    if not unjustified:
        return False
    print(f"THE {ratchet.name.upper()} BASELINE GREW in {rng} with no `{ratchet.trailer}: <why>` trailer on the"
          " commit changing it:")
    for g in grown:
        print(f"  - {g}")
    print(f"  Each rise needs the trailer on the commit making it, not on another commit of the push; without one:")
    for u in unjustified:
        print(f"  - {u}")
    trailers.print_misplaced(rng, ratchet.trailer, ratchet.baseline)
    return True


def _read_baseline(path: str) -> Rows:
    with open(path) as f:
        return parse(f.read())


def check_one(ratchet: Ratchet, current: Rows, ranges: List[str], renames: Renames) -> bool:
    baseline = _read_baseline(ratchet.baseline)
    found = violations(ratchet, current, baseline, renames)
    if found:
        _print_violations(ratchet, found)
    grew = [_range_grew_unjustified(ratchet, rng, baseline, renames) for rng in ranges]
    fell = baseline_ratchet.refused_falls(ratchet.name.upper(), ratchet.baseline, UPDATE_COMMAND,
                                          falls(ratchet, current, baseline))
    failed = bool(found) or any(grew) or fell
    if not failed:
        rows = sum(len(of_kind(current, kind)) for kind in ratchet.kinds)
        print(f"{ratchet.name}: within {ratchet.baseline} ({rows} rows past a limit)")
    return not failed


def update_one(ratchet: Ratchet, current: Rows) -> None:
    with open(ratchet.baseline, "w") as f:
        f.write(baseline_ratchet.baseline_text(ratchet.spec, _floats(current)))
    print(f"{ratchet.name}: wrote {ratchet.baseline} -- a rise is committed with a `{ratchet.trailer}: <why>` trailer")


def _parse_args(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    for name in ("check", "update"):
        c = sub.add_parser(name)
        c.add_argument("--current", required=True)
        c.add_argument("--ratchet", action="append", choices=sorted(RATCHETS), default=[])
        if name == "check":
            c.add_argument("--range", action="append", default=[])
    return parser.parse_args(argv)


def _read_current(path: str) -> Rows:
    with open(path) as f:
        return parse(f.read())


def _check_chosen(chosen: List[Ratchet], current: Rows, ranges: List[str]) -> int:
    """Each chosen ratchet checked (the length one's data tables too): 0 when all hold, else 1."""
    renames = Renames()
    results = [check_one(ratchet, current, ranges, renames) for ratchet in chosen]
    if RATCHETS["length"] in chosen:
        results.append(check_tables(current, ranges))
    return 0 if all(results) else 1


def _run(args: argparse.Namespace) -> int:
    current = _read_current(args.current)
    chosen = [RATCHETS[name] for name in (args.ratchet or sorted(RATCHETS))]
    if args.command == "update":
        return update_chosen(chosen, current)
    return _check_chosen(chosen, current, args.range)


def update_rises(ratchet: Ratchet, current: Rows) -> List[str]:
    """What `update_one` would record past the baseline's rows now (a missing baseline: none)."""
    try:
        return growth(ratchet, _read_baseline(ratchet.baseline), current, Renames())
    except FileNotFoundError:
        return []


def update_chosen(chosen: List[Ratchet], current: Rows) -> int:
    """Each chosen baseline written; 1 when any took a rise (each said), else 0."""
    rises = [(ratchet, update_rises(ratchet, current)) for ratchet in chosen]
    for ratchet in chosen:
        update_one(ratchet, current)
    return int(any([baseline_ratchet.say_rises(r.name, r.baseline, found) for r, found in rises]))


def main(argv: List[str]) -> int:
    args = _parse_args(argv)
    try:
        return _run(args)
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"quality_ratchet: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
