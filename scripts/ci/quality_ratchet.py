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
# declared table must be read as data, and the file is a presence table of the one exception model (exemptions.Table: each
# row's `added` date, a why leading with what the table holds and no generic phrase, and a row added only in a commit
# carrying `Length: <why>`).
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
import subprocess
import sys
from dataclasses import dataclass
from typing import Dict, List, Mapping, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
# baseline_ratchet.py and trailers.py beside it, under `python3 -I` too; the one exception model (exemptions.py) lives
# beside the design rules, or beside the tool in a copy (quality-ratchet-mutation-test.sh)
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "design-rules")]
import baseline_ratchet  # noqa: E402
import exemptions  # noqa: E402
from baseline_ratchet import Rows  # noqa: E402

UPDATE_COMMAND = "scripts/quality-report --update"


def integer(text: str) -> float:
    """A Scala ratchet's value: a whole number (anything else is an error naming the row), as the engine's float."""
    return float(int(text))


RENAME_NOTE = ("  (A moved source keeps its rows only when git sees a rename -- `git mv`, the content mostly unchanged --"
               " and no value rises in the move.)")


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
            title=self.name.upper(), tool=self.name, baseline=self.baseline, header=self.header,
            hint=f"{self.hint}\n{RENAME_NOTE}", update_command=UPDATE_COMMAND, held_rows="rows past a limit",
            trailers={self.trailer: self.kinds}, held=lambda _: True, number=integer)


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
DATA_TABLE_KIND = "table"
# the hand-written tables the length ratchet does not hold: a presence table (a row admits its key whole; the measure's
# own "read as data" verdict, table_violations, is its staleness), a row added under `Length:`, its why leading with
# what the table holds
DATA_TABLE = exemptions.Table(DATA_TABLES, trailers={"Length": (DATA_TABLE_KIND,)}, limited=False,
                              reason=exemptions.data_table_reason)


def shape_problems(text: str) -> List[str]:
    """What is wrong with a data-table row's SHAPE (the engine reads its date, why, kind and trailer): not four
    columns, a key that is no `<path>:<Owner.member>`, a key declared twice."""
    out: List[str] = []
    seen: set[str] = set()
    for n, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        cols = line.split("\t")
        if len(cols) != 4 or ":" not in cols[1]:
            out.append(f"{DATA_TABLES}:{n}: not `table<TAB><path>:<Owner.member><TAB>added<TAB>why`: {line!r}")
        elif cols[1] in seen:
            out.append(f"{DATA_TABLES}:{n}: {cols[1]} declared twice")
        seen.add(cols[1])
    return out


def of_kind(rows: Mapping[Tuple[str, str], float], kind: str) -> Dict[str, float]:
    return {key: value for (k, key), value in rows.items() if k == kind}


def table_violations(current: Rows, declared: List[str]) -> List[str]:
    """Each declared table the measure did not read as data, one sentence each."""
    data, not_data = of_kind(current, "data-table"), of_kind(current, "not-data-table")
    out = []
    for key in sorted(declared):
        if key in data:
            continue
        line = int(not_data.get(key, 0))
        out.append(f"{key}: line {line} holds a def, branch, lambda or block -- logic, not data" if line
                   else f"{key}: no member val of an object by that name")
    return out


def check_tables(current: Rows, ranges: List[str]) -> bool:
    """The data tables held: each row well formed, each table read as data, each row added under its trailer."""
    text = exemptions.text_of(".", DATA_TABLES)
    declared = sorted(key for kind, key in exemptions.parse(text) if kind == DATA_TABLE_KIND)
    problems = shape_problems(text)
    problems += exemptions.refusals(DATA_TABLE, text, {(DATA_TABLE_KIND, key): 1.0 for key in declared}, ranges)
    problems += table_violations(current, declared)
    if problems:
        print(f"THE DATA TABLES of {DATA_TABLES} do not hold:")
        for p in problems:
            print(f"  - {p}")
        print("  A table is a member val of an object built only of literals, names, constructors and collections: move"
              " the logic out of it (a val or def of its own beside it), or drop its row and split it.")
        return False
    print(f"data tables: {len(declared)} declared, every one read as data")
    return True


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


def _check_chosen(chosen: List[Ratchet], current: Rows, ranges: List[str]) -> int:
    """Each chosen ratchet checked by the engine (the length one's data tables too): 0 when all hold, else 1."""
    results = [baseline_ratchet.check(ratchet.spec, current, ranges) for ratchet in chosen]
    if RATCHETS["length"] in chosen:
        results.append(check_tables(current, ranges))
    return 0 if all(results) else 1


def _run(args: argparse.Namespace) -> int:
    with open(args.current) as f:
        current = baseline_ratchet.parse_rows(f.read(), integer)
    chosen = [RATCHETS[name] for name in (args.ratchet or sorted(RATCHETS))]
    if args.command == "update":
        return int(not all([baseline_ratchet.update_saying_rises(ratchet.spec, current) for ratchet in chosen]))
    return _check_chosen(chosen, current, args.range)


def main(argv: List[str]) -> int:
    args = _parse_args(argv)
    try:
        return _run(args)
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"quality_ratchet: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
