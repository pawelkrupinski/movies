#!/usr/bin/env python3
# Purpose: The Scala exceptions' check (scala-mixed-exceptions.tsv): a mixed method, clock-read or repeat-read call chain or clone group kept on purpose, with its dated why and limit
"""THE SCALA MIXED EXCEPTIONS (test/resources/scala-mixed-exceptions.tsv; the owner, 2026-12-09: no frozen `mixed` or
`clock-reads` row -- each method or call chain is fixed or a reviewed exception; 2026-12-09, extended to `repeat-reads` and
clone groups, and to the four safety kinds -- `swallowed-error`, `partial-call` (keyed by its source), `boolean-parameter`,
`parameters`: "keep going until all is fixed or exempted"; and to `string-id`, keyed by its source, ratchets.quality.TypedIds; and,
2026-12-14, to `hand-json` for the JSON-LD flattening and TmdbStore ALONE, HAND_JSON_SOURCES; and, 2026-12-14, to the ports' kinds,
keyed by a source, ratchets.quality.PortDecorators): a `mixed` method (CLAUDE.md, "Side effects live at the leaves"), a `clock-reads` or `repeat-reads` call chain
(CLAUDE.md, "Read once") or a clone group (`copies`, CLAUDE.md, "Code quality ratchets") of the Scala measure kept on purpose:

  <mixed|clock-reads|repeat-reads><TAB><path>:<Owner.method><TAB><added YYYY-MM-DD><TAB><role>: <what it does, and why it stays><TAB><limit>
  test-clone-lines<TAB><path><TAB>...   the same, a Scala TEST file with clone lines (ratchets.quality.TestClones)
  copies<TAB><path>|<path>..<TAB><added YYYY-MM-DD><TAB><role>: <why the clone stays><TAB><limit: the group's copies>
  <swallowed-error|boolean-parameter|parameters><TAB><path>:<Owner.method><TAB>...   (the safety kinds, ratchets.quality.Safety)
  partial-call<TAB><path><TAB><added YYYY-MM-DD><TAB><role>: <why the source keeps them><TAB><limit: its partial calls>
  string-id<TAB><path><TAB><added YYYY-MM-DD><TAB><role>: <why its ids stay strings: a wire shape><TAB><limit: its string ids>
  construction-io<TAB><path>:<Type><TAB><added YYYY-MM-DD><TAB><role>: <why it builds its resource itself><TAB><limit: its sites>
  family<TAB><root FQN><TAB><added YYYY-MM-DD><TAB><role>: <why the family stays as it is><TAB><limit: its score>
      (a family of implementations kept on purpose, ratchets.quality.Families: CLAUDE.md, "A family of implementations is reviewed as one";
      the row keeps the family whole, its smell components too)
  hand-json<TAB><path><TAB><added YYYY-MM-DD><TAB><role>: <why it walks JSON by hand><TAB><limit: its hand reads>
      (THE TWO HAND-JSON EXCEPTIONS, the owner, 2026-12-14: only a source of HAND_JSON_SOURCES, the JSON-LD flattening, which has
      no fixed schema to decode into, and TmdbStore's JSON-to-BSON conversion, whose stored format stays stable; a row for any other source is refused -- its JSON is decoded into a case class)
  <port-bare-impl|private-transport|port-subclass-client><TAB><path><TAB><added YYYY-MM-DD><TAB><role>: <why it is no link
      on the forwarding base / builds its own transport / subclasses the port><TAB><limit: its instances>

A clone group's key is its sorted file set, the key of its duplication-baseline.tsv row; a group gaining a copy is a rise.

A key with a row here has none in scala-mixed-baseline.tsv or duplication-baseline.tsv: the quality ratchet leaves it to this table
(scripts/ci/quality_ratchet.py, `excepted`), and this check holds it to its LIMIT, the value it measured when kept -- a rise
past it is refused, a fall is refused until the limit is lowered to it, a key no longer measured strikes its row. Its why is
the one specific why every exception table shares (40+ characters besides the method's name, no generic phrase). A row
added or loosened needs `Design: <why>` in its commit's final trailer block. One table of the one exception model
(exemptions.Table, docs/design/ratchet-unification.md): the weekly report lists each row added, the MONTHLY one every standing
row (weekly_exceptions.py --standing), so the owner can strike one and have the method fixed.

  mixed_exceptions.py check --current <rows> [--range A..B ...]    exit 1 when the exceptions do not hold"""
from __future__ import annotations

import os
import sys
from typing import List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (puts the engine and the seams on the path)
import exemptions  # noqa: E402
from ratchets.seams import tool_files  # noqa: E402  (the library's: table_cli hands it its checkout)

EXCEPTIONS = "test/resources/scala-mixed-exceptions.tsv"  # as scripts/ci/quality_ratchet.py's MIXED_EXCEPTIONS, which leaves these keys to it
SAFETY_KINDS = ("swallowed-error", "partial-call", "boolean-parameter", "parameters")
ID_KINDS = ("string-id",)
JSON_KINDS = ("hand-json",)
VALUE_CLASS_KINDS = ("value-class-lambda",)  # ratchets.quality.ValueClassLambdas, keyed by `<path>:<line>` (the library, 2026-12-20)
PORT_KINDS = ("port-bare-impl", "private-transport", "port-subclass-client")
SOURCE_RULE_KINDS = ("catch-all", "impl-suffix", "magic-duration", "println", "await-unsafe", "raw-sql", "pool-creation", "loop-query", "default-boolean", "default-collaborator")  # ratchets.quality.SourceRules, keyed by a source
FAMILY_KINDS = ("family",)  # a family of implementations kept on purpose, keyed by its root's FQN (ratchets.quality.Families)
HAND_RELEASE_KINDS = ("hand-release",)  # ratchets.quality.HandReleases, keyed by its source
KINDS = ("mixed", "clock-reads", "repeat-reads", "construction-io", "copies", "test-clone-lines") + SAFETY_KINDS + ID_KINDS + JSON_KINDS + VALUE_CLASS_KINDS + PORT_KINDS + SOURCE_RULE_KINDS + FAMILY_KINDS + HAND_RELEASE_KINDS  # its EXCEPTED_KINDS
PER_SOURCE = ("partial-call", "string-id", "hand-json") + PORT_KINDS + SOURCE_RULE_KINDS  # the kinds keyed by a source
# The JSON-LD flattening (the owner, 2026-12-14). JsonText's `parsed` was named too "if it stays" for JSON-LD alone; it still
# serves other decoders (callers to move to `JsonText.decoded`), so it stays a frozen baseline row instead.
# And TmdbStore's `bsonOf` (the owner, 2026-12-14): an arbitrary JSON tree converted to BSON for storage, the stored format kept stable.
HAND_JSON_SOURCES = ("common/src/main/scala/tools/JsonLdNodes.scala", "worker/src/main/scala/services/tmdb/TmdbStore.scala")
TABLE = exemptions.Table(EXCEPTIONS, trailers={"Design": KINDS}, only_kinds=KINDS,
                         standing="Mixed methods, read call chains and clone groups kept as exceptions")
FORM = ("<mixed|clock-reads|repeat-reads|swallowed-error|boolean-parameter|parameters><TAB><path>:<Owner.method> | <partial-call|string-id|hand-json|port-bare-impl|private-transport|port-subclass-client|catch-all|impl-suffix|magic-duration|println|await-unsafe|raw-sql|pool-creation|loop-query|default-boolean|default-collaborator><TAB><path>"
        " | value-class-lambda<TAB><path>:<line>"
        " | construction-io<TAB><path>:<Type> | family<TAB><root FQN>"
        " | test-clone-lines<TAB><path>"
        " | copies<TAB><path>|<path>..<TAB>added<TAB><role>: <why><TAB><limit>")


def line_keyed(key: str) -> bool:
    """A `<path>:<line>` key of a Scala source."""
    path, _, line = key.rpartition(":")
    return path.endswith(".scala") and line.isdigit()


def well_formed(cols: Sequence[str]) -> bool:
    """A `copies` key is its sorted file set (two or more paths), a `partial-call` or `string-id` key a source; any other kind's a `<path>:<Owner.method>`."""
    if cols[0] in PER_SOURCE:
        return cols[1].endswith(".scala") and ":" not in cols[1]
    if cols[0] in VALUE_CLASS_KINDS:
        return line_keyed(cols[1])
    if cols[0] in FAMILY_KINDS:
        return all(part.isidentifier() for part in cols[1].split("."))
    if cols[0] == "test-clone-lines":
        return cols[1].endswith(".scala") and "|" not in cols[1]  # one test file's clone lines
    if cols[0] != "copies":
        return ":" in cols[1]
    paths = cols[1].split("|")
    return len(paths) > 1 and paths == sorted(paths)


def shape_problems(text: str) -> List[str]:
    """A row's SHAPE: five columns, a key of its kind's form, no key of one kind twice."""
    return table_cli.shape_problems(EXCEPTIONS, text, FORM, well_formed, columns=5)


def hand_json_problems(text: str) -> List[str]:
    """A `hand-json` row for a source other than the two of HAND_JSON_SOURCES: refused, whatever its why."""
    rows = [(n, line.split("\t")) for n, line in enumerate(text.splitlines(), 1) if line.strip() and not line.startswith("#")]
    return [f"{EXCEPTIONS}:{n}: hand-json {cols[1]}: a hand-json exception is held only for the JSON-LD flattening and TmdbStore's BSON conversion"
            f" ({', '.join(HAND_JSON_SOURCES)}); decode this source's JSON into a case class instead"
            for n, cols in rows if cols[0] in JSON_KINDS and len(cols) > 1 and cols[1] not in HAND_JSON_SOURCES]


def problems(text: str, current: Mapping[Tuple[str, str], float], ranges: Sequence[str]) -> List[str]:
    """Why the exceptions do not hold against the measure `current` (every row past a rule, excepted or not) and the pushed `ranges`."""
    measured = {key: value for key, value in current.items() if key[0] in KINDS}
    return shape_problems(text) + hand_json_problems(text) + exemptions.refusals(TABLE, text, measured, ranges)


def main(argv: Sequence[str], files: Optional[tool_files.Files] = None) -> int:
    return table_cli.measured_main("mixed_exceptions", __doc__ or "", argv, files, EXCEPTIONS,
                                   f"THE SCALA EXCEPTIONS of {EXCEPTIONS} do not hold:",
                                   "Fix the method, call chain or clone group, or hold its row to what it measures (a fall lowers the limit;"
                                   " a row added or loosened needs `Design: <why>`).",
                                   problems, lambda text: f"scala exceptions: {len(exemptions.parse(text))} kept, each with its reason and limit")


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
