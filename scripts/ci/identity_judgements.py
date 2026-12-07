#!/usr/bin/env python3
"""THE IDENTITY JUDGEMENTS: the one file every gate reads a hand judgement of a take from, and its one reader in Python.

test/resources/fixtures/identity-judgements.tsv holds ONE row per (country, venue or "*", raw title, film) -- what a
person judged that film to be for that billing, and what the gates are to make of it. The Scala reader is
tools.IdentityJudgements; both read the same columns and key a billing the same way (`normalise`, checked against the
shared cases in test/resources/fixtures/identity-judgements-normalise.jsonl by both languages' tests).

Columns, tab-separated, a header line first (lines starting "#" are comments):
  country    pl, uk, de, es, us
  venue      the venue's display name, or "*" for every venue billing the title; a venue's row overrides "*"'s
  rawTitle   the billing, normalised (runs of whitespace one space, none at the ends)
  film       tmdb:<id>, imdb:tt<id>, filmweb:<id>, ...
  verdict    right | wrong | undecided (a suspect standing unjudged since the suspect gate was armed)
  state      open                  a plain judgement: a take of a wrong film fails every gate
             known-wrong           a WRONG take that is served and no safe fix removes yet; `scope` names the gates that
                                   let it stand, each failing once it is cured (shrink-only), `reason` says why
             accepted-loss         the identity takes check accepts the listing's take moving OFF this film to none (a
                                   move to another film is judged by both films' verdicts): a trade within the rate,
                                   `reason` says which
             accepted-right-loss   the same for a film judged RIGHT -- the lint's policy forbids accepting a right take's
                                   loss, so this state is that policy's explicit exception, named on every lint run
  scope      for known-wrong (and an undecided suspect), comma-separated: capture (the unmatched-cluster ratchet),
             served (a convergence leg's suspect gate), rows (MatchedTakesLabelSpec's matched rows); no scope lets an
             expected-hard-clusters-<cc>.txt expectation stand, the projection withdraws every wrong take
  filmTitle  the film's title and year, for a reader
  reason     why the row's state stands (required but for `open`)
  judged     the date (YYYY-MM-DD) the verdict was given
  evidence   what the verdict rests on

The lint (identity_judgements_lint.py) checks the file's shape with `problems`.
"""

import gzip
import os
import re
import sys
from collections import defaultdict
from typing import Dict, Iterable, List, Mapping, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "lib"))
from seams.tool_files import Files  # noqa: E402

PATH = "test/resources/fixtures/identity-judgements.tsv"
COLUMNS = ("country", "venue", "rawTitle", "film", "verdict", "state", "scope", "filmTitle", "reason", "judged", "evidence")
HEADER = "\t".join(COLUMNS)
COUNTRIES = ("pl", "uk", "de", "es", "us")
VERDICTS = ("right", "wrong", "undecided")
STATES = ("open", "known-wrong", "accepted-loss", "accepted-right-loss")
SCOPES = ("capture", "served", "rows")
ACCEPTED = ("accepted-loss", "accepted-right-loss")
# The suspect gate was armed on this day with the suspects then standing: an undecided row is one of those, never a new
# suspect (judge that right or wrong instead), so the undecided rows only shrink.
SUSPECTS_ARMED = "2026-10-13"

# Java's (?U)\s -- Unicode White_Space -- which UnmatchedClusters.singleSpaced folds; Python's str.split() would also
# fold \x1c-\x1f, so the set is spelled out.
_WHITESPACE = "\t\n\x0b\x0c\r \x85\xa0  -     　"
_RUNS = re.compile(f"[{_WHITESPACE}]+")


def normalise(text: str) -> str:
    """A billing (or venue) as every judgement keys it: runs of whitespace -- a tab, a line break, a no-break space, two
    spaces -- one space, none at the ends. A venue's re-spacing is not a new billing."""
    return _RUNS.sub(" ", text).strip(" ")


class Row:
    __slots__ = COLUMNS + ("line",)
    # the COLUMNS, set by __init__ (annotations only: the slots hold them)
    country: str
    venue: str
    rawTitle: str
    film: str
    verdict: str
    state: str
    scope: str
    filmTitle: str
    reason: str
    judged: str
    evidence: str
    line: int

    def __init__(self, cols: Sequence[str], line: int = 0) -> None:
        for name, value in zip(COLUMNS, cols):
            setattr(self, name, value)
        self.line = line

    @property
    def key(self) -> Tuple[str, str, str, str]:
        return (self.country, self.venue, normalise(self.rawTitle), self.film)

    @property
    def scopes(self) -> Set[str]:
        return {s for s in self.scope.split(",") if s}

    def cols(self) -> List[str]:
        return [getattr(self, c) for c in COLUMNS]


def lines(files: Files, path: str) -> List[Tuple[int, List[str]]]:
    """[(line number, fields)] of a tab-separated file -- this one, or any of the identity tools' others
    (identity_takes.table) -- its blank lines and "#" comments skipped; a ".gz" file is read through gzip."""
    text_all = gzip.decompress(files.read_bytes(path)).decode("utf-8") if path.endswith(".gz") else files.read_text(path)
    out = []
    for n, line in enumerate(text_all.splitlines(), 1):
        if line.strip() and not line.startswith("#"):
            out.append((n, line.split("\t")))
    return out


def read(files: Files, path: str) -> List["Row"]:
    """Every row, in file order. Raises ValueError on a malformed line."""
    out = []
    for n, cols in lines(files, path):
        if cols[0] == "country":
            if tuple(cols) != COLUMNS:
                raise ValueError(f"{path}:{n}: header is not {HEADER!r}")
            continue
        if len(cols) != len(COLUMNS):
            text = "\t".join(cols)
            raise ValueError(f"{path}:{n}: {len(cols)} fields, want {len(COLUMNS)}: {text}")
        out.append(Row(cols, n))
    return out


def blank_lines(files: Files, path: str) -> List[int]:
    """The numbers of `path`'s blank (or whitespace-only) lines: `read` skips them, but the file is rewritten byte for
    byte (LabelsExport, `write`), so one is a diff waiting to happen."""
    return [n for n, line in enumerate(files.read_text(path).splitlines(), 1) if not line.strip()]


def read_at(files: Files, root: str, rel: str = PATH) -> List["Row"]:
    return read(files, files.path(root, rel))


def write(files: Files, path: str, rows: Sequence["Row"], preamble: str = "") -> None:
    """The rows in their canonical order (country, raw title, film, venue), after `preamble`'s comment lines."""
    rows = sorted(rows, key=lambda r: (r.country, normalise(r.rawTitle), r.film, r.venue != "*", r.venue))
    body = "".join("\t".join(r.cols()) + "\n" for r in rows)
    files.write_text(path, preamble + HEADER + "\n" + body)


def edit_in_place(files: Files, path: str, replaced: Dict[int, "Row"], added: Sequence[Tuple[int, "Row"]] = ()) -> None:
    """Edits the file where it stands, not re-sorted (`write` would move most of a file kept in the order it was judged in):
    `replaced` is {line number: Row} for rows changed, `added` is [(line number, Row)] for rows inserted after that line.
    Every other line -- comments, blanks, order -- is kept byte for byte."""
    text = files.read_text(path).split("\n")
    after = defaultdict(list)
    for n, row in added:
        after[n].append("\t".join(row.cols()))
    out = []
    for n, line in enumerate(text, 1):
        out.append("\t".join(replaced[n].cols()) if n in replaced else line)
        out.extend(after.get(n, []))
    files.write_text(path, "\n".join(out))


# ── the views every gate reads ───────────────────────────────────────────────────────────────

class Labels(Dict[Tuple[str, str, str], str]):
    """One country's {(venue, rawTitle, film): verdict}, indexed by listing for right_films."""

    def right_by_listing(self) -> Dict[Tuple[str, str], Set[str]]:
        if "_right" not in self.__dict__:
            self._right: Dict[Tuple[str, str], Set[str]] = defaultdict(set)
            for (venue, title, film), verdict in self.items():
                if verdict == "right":
                    self._right[(venue, title)].add(film)
        return self._right


def labels_by_country(rows: Iterable["Row"]) -> Dict[str, Labels]:
    """{cc: Labels} of the rows judging right or wrong -- what label_of reads."""
    out: Dict[str, Labels] = defaultdict(Labels)
    for r in rows:
        if r.verdict in ("right", "wrong"):
            out[r.country][(r.venue, normalise(r.rawTitle), r.film)] = r.verdict
    return out


def country_views(rows: Sequence["Row"], cc: str) -> Tuple[Labels, List[Tuple[str, str, str, str]], Set[Tuple[str, str]]]:
    """(labels, accepted moves, tolerated suspects) for `cc`: what label_of reads; each accepted loss as the move
    (venue, rawTitle, film, "none") it accepts; and the {(rawTitle, film)} the judgements tolerate in scope `served`."""
    return (labels_by_country(rows)[cc], [(venue, title, film, "none") for venue, title, film in accepted(rows, cc)],
            {(title, film) for country, title, film in tolerated(rows, "served") if country == cc})


def judgements_of(files: Files, path: Optional[str], cc: str) -> Tuple[Labels, List[Tuple[str, str, str, str]], Set[Tuple[str, str]]]:
    """country_views of the judgements at `path`; none when no path is given."""
    return country_views(read(files, path), cc) if path else (Labels(), [], set())


def own_or_every(table: Mapping[Tuple[str, str, str], str], venue: str, title: str, film: str) -> Optional[str]:
    """`table`'s entry for the listing: the venue's own row's, else the row for every venue ("*")'s."""
    title = normalise(title)
    own = table.get((venue, title, film))
    return own if own is not None else table.get(("*", title, film))


def stated(labels: Mapping[Tuple[str, str, str], str], venue: str, title: str, film: str) -> Optional[str]:
    """The verdict a row states for `film` at the listing: the venue's own row overrides "*"'s."""
    return own_or_every(labels, venue, title, film)


def right_films(labels: Mapping[Tuple[str, str, str], str], venue: str, title: str) -> Set[str]:
    """The films the judgements call right for the listing, at its venue or at every venue ("*")."""
    title = normalise(title)
    if isinstance(labels, Labels):
        index = labels.right_by_listing()
        return index.get((venue, title), set()) | index.get(("*", title), set())
    return {f for (v, t, f), verdict in labels.items() if verdict == "right" and t == title and v in ("*", venue)}


def label_of(labels: Mapping[Tuple[str, str, str], str], venue: str, title: str, film: str) -> Optional[str]:
    """The verdict the judgements give `film` for the listing (one country's labels_by_country), as
    UnmatchedClusters.verdict reads it: the one a row states (`stated`: the venue's own row overrides "*"'s), else WRONG
    when they call another film of its database (tmdb:, imdb:, ...) right for the listing -- the listing is that film,
    so it is not this one -- else None, unjudged."""
    said = stated(labels, venue, title, film)
    if said is not None:
        return said
    database = film.split(":", 1)[0] + ":"
    return "wrong" if any(f != film and f.startswith(database) for f in right_films(labels, venue, title)) else None


def tolerated(rows: Iterable["Row"], scope: str) -> Set[Tuple[str, str, str]]:
    """{(cc, rawTitle, film)}: the billings whose wrong takes the gate `scope` lets stand -- a known-wrong row at any of
    its venues covers every venue billing it (and, for `served`, the undecided suspects standing since it was armed)."""
    return {(r.country, normalise(r.rawTitle), r.film) for r in rows
            if scope in r.scopes and (r.state == "known-wrong" or (scope == "served" and r.verdict == "undecided"))}


def accepted(rows: Iterable["Row"], cc: str) -> List[Tuple[str, str, str]]:
    """[(venue, rawTitle, film)] whose loss the identity takes check accepts for `cc`."""
    return [(r.venue, normalise(r.rawTitle), r.film) for r in rows if r.country == cc and r.state in ACCEPTED]


# ── the file's own rules ─────────────────────────────────────────────────────────────────────

FILM = re.compile(r"^(tmdb:\d+|imdb:tt\d+|(?!tmdb:|imdb:)[a-z]+:\S+)$")
DATE = re.compile(r"^\d{4}-\d{2}-\d{2}$")


def _membership_problems(r: "Row") -> List[str]:
    """The columns that take one of a fixed list: country, verdict, state."""
    return [f"{column} {getattr(r, column)!r} is none of {', '.join(allowed)}"
            for column, allowed in (("country", COUNTRIES), ("verdict", VERDICTS), ("state", STATES))
            if getattr(r, column) not in allowed]


def _shape_problems(r: "Row") -> List[str]:
    """The columns with a shape: normalised venue and rawTitle, a film id, a known scope list, a date."""
    out = [f"{column} {value!r} is not normalised (runs of whitespace one space, none at the ends)"
           for column, value in (("venue", r.venue), ("rawTitle", r.rawTitle)) if not value or value != normalise(value)]
    if not FILM.match(r.film):
        out.append(f"film {r.film!r} is no id (tmdb:N, imdb:ttN, ...)")
    unknown = r.scopes - set(SCOPES)
    if unknown:
        out.append(f"scope {', '.join(sorted(unknown))} is none of {', '.join(SCOPES)}")
    if r.judged and not DATE.match(r.judged):
        out.append(f"judged {r.judged!r} is no date (YYYY-MM-DD)")
    return out


def _known_wrong_problems(r: "Row") -> List[str]:
    out: List[str] = []
    if r.verdict != "wrong":
        out.append("known-wrong is a state of a WRONG take: its verdict must be wrong")
    if not r.scopes:
        out.append("known-wrong names no scope: which gate lets it stand (capture, served, rows)?")
    return out


def _suspect_problems(r: "Row") -> List[str]:
    out: List[str] = []
    if r.scopes != {"served"}:
        out.append("an undecided row is a suspect the served gate lets stand: its scope is served")
    if not r.judged or r.judged > SUSPECTS_ARMED:
        out.append(f"an undecided suspect stands only from when the suspect gate was armed ({SUSPECTS_ARMED}): judge a "
                   "new suspect right or wrong, never add it undecided")
    return out


def _scope_problems(r: "Row") -> List[str]:
    """What the row's state and verdict ask of its scope (known-wrong names one, an undecided suspect is `served`)."""
    if r.state == "known-wrong":
        return _known_wrong_problems(r)
    if r.verdict == "undecided" and r.state == "open":
        return _suspect_problems(r)
    if r.scopes:
        return [f"scope is for a known-wrong row (or an undecided suspect), not {r.state} {r.verdict}"]
    return []


def _acceptance_problems(r: "Row") -> List[str]:
    """What an accepted-loss state asks of the verdict, and any non-open state of a reason."""
    out: List[str] = []
    if r.state == "accepted-loss" and r.verdict == "right":
        out.append("accepted-loss of a take judged RIGHT: fix the rule that loses it -- or, a trade the policy allows, say so "
                   "with state accepted-right-loss")
    if r.state == "accepted-right-loss" and r.verdict != "right":
        out.append("accepted-right-loss is for a take judged RIGHT")
    if r.state != "open" and not r.reason:
        out.append(f"{r.state} gives no reason")
    return out


def problems(rows: Iterable["Row"]) -> List[Tuple["Row", str]]:
    """[(row, message)]: every row breaking the file's rules -- one row a key, normalised keys, the vocabulary,
    and what each state asks of the rest of the row."""
    out: List[Tuple[Row, str]] = []
    seen: Dict[Tuple[str, str, str, str], int] = {}
    for r in rows:
        found = _membership_problems(r) + _shape_problems(r) + _scope_problems(r) + _acceptance_problems(r)
        if r.key in seen:
            found.append(f"a second row for {' | '.join(r.key)} (the first at line {seen[r.key]}): one row a listing and film -- merge them")
        else:
            seen[r.key] = r.line
        out += [(r, f"{PATH}:{r.line}: {message}") for message in found]
    return out
