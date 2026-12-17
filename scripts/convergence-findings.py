#!/usr/bin/env python3
"""The films a convergence leg's log names as divergent, churning or split.

Reads one or more convergence logs (the tee'd `convergence*.log` a leg writes, or a
`gh run view --log-failed` dump) and prints `code<TAB>title` per film, deduplicated —
the input `scripts.BuildHardClusters extend` takes, so a cluster a full leg caught is
added to the hard-cluster fixture the itAll layer replays on every push (see
`tools.HardClusters` and `scripts/hard-clusters.sh`).

    scripts/convergence-findings.py uk convergence.log > findings.tsv

The shapes it reads are the clues `CountryConvergenceBehaviour`, `CorpusDiff` and
`MixedFilmSplitter` print:

    Mixed-film split: 'It' (2017) — Bright Star Cinemas screens … → re-diverted to staging as 'It (1990)' …
    record keys differ: onlypass1=HashSet((The Hunger Games: Mockingjay - Part 2,Some(2015))) onlypass0=…
    tick 1: keys APPEARED: (Blood & Sinners,Some(2026)), …
    record 'Lalka' (Some(2026)):
    tick 1: 5 known film(s) RE-DIVERTED to staging: (Freiluftkino Hasenheide,bloodisinners), …
    pass2=Map(Cinema1␟avengerskoniecgryrerelease -> 14)
    …ResolvedMovie(avengerskoniecgryrerelease|2026,Avengers: Koniec Gry (re-release),…

The last two are the order-dependence report ("SCREENINGS differ" / "RENDERED ROWS
differ"). A RE-DIVERTED entry and a screening key name only the sanitized key; it is emitted as-is and matches the
fixture's listings by containment.
"""
import io
import os
import re
import sys
from typing import Iterator, List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from seams.tool_files import Files  # noqa: E402

ANSI = re.compile(r"\x1b\[[0-9;]*m")
SPLIT = re.compile(r"Mixed-film split(?: deferred for|:) '([^']+)'")
SPLIT_AS = re.compile(r"re-diverted to staging as '([^']+)'")
RECORD = re.compile(r"record '([^']+)' \((?:Some\(\d{4}\)|None)\):")
# `(Title,Some(2015))` / `(Title,None)` inside key sets, APPEARED/VANISHED lists and
# only-in sets. The title may itself hold commas and parentheses ("It (1990)"), so match
# lazily up to the LAST comma before the year.
KEY_TUPLE = re.compile(r"\(([^()]+(?:\([^()]*\)[^()]*)*?),(?:Some\(\d{4}\)|None)\)")
KEY_CONTEXT = re.compile(r"(only[-a-z0-9]*=|APPEARED|VANISHED|keys differ)")
REDIVERTED = re.compile(r"RE-DIVERTED to staging: (.*)")
CINEMA_KEY = re.compile(r"\(([^,()]+),([a-z0-9]+)\)")
# A screening count keyed `cinema␟sanitizedTitle`, and a rendered read-model row.
SCREENING_KEY = re.compile(r"\u241f([a-z0-9]+) ->")
RESOLVED_MOVIE = re.compile(r"ResolvedMovie\([^|,()]+\|(?:\d{4})?,([^,]+),")
# `tools.ServedCorpusInvariants` and the next-day / outage checks: a stored film as
# `'Title' (2026) [key|2026]`, and an archived listing as an indented `'Raw title' at Venue`.
FILM_LABEL = re.compile(r"'([^']+)' \((?:\d{4}|—)\) \[[^\]|]*\|\d*\]")
LISTING = re.compile(r"^\s*(?:\[info\]\s+)?'([^']+)' at ")


def titles(line: str) -> Iterator[str]:
    line = ANSI.sub("", line)
    yield from SPLIT.findall(line)
    yield from SPLIT_AS.findall(line)
    yield from RECORD.findall(line)
    if KEY_CONTEXT.search(line):
        yield from KEY_TUPLE.findall(line)
    yield from SCREENING_KEY.findall(line)
    yield from RESOLVED_MOVIE.findall(line)
    yield from LISTING.findall(line)
    yield from FILM_LABEL.findall(line)
    m = REDIVERTED.search(line)
    if m:
        yield from (key for _, key in CINEMA_KEY.findall(m.group(1)))


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: List[str], files: Files) -> int:
    if len(argv) < 3:
        sys.stderr.write(DOCSTRING)
        return 2
    code, logs = argv[1].lower(), argv[2:]
    for title in distinct_titles(files, logs):
        print(f"{code}\t{title}")
    return 0


def distinct_titles(files: Files, logs: List[str]) -> List[str]:
    """Every title the logs name, once, in the order first named."""
    return first_named([read_log(files, path) for path in logs])


def first_named(logs: List[List[str]]) -> List[str]:
    """Every title the logs' lines name, once, in the order first named (each log's own repeats dropped first)."""
    seen: List[str] = []
    for lines in logs:
        named = (title.strip() for line in lines for title in titles(line))
        seen += [title for title in dict.fromkeys(named) if title and title not in seen]
    return seen


def read_log(files: Files, path: str) -> List[str]:
    return list(io.StringIO(files.read_text(path, errors="replace"), newline=None))


if __name__ == "__main__":
    sys.exit(main(sys.argv, Files.here()))
