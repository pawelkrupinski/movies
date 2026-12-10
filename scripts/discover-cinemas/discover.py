#!/usr/bin/env python3
"""Name the UK cinemas OpenStreetMap maps that data/uk/venues.json does not hold.

The source is OpenStreetMap (© OpenStreetMap contributors, ODbL), read from Geofabrik's regional extracts, which are
published for download: the workflow filters them down to `amenity=cinema` with osmium and hands the GeoJSON here. It
replaced flicks.co.uk's sitemap, retired by the owner on 2026-12-03 (docs/scrape-source-policy.md). The public Overpass
servers are no substitute: the main one refuses regular jobs, the others answer errors as HTTP 200 (2026-12-10).

It REPORTS, and wires nothing: a UK venue is scraped off its own site, so a new one needs a client or a platform's id
before a roster row means anything. A cinema is ours when a venue of ours is at its place, or near it under a shared
name (`is_ours`). Every other one is judged once, as a row of reviewed.tsv; one with no row is NEW.

Usage:  discover.py --report-path <report.md> <cinemas.geojsonseq>...
Exit:   0 nothing new; 3 new cinemas (named on one `::warning::` line for scripts/ci/alert-step.sh); 1 unusable input
"""
from __future__ import annotations

import argparse
import json
import math
import os
import re
import sys
import unicodedata
from dataclasses import dataclass
from typing import Any, Iterable, Iterator, Mapping, Optional, Sequence

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, os.path.join(REPO, "scripts/lib"))
from seams import tool_files  # noqa: E402

VENUES = os.path.join(REPO, "data/uk/venues.json")
REVIEWED = os.path.join(REPO, "scripts/discover-cinemas/reviewed.tsv")

FOUND_NEW = 3
# 1,236 on 2026-12-10: far fewer is a truncated extract or a failed filter, never 400 closures in a week.
FEWEST_CINEMAS = 800
SAME_PLACE_KM = 0.15    # one building, whatever each side calls it
SAME_NAME_KM = 1.5      # a map pin and a postal address of one venue; two branches of a chain are further apart
STATUSES = ("to-wire", "unchecked", "wired", "closed", "not-a-venue")
# Words that tell no cinema from another.
GENERIC = frozenset("a and art arts at centre center cinema cinemas club community de film films house london lux luxe "
                    "of picture pictures screen the theatre theater".split())


class Unusable(Exception):
    """The input cannot be judged: the run fails rather than report nothing new."""


@dataclass(frozen=True)
class Cinema:
    osm: str            # "way/1455418595", its page on openstreetmap.org
    name: str
    lat: float
    lon: float
    address: str
    website: str


@dataclass(frozen=True)
class Venue:
    name: str
    lat: float
    lon: float


@dataclass(frozen=True)
class Review:
    name: str
    status: str
    why: str


# ── Reading ─────────────────────────────────────────────────────────────────
def osm_path(feature_id: str) -> str:
    """osmium's feature id as openstreetmap.org's path. An area's number is its way's doubled, or its relation's
    doubled plus one."""
    kind, number = feature_id[0], int(feature_id[1:])
    if kind == "a":
        return f"{'relation' if number % 2 else 'way'}/{number // 2}"
    return f"{ {'n': 'node', 'w': 'way', 'r': 'relation'}[kind]}/{number}"


def positions(coordinates: Sequence[Any]) -> Iterator[Sequence[float]]:
    """Every [lon, lat] of a GeoJSON geometry, however deep it nests them."""
    if isinstance(coordinates[0], (int, float)):
        yield coordinates
        return
    for part in coordinates:
        yield from positions(part)


def address_of(tags: Mapping[str, str]) -> str:
    """The address as data/uk/venues.json writes one: "1 High Street, Ayr KA7 1AA"."""
    street = " ".join(filter(None, (tags.get("addr:housenumber"), tags.get("addr:street"))))
    town = " ".join(filter(None, (tags.get("addr:city"), tags.get("addr:postcode"))))
    return ", ".join(filter(None, (street, town)))


def is_open_to_the_public(tags: Mapping[str, str]) -> bool:
    return tags.get("access") not in ("private", "no") and not any(k.startswith("abandoned:") for k in tags)


def cinema_of(feature: Mapping[str, Any]) -> Optional[Cinema]:
    """The named, public cinema a feature maps, or None."""
    tags: Mapping[str, str] = feature["properties"]
    if tags.get("amenity") != "cinema" or not tags.get("name") or not is_open_to_the_public(tags):
        return None
    points = list(positions(feature["geometry"]["coordinates"]))
    return Cinema(osm_path(feature["id"]), tags["name"],
                  round(sum(p[1] for p in points) / len(points), 5), round(sum(p[0] for p in points) / len(points), 5),
                  address_of(tags), tags.get("website") or tags.get("contact:website") or "")


def cinemas_of(lines: Iterable[str]) -> list[Cinema]:
    """The cinemas of GeoJSON-sequence lines, each once: a building comes both as its outline and as its area."""
    found = {c.osm: c for c in (cinema_of(json.loads(line)) for line in lines if line.strip()) if c}
    if len(found) < FEWEST_CINEMAS:
        raise Unusable(f"only {len(found)} named cinemas in the extracts, expected at least {FEWEST_CINEMAS}: "
                       "a truncated download or a failed filter")
    return list(found.values())


def is_review(row: Sequence[str]) -> bool:
    return len(row) == 4 and row[2] in STATUSES and bool(row[3].strip())


def reviews_of(text: str) -> dict[str, Review]:
    """reviewed.tsv: osm, name, status, why."""
    rows = [line.split("\t") for line in text.splitlines() if line and not line.startswith("#")]
    bad = [row for row in rows if not is_review(row)]
    if bad:
        raise Unusable(f"reviewed.tsv rows not `osm, name, {'|'.join(STATUSES)}, why`: {bad}")
    if len({row[0] for row in rows}) < len(rows):
        raise Unusable("reviewed.tsv judges one cinema twice")
    return {osm: Review(name, status, why) for osm, name, status, why in rows}


# ── Deciding ────────────────────────────────────────────────────────────────
def kilometres(a: Cinema, b: Venue) -> float:
    p1, p2 = math.radians(a.lat), math.radians(b.lat)
    h = (math.sin((p2 - p1) / 2) ** 2
         + math.cos(p1) * math.cos(p2) * math.sin(math.radians(b.lon - a.lon) / 2) ** 2)
    return 2 * 6371.0 * math.asin(math.sqrt(h))


def telling_words(name: str) -> frozenset[str]:
    """The words of a name that tell it from another cinema's."""
    plain = unicodedata.normalize("NFKD", name).encode("ascii", "ignore").decode().lower().replace("'", "")
    return frozenset(re.findall(r"[a-z0-9]+", plain)) - GENERIC


def is_ours(cinema: Cinema, venues: Iterable[Venue]) -> bool:
    """One of our venues is at its place, or near it under a shared telling word (or it has none: "Arts Centre
    Cinema"). So a second branch of a chain within SAME_NAME_KM of the first goes unseen."""
    words = telling_words(cinema.name)
    near = [(km, v) for v in venues for km in (kilometres(cinema, v),) if km <= SAME_NAME_KM]
    return any(km <= SAME_PLACE_KM or not words or words & telling_words(v.name) for km, v in near)


def unlisted(cinemas: Iterable[Cinema], venues: Sequence[Venue]) -> list[Cinema]:
    return sorted((c for c in cinemas if not is_ours(c, venues)), key=lambda c: (c.name, c.osm))


def judged(cinemas: Iterable[Cinema], reviews: Mapping[str, Review], status: str) -> list[Cinema]:
    return [c for c in cinemas if c.osm in reviews and reviews[c.osm].status == status]


# ── Reporting ───────────────────────────────────────────────────────────────
def line_of(cinema: Cinema) -> str:
    return (f"- **{cinema.name}** — {cinema.address or 'no address mapped'} ({cinema.lat}, {cinema.lon}) — "
            f"{cinema.website or 'no website mapped'} — https://www.openstreetmap.org/{cinema.osm}")


def section(title: str, cinemas: Sequence[Cinema]) -> list[str]:
    return [f"### {len(cinemas)} {title}", *(map(line_of, cinemas) if cinemas else ["- _none_"]), ""]


def render(new: Sequence[Cinema], to_wire: Sequence[Cinema], unchecked: Sequence[Cinema]) -> str:
    return "\n".join([
        *section("new: judge each as a row of `scripts/discover-cinemas/reviewed.tsv`", new),
        *section("open and waiting for a scraper (`to-wire`)", to_wire),
        *section("not looked into yet (`unchecked`)", unchecked),
        "_Data © OpenStreetMap contributors, ODbL._", ""])


def main(argv: Optional[list[str]] = None, files: Optional[tool_files.Files] = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("extracts", nargs="+", help="osmium's GeoJSON sequences of amenity=cinema")
    parser.add_argument("--report-path", required=True, help="where the markdown report goes")
    args = parser.parse_args(argv)
    files = files or tool_files.Files.here()
    try:
        cinemas = cinemas_of(line for path in args.extracts for line in files.read_text(path).splitlines())
        reviews = reviews_of(files.read_text(REVIEWED))
    except Unusable as why:
        print(f"::error::{why}", file=sys.stderr)
        return 1
    venues = [Venue(v["displayName"], v["lat"], v["lon"]) for v in json.loads(files.read_text(VENUES))]
    candidates = unlisted(cinemas, venues)
    new = [c for c in candidates if c.osm not in reviews]
    report = render(new, judged(candidates, reviews, "to-wire"), judged(candidates, reviews, "unchecked"))
    files.write_text(args.report_path, report)
    print(report)
    if not new:
        return 0
    print(f"::warning::{len(new)} UK cinema(s) on OpenStreetMap that we neither list nor have reviewed: "
          + ", ".join(c.name for c in new))
    return FOUND_NEW


if __name__ == "__main__":
    raise SystemExit(main())
