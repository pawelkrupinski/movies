#!/usr/bin/env python3
"""Keep data/uk/venues.json in step with the roster, and read each venue's TOWN out of its postal address.

A UK venue is a row of data/uk/roster.json plus a row here, entered by hand off the venue's own site or its
OpenStreetMap entry (scripts/discover-cinemas/ prints both for a cinema it finds): `cinemaObject`, `address`,
`lat` and `lon`. This tool writes the rest: the `displayName` (models.VenueTowns is keyed on it, so a rename in
roster.json must move it here), the `town`, and the order; it forgets a venue the roster dropped, and refuses a
roster venue with no row, which would be on no page. It asks the network nothing: the addresses were harvested from
flicks.co.uk until the owner retired it (2026-12-03, docs/scrape-source-policy.md).

The town is the last address line before the postcode. That rule is not guessed: `town_of` is checked against
Cineworld's OWN `city` field (postal_towns_test.py, which fails if agreement drops).

Usage:  python3 data/uk/scripts/postal_towns.py
"""
from __future__ import annotations

import json
import pathlib
import re
import sys
from typing import Any

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
import uk_roster  # noqa: E402

ROOT = pathlib.Path(__file__).resolve().parents[3]
VENUES = ROOT / "data" / "uk" / "venues.json"

Row = dict[str, Any]

# A UK postcode at the end of an address line: "NR1 1XA", "AB24 5EN", "W1D 7DH".
# A UK postcode. The inward half is written loosely enough in this corpus that
# the textbook \d[A-Z]{2} misses real ones — "CV1 38AZ" and "B72 1Q" are both in
# the roster — and a postcode left unmatched is worse than one matched loosely:
# the whole tail then reads as the town, which is how "Coventry CV1 38AZ" became
# a town name.
POSTCODE = re.compile(r"\s*\b[A-Z]{1,2}\d[A-Z\d]?\s+\d{1,2}[A-Z]{1,2}\b\s*")

# Street words, for the one shape where a town rides on the end of an address
# line with no comma in front of it: "5A High Street Tisbury, SP3 6LD".
STREET = re.compile(
    r"\b(?:Street|Road|Avenue|Lane|Way|Place|Square|Drive|Close|Terrace|Row|Hill|Parade)\b\s+",
    re.I)

# A postcode can be attached to the COUNTY instead of the town — "Bridge Road,
# Haslemere, Surrey GU27 2AS" — which the postcode rule alone reads as "Surrey".
# Nothing in the shape of the string distinguishes that from "Norwich NR1 1XA",
# so the counties are named. Ceremonial counties plus the postal counties that
# actually turn up in the roster; a name that is BOTH a county and the town we
# want (Durham, Lincoln) is deliberately absent, since the town is the answer
# there anyway.
COUNTIES = frozenset(x.lower() for x in [
    "Aberdeenshire", "Angus", "Argyll", "Ayrshire", "Bedfordshire", "Berkshire", "Buckinghamshire",
    "Cambridgeshire", "Cheshire", "Clackmannanshire", "Clwyd", "Cornwall", "Cumbria", "Derbyshire",
    "Devon", "Dorset", "Dumfriesshire", "Dyfed", "East Riding of Yorkshire", "East Sussex", "Essex", "Fife",
    "Gloucestershire", "Greater Manchester", "Gwent", "Gwynedd", "Hampshire",
    "Herefordshire", "Hertfordshire", "Kent", "Lanarkshire", "Lancashire",
    "Leicestershire", "Lincolnshire", "Merseyside", "Middlesex", "Midlothian",
    "Norfolk", "Northamptonshire", "Northumberland", "North Yorkshire",
    "Nottinghamshire", "Oxfordshire", "Perthshire", "Powys", "Renfrewshire",
    "Shropshire", "Somerset", "South Yorkshire", "Staffordshire", "Stirlingshire",
    "Suffolk", "Surrey", "Tayside", "Tyne and Wear", "Warwickshire", "West Lothian",
    "West Midlands", "West Sussex", "West Yorkshire", "Wiltshire", "Worcestershire",
    "Wirral",
    # The island groups fill the same slot: "Kenneth Street, Stornoway, Isle of
    # Lewis HS1 2DS" is Stornoway, and every island venue in the roster is
    # written this way. "Okney" is Flicks' own misspelling of Orkney, which the
    # display name in roster.json carries too — spelled as harvested, because
    # this list has to match what the address actually says.
    "Isle of Bute", "Isle of Lewis", "Isle of Man", "Isle of Wight", "Okney Islands",
    "Orkney Islands", "Shetland Islands", "Western Isles",
])


def town_of(address: str) -> str:
    """The town in a UK address: whatever the POSTCODE is attached to.

    Not simply the last part. UK addresses run smallest-first, but they end
    three different ways, and only the postcode marks the town in all of them:

        Riverside, Wherry Road, Norwich NR1 1XA          -> the town carries it
        …, Links Road, AB24 5EN, Aberdeen                -> it sits before the town
        …, Speke Road, L24 8QB, Speke, Merseyside        -> and the COUNTY trails

    So: find the postcode, and take the town off the part holding it, or off the
    part after it when it stands alone. Reading the last part instead answers
    "Merseyside" to the third — which is how this rule was found, against
    Cineworld's own `city` field (see postal_towns_test.py).
    """
    parts = [p.strip() for p in address.split(",") if p.strip()]
    if not parts:
        return ""

    chosen = len(parts) - 1                               # no postcode: the last part
    for i, part in enumerate(parts):
        if not POSTCODE.search(part):
            continue
        stripped = POSTCODE.sub("", part).strip()
        if stripped:                                      # "Norwich NR1 1XA"
            parts[i], chosen = stripped, i
        elif i + 1 < len(parts):                          # "AB24 5EN, Aberdeen"
            chosen = i + 1
        elif i:                                           # "London, WC2H 7NA"
            chosen = i - 1
        else:
            return ""
        break

    # A county or an island group is never the answer; the town is in front of
    # it. Walk, rather than step once, because both can trail at once.
    while chosen > 0 and _county_key(_tidy(parts[chosen])) in COUNTIES:
        chosen -= 1
    town = _clean(_tidy(parts[chosen])).rstrip(".")
    # An address written in capitals gives its town in capitals ("ALLOA").
    return _uncapitalise(town) if town.isupper() else town


# The words a town name keeps lower-case inside it: Newcastle-upon-Tyne,
# Stratford-upon-Avon, Bishop's Stortford's apostrophe aside.
_SMALL_WORDS = {"upon", "on", "under", "in", "by", "the", "le", "next", "and", "super"}


def _uncapitalise(town: str) -> str:
    """"NEWCASTLE-UPON-TYNE" as a town writes itself: "Newcastle-upon-Tyne"."""
    words = re.split(r"([\s-]+)", town.lower())
    return "".join(w if i and w in _SMALL_WORDS else w[:1].upper() + w[1:] for i, w in enumerate(words))


def _county_key(part: str) -> str:
    """How a part is looked up in COUNTIES: lower-cased, with the "&" an address
    writes for "and" ("Tyne & Wear") spelled out."""
    return re.sub(r"\s*&\s*", " and ", part).lower()


def _tidy(town: str) -> str:
    """Drop the "County" a couple of addresses wrap the town in — "Durham
    County DH1 1WA" is Durham, and the county is not where you go."""
    return re.sub(r"^County\s+|\s+County$", "", town).strip()


def _clean(town: str) -> str:
    """The last two things between a chosen part and a town name.

    Both are missing-comma shapes, where the walk over parts cannot help because
    what should be two parts arrived as one:

        18-24 Park Avenue, Whitley Bay Tyne & Wear NE26 1DG   -> Whitley Bay
        5A High Street Tisbury, SP3 6LD                       -> Tisbury

    The second only fires on a part that opens with a house number, because that
    is what marks it as an address line rather than a town — without it the rule
    would take "Bury St Edmunds" apart.
    """
    for county in COUNTIES:
        # Word by word, and tolerant of "&" for "and" ("Tyne & Wear"), so the cut
        # lands on a word boundary rather than on a character count the
        # substitution would get wrong by the two characters "and" saves.
        words = [r"(?:and|&)" if w == "and" else re.escape(w) for w in county.split()]
        cut = re.sub(r"\s+" + r"\s+".join(words) + r"$", "", town, flags=re.I)
        if cut != town and cut.strip():
            town = cut.strip()
            break
    if re.match(r"^\d+[A-Za-z]?\s", town):
        tail = STREET.split(town)[-1].strip()
        if tail and tail != town:
            return tail
    return town


def synced(rows: list[Row], names: dict[str, str]) -> tuple[list[Row], list[str]]:
    """venues.json's rows as the roster's `names` (object -> display name) want them, by object name, and the roster
    venues that have no row."""
    kept = [{**row, "displayName": names[row["cinemaObject"]], "town": town_of(row["address"])}
            for row in rows if row["cinemaObject"] in names]
    missing = sorted(set(names) - {row["cinemaObject"] for row in kept})
    return sorted(kept, key=lambda row: row["cinemaObject"]), missing


def main() -> int:
    names = {venue["object"]: venue["displayName"] for venue in uk_roster.venues(uk_roster.load())}
    rows, missing = synced(json.loads(VENUES.read_text(encoding="utf-8")), names)
    if missing:
        print(f"roster venues with no row in {VENUES.relative_to(ROOT)} (add cinemaObject, address, lat and lon by "
              f"hand): {missing}", file=sys.stderr)
        return 1
    VENUES.write_text(json.dumps(rows, indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
    print(f"wrote {VENUES.relative_to(ROOT)}: {len(rows)} venues", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
