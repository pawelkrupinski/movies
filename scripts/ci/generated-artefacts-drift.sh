#!/usr/bin/env bash
# Purpose: Regenerate every checked-in generated artefact from its source, and fail if that changes anything
#
# Regenerate every checked-in GENERATED artefact from its source, and fail if that changes
# anything: the committed output has drifted from what its generator makes today.
#
# The roster reaches the apps through a chain of generators, each checked in as its output:
#
#   the Polish venues' annotations in models/*Cinemas.scala ("// Biecz — filmweb 2315")
#     → data/pl/scripts/build_venue_towns.py  → data/pl/venues.json
#     → data/pl/scripts/build_pages.py        → data/pl/pages.json
#     → data/pl/scripts/generate_polish_pages.py → generated/pl-pages/*.tsv + the apps' City lists
#   data/{uk,pl}/venues.json → data/scripts/generate_venue_towns.py → generated/venue-towns.tsv
#   data/us/venues.json + towns.json → data/us/scripts/build_pages.py → data/us/pages.json
#   data/uk/venues.json + towns.json → data/uk/scripts/build_pages.py → data/uk/pages.json
#     → data/uk/scripts/generate_roster.py (+ data/uk/roster.json) → generated/uk-roster,
#       generated/uk-sources, generated/uk-pages + the apps' City lists
#   every country's pages.json → data/scripts/generate_slug_index.py → generated/slug-index/
#   data/germany/venues.json + city-coords.json → data/germany/scripts/build_pages.py → data/germany/pages.json
#   data/spain/town-coords.json → data/spain/scripts/build_pages.py   → data/spain/pages.json
#   data/germany, data/spain → their generate_roster.py              → generated/de-roster/, generated/es-roster/
#   data/us → data/us/scripts/generate_roster.py                     → generated/us-roster/*.tsv
#   data/germany/venue-sources.json (less feed-mirrors.json) → data/germany/scripts/generate_sources.py → generated/de-sources/feeds.tsv
#   data/spain/{taquilla,artesiete}.json → data/spain/scripts/generate_own_sources.py → generated/es-own-sources/
#
# An edit to any link that skips the regeneration below it compiles, passes every spec that
# reads the stale output, and ships a roster that disagrees with itself. (The catalog seeds
# the apps boot from are the next link; CatalogSeedSpec guards those in the unit run.)
#
# Only the offline steps run here. The UK's venues.json is entered by hand
# (data/uk/scripts/postal_towns.py keeps it in step with the roster) and is an input, not an output. GeoNames' Polish gazetteer is fetched
# because build_venue_towns.py validates town names and build_pages.py reads coordinates
# from it; it is deleted again afterwards and never committed.
#
# Locally:  scripts/ci/generated-artefacts-drift.sh   (then commit what it rewrote)
#
# A DIRTY WORKING TREE IS FINE: drift is what the generators CHANGE, not what differs from HEAD.
# The tree's state is fingerprinted before they run and compared after, so the pre-push hook
# (scripts/hooks/pre-push) can run this over a tree with unrelated edits in it. In CI the tree
# starts clean and the two readings are the same thing.
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"

# The generators import each other (data/us/scripts), and CPython would drop __pycache__/
# next to them — untracked files the drift check below would then report as drift.
export PYTHONDONTWRITEBYTECODE=1

geonames=data/pl/geonames

# "<path> <blob id>" for every file that differs from HEAD or is untracked (GeoNames excluded).
tree_state() {
    git status --porcelain=v1 -z --untracked-files=all -- . ":(exclude)$geonames" | tr '\0' '\n' \
        | sed -n 's/^.. //p' | LC_ALL=C sort -u | while IFS= read -r path; do
            if [ -f "$path" ]; then echo "$path $(git hash-object -- "$path")"; else echo "$path deleted"; fi
        done
}
before=$(tree_state)
fetched_geonames=false
# GEONAMES_CACHE (optional): a directory to keep PL.txt in between runs. The pre-push hook sets
# it, so only its first drift check pays the download; CI leaves it unset and fetches fresh.
if [ ! -f "$geonames/PL.txt" ]; then
    mkdir -p "$geonames"
    if [ -n "${GEONAMES_CACHE:-}" ] && [ -f "$GEONAMES_CACHE/PL.txt" ]; then
        cp "$GEONAMES_CACHE/PL.txt" "$geonames/PL.txt"
    else
        curl -fsSL --retry 5 --retry-all-errors --connect-timeout 20 --max-time 300 \
            https://download.geonames.org/export/dump/PL.zip -o "$geonames/PL.zip"
        unzip -oq "$geonames/PL.zip" -d "$geonames"
        if [ -n "${GEONAMES_CACHE:-}" ]; then
            mkdir -p "$GEONAMES_CACHE" && cp "$geonames/PL.txt" "$GEONAMES_CACHE/PL.txt"
        fi
    fi
    fetched_geonames=true
fi
cleanup() { if [ "$fetched_geonames" = true ]; then rm -rf "$geonames"; fi; }
trap cleanup EXIT

python3 data/pl/scripts/build_venue_towns.py
python3 data/pl/scripts/build_pages.py
python3 data/pl/scripts/generate_polish_pages.py
python3 data/scripts/generate_venue_towns.py
python3 data/us/scripts/build_pages.py
python3 data/us/scripts/generate_roster.py
python3 data/germany/scripts/build_pages.py
python3 data/germany/scripts/generate_roster.py
python3 data/germany/scripts/generate_sources.py
python3 data/spain/scripts/build_pages.py
python3 data/spain/scripts/generate_roster.py
python3 data/spain/scripts/generate_own_sources.py
python3 data/uk/scripts/build_pages.py
python3 data/uk/scripts/generate_roster.py
# Last of all: every country's other slugs and the front door's, off every pages.json above.
python3 data/scripts/generate_slug_index.py

drift=$(diff <(printf '%s\n' "$before") <(tree_state) | sed -n 's/^[<>] \(.*\) [^ ]*$/\1/p' | LC_ALL=C sort -u || true)
if [ -n "$drift" ]; then
    echo "::error::Generated artefacts are stale — their generators rewrote them. Run scripts/ci/generated-artefacts-drift.sh and commit the result:"
    echo "$drift"
    # shellcheck disable=SC2086 # one path per line, none with spaces
    git --no-pager diff --stat -- $drift
    # shellcheck disable=SC2086
    git --no-pager diff -- $drift | head -200
    exit 1
fi
echo "Every generated artefact matches what its generator makes."
