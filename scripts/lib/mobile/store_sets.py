"""A run's CANDIDATE SETS for the store-image picker (scripts/store_images.py): with STORE_SETS=<dir> in its
environment a store-screenshot driver writes each city's screens as one set of its own,
`<dir>/<locale>/<class>/<slug>/001.png…`, instead of appending them to the locale's candidates/ dir.

A set is finished by its set.json, written last: a city that failed half way has none, is no set, and the next city in
the ranking takes its place. A rerun over the same directory keeps the finished sets and shoots only what is missing."""
from __future__ import annotations

import os
from typing import Callable, List, Tuple

from mobile.store_screenshots_common import COUNTRY, Died, Store, ranked, run_worker, tally, worker_slice

SETS_ENV = "STORE_SETS"
SET_FILE = "set.json"
# How many cities past the asked-for number a country may fall back on
SPARE_CITIES = 5
# <locale> <city> <directory, "" for the candidates one> <first file number, 0 for the next free one>
Capture = Callable[[str, str, str, int], None]


def run_cities(store: Store, w: int, k: int, n: int, offset: int, capture: Capture) -> None:
    """One worker's cities: a set each under STORE_SETS, else appended to the candidates dirs."""
    root = store.env.get(SETS_ENV)
    if not root:
        run_worker(store, w, k, n, offset, lambda locale, name: capture(locale, name, "", 0))
        return
    for country in worker_slice(store.countries, k, w):
        shoot_sets(store, root, country, n, offset, capture)


def shoot_sets(store: Store, root: str, country: str, n: int, offset: int, capture: Capture) -> None:
    """`n` sets of one country, a failed city's place taken by the next one ranked."""
    locale = COUNTRY[country].locale
    folder = os.path.join(root, locale, store.shot_class)
    tried: List[str] = []
    failed: List[str] = []
    cities = [row for row in ranked(store, country, n + SPARE_CITIES, offset) if row[0] > 0]
    for rank, city in enumerate(cities, start=offset):
        if len(tried) - len(failed) == n:
            break
        tried.append(city[2])
        if not shot_set(store, os.path.join(folder, city[1]), rank, city, capture):
            failed.append(city[2])
    tally(store.output, locale, tried, failed, f"sets → {folder}")


def shot_set(store: Store, directory: str, rank: int, city: Tuple[int, str, str], capture: Capture) -> bool:
    """Whether the city's set is there: finished by an earlier run, or captured now and marked finished."""
    films, slug, name = city
    marker = os.path.join(directory, SET_FILE)
    if store.edge.existing([marker]):
        return True
    locale = os.path.basename(os.path.dirname(os.path.dirname(directory)))
    try:
        capture(locale, name, directory, 1)
    except Died:
        store.output.warn(f"{locale}: {name} failed — the next city takes its place")
        return False
    store.edge.write_json(marker, {"city": name, "slug": slug, "films": films, "rank": rank})
    return True
