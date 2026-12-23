#!/usr/bin/env python3
"""THE SCRAPE CYCLE OF A COUNTRY, AND HOW LONG ITS TITLE FAMILIES TAKE TO GO QUIET (scripts/scrape-cycle).

    scrape_cycle.py <cc>... [--cycle-hours H] [--settle-days D] [--dump FILE | --from FILE]

For each country, from the LOCAL prod mirror (read-only, after scripts/local-mirror/freshness):

  CYCLE   the configured scrape window (KINOWO_SCRAPE_FRESHNESS_MINUTES in the worker's overlay,
          infra/kubernetes/worker/overlays/<cc>/patch.yaml, put there by infra/bin/fetch-gitops; 60 min when the
          overlay sets none) beside the measured one: the age of
          every venue's last scrape (cinema_scrapes.scrapedAt) at the newest scrape, its quantiles over the venues
          scraped within 3 windows (the live ones; a live venue's age is spread over its cycle, so p95 ~ the cycle),
          and how many venues are older (dead or parked);
  QUIET   for every first arrival of a listing (identity_history `listing` with no `before`) after the first
          `--settle-days` (default 2: the history's first days are its backfill), the time until its title family --
          its raw title folded (case, accents, punctuation aside) -- has had no arrival for one cycle (`--cycle-hours`,
          default the configured window): the delay a decision that waits for a quiet population (a held take, a seal
          after a scrape cycle) would add to it. p50, p90, p99, and the arrivals whose family was still not quiet at the
          newest arrival.

The family here is the folded raw title, coarser than the resolver's family index (it ignores years and directors) and
finer than what a sibling rule may read (other titles of the same work): a first estimate, said so in the output.

`--dump FILE` keeps what was read (JSON), `--from FILE` prints from it, reading nothing. Tests: scrape_cycle_test.py.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import sys
import unicodedata
from collections import defaultdict
from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import dataclass
from typing import cast

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
from seams.tool_files import Files  # noqa: E402

Run = Callable[[list[str]], tuple[int, str]]
Json = dict[str, object]

HOUR = 3600.0
DEFAULT_WINDOW_MINUTES = 60
LIVE_WINDOWS = 3
OVERLAY = "infra/kubernetes/worker/overlays/{cc}/patch.yaml"
WINDOW_KEY = re.compile(r'KINOWO_SCRAPE_FRESHNESS_MINUTES:\s*"?(\d+)"?')

# One read per country: every venue's last scrape and every first arrival, as epoch seconds.
READ_SCRIPT = """
const venues = db.cinema_scrapes.find({scrapedAt: {$type: "date"}}, {scrapedAt: 1}).toArray()
  .map(d => d.scrapedAt.getTime() / 1000);
const arrivals = db.identity_history.find({kind: "listing", before: null}, {at: 1, "after.rawTitle": 1}).toArray()
  .map(d => [(d.after && d.after.rawTitle) || "", d.at.getTime() / 1000]);
print(JSON.stringify({venues: venues, arrivals: arrivals}));
"""


@dataclass(frozen=True)
class Quantiles:
    count: int
    p50: float
    p90: float
    p95: float
    p99: float


@dataclass(frozen=True)
class Quiet:
    hours: tuple[float, ...]   # each counted arrival's delay, in hours, sorted
    unsettled: int

    @property
    def delays(self) -> Quantiles:
        return quantiles(self.hours)


def quantiles(values: Iterable[float]) -> Quantiles:
    ordered = sorted(values)
    if not ordered:
        return Quantiles(0, float("nan"), float("nan"), float("nan"), float("nan"))

    def at(share: float) -> float:
        return ordered[int(share * (len(ordered) - 1))]
    return Quantiles(len(ordered), at(0.5), at(0.9), at(0.95), at(0.99))


def configured_window_minutes(overlay_text: str) -> int:
    """The overlay's scrape window, the worker's default when it sets none."""
    found = WINDOW_KEY.search(overlay_text)
    return int(found.group(1)) if found else DEFAULT_WINDOW_MINUTES


MISSING_OVERLAY = "no {path}: run infra/bin/fetch-gitops (the manifests live in movies-gitops), or pass --cycle-hours"


def venue_ages_hours(scraped_at: Sequence[float]) -> list[float]:
    """Each venue's scrape age at the newest scrape."""
    if not scraped_at:
        return []
    newest = max(scraped_at)
    return [(newest - at) / HOUR for at in scraped_at]


def family_key(raw_title: str) -> str:
    folded = unicodedata.normalize("NFKD", raw_title).casefold()
    return "".join(c for c in folded if c.isalnum())


def quiet_delays(arrivals: Sequence[tuple[str, float]], cycle_hours: float, settle_days: float) -> Quiet:
    """For each arrival after the settling days, the hours until its family had no arrival for one cycle: a chain of
    arrivals each within a cycle of the one before goes quiet one cycle after its last."""
    if not arrivals:
        return Quiet((), 0)
    cycle = cycle_hours * HOUR
    first = min(at for _, at in arrivals) + settle_days * 24 * HOUR
    newest = max(at for _, at in arrivals)
    families: dict[str, list[float]] = defaultdict(list)
    for title, at in arrivals:
        families[family_key(title)].append(at)
    chains = [_chain_delays(chain, cycle, first, newest) for times in families.values() for chain in _chains(sorted(times), cycle)]
    return Quiet(tuple(sorted(hours for delays, _ in chains for hours in delays)), sum(unsettled for _, unsettled in chains))


def _chain_delays(chain: Sequence[float], cycle: float, first: float, newest: float) -> tuple[list[float], int]:
    """One chain's counted arrivals: their delays when the chain went quiet before the newest arrival, else their count
    as not yet quiet."""
    quiet_at = chain[-1] + cycle
    counted = [at for at in chain if at >= first]
    if quiet_at > newest:
        return [], len(counted)
    return [(quiet_at - at) / HOUR for at in counted], 0


def _chains(times: Sequence[float], cycle: float) -> list[list[float]]:
    chains: list[list[float]] = []
    for at in times:
        if chains and at - chains[-1][-1] < cycle:
            chains[-1].append(at)
        else:
            chains.append([at])
    return chains


def render(cc: str, window_minutes: int, cycle_hours: float, raw: Mapping[str, object], settle_days: float) -> str:
    venues = [v for v in map(_number, _list(raw.get("venues"))) if v is not None]
    arrivals = [arrival for arrival in map(_arrival, _list(raw.get("arrivals"))) if arrival is not None]
    ages = venue_ages_hours(venues)
    live_bound = LIVE_WINDOWS * window_minutes / 60
    live = quantiles(age for age in ages if age <= live_bound)
    quiet = quiet_delays(arrivals, cycle_hours, settle_days)
    q = quiet.delays
    return "\n".join([
        f"{cc}  CYCLE  configured {window_minutes / 60:.1f} h; live venues {live.count} of {len(ages)}"
        f" (scraped within {live_bound:.0f} h), age p50 {live.p50:.1f} h p90 {live.p90:.1f} h p95 {live.p95:.1f} h"
        f" p99 {live.p99:.1f} h; older {len(ages) - live.count}",
        f"{cc}  QUIET  one cycle of {cycle_hours:.1f} h after a family's last arrival: {q.count} arrivals, delay"
        f" p50 {q.p50:.1f} h p90 {q.p90:.1f} h p99 {q.p99:.1f} h; not yet quiet {quiet.unsettled}"
        " (family = folded raw title)",
    ]) + "\n"


def _list(value: object) -> list[object]:
    return cast(list[object], value) if isinstance(value, list) else []


def _number(value: object) -> float | None:
    return float(value) if isinstance(value, (int, float)) else None


def _arrival(value: object) -> tuple[str, float] | None:
    """A `[raw title, epoch seconds]` pair as the mirror read prints it; anything else is skipped."""
    pair = _list(value)
    at = _number(pair[1]) if len(pair) == 2 else None
    return (pair[0], at) if at is not None and isinstance(pair[0], str) else None


def read_country(cc: str, run: Run, mirror_url: Callable[[str], str]) -> Json:
    code, out = run(["mongosh", "--quiet", mirror_url(cc), "--eval", READ_SCRIPT])
    if code != 0:
        raise RuntimeError(f"{cc}: the mirror read failed: {out.strip()[:400]}")
    return json.loads(out.strip().splitlines()[-1])


def parse_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=(__doc__ or "").split("\n")[0])
    parser.add_argument("countries", nargs="+")
    parser.add_argument("--cycle-hours", type=float, help="the quiet span (default: each country's configured window)")
    parser.add_argument("--settle-days", type=float, default=2.0)
    parser.add_argument("--dump", help="keep what was read in FILE (JSON)")
    parser.add_argument("--from", dest="source", help="print from a --dump FILE, reading nothing")
    args = parser.parse_args(argv)
    args.countries = [cc.lower() for cc in args.countries]
    return args


def main(argv: list[str], run: Run, files: Files, repo: str, mirror_url: Callable[[str], str]) -> int:
    args = parse_args(argv)
    try:
        read: dict[str, Json] = (json.loads(files.read_text(args.source)) if args.source
                                 else {cc: read_country(cc, run, mirror_url) for cc in args.countries})
    except RuntimeError as failed:
        sys.stderr.write(f"{failed}\n")
        return 1
    if args.dump and not args.source:
        files.write_text(args.dump, json.dumps(read))
    for cc in args.countries:
        overlay = os.path.join(repo, OVERLAY.format(cc=cc))
        if files.disk.kind(overlay) != "file":
            sys.stderr.write(MISSING_OVERLAY.format(path=overlay) + "\n")
            return 2
        window = configured_window_minutes(files.read_text(overlay))
        cycle = args.cycle_hours if args.cycle_hours is not None else window / 60
        sys.stdout.write(render(cc, window, cycle, read.get(cc, {}), args.settle_days))
    return 0


if __name__ == "__main__":
    import flip_timeline_outside as outside
    import tool_process
    from processes import machine
    environment = machine.environment()
    sys.exit(main(sys.argv[1:], outside.process_run(tool_process.SubprocessRunner(), environment), Files.here(), os.path.dirname(HERE),
                  lambda cc: outside.mirror_url(cc, environment)))
