#!/usr/bin/env python3
"""THE IDENTITY PRECISION SAMPLE: an unbiased estimate of how many SERVED showtimes sit on a wrong film.

The judgements file (test/resources/fixtures/identity-judgements.tsv) is biased toward suspects -- a take is judged
because something flagged it -- so the share judged wrong says nothing of the corpus. This draws a random sample of
the takes prod SERVES now, with probability proportional to their upcoming showtimes, so that the share of showtimes
on wrong films is estimated without bias once every sampled take is judged.

    scripts/identity-precision-sample sample   [--countries pl,uk] [--n 150] [--seed S] [--out DIR] [--now ISO]
                                               [--unit showtimes|billing]
    scripts/identity-precision-sample estimate [--out DIR] [--judgements TSV] [--countries ...]

`sample` exports each country's served takes from the LOCAL prod mirror (mongodb://127.0.0.1:28017, read-only, after
scripts/local-mirror/freshness) with scripts/identity-precision-export.js -- one take is (venue, raw title, TMDB film),
its weight the upcoming showtimes of the screenings it serves -- and writes, under --out (default
~/.cache/movies-precision/<today>):
  population-<cc>.jsonl  every served take, as exported
  sample-<cc>.tsv        the sampled takes: draw order, showtimes, inclusion probability, certainty, the verdict the
                         judgements give now, and the billing beside the TMDB record (the evidence)
  sample.json            the seed, n, the moment and each country's population size and total showtimes
`estimate` reads the samples back with the judgements as they stand NOW (label_of: a venue's row over "*"'s, a film is
wrong where another of its database is judged right) and prints, per country and overall, the share of upcoming
showtimes on wrong films (95% CI) and the per-take wrong rate, with how many sampled takes are still unjudged.

THE DESIGN. Randomised systematic PPS without replacement: a take whose showtimes reach the sampling interval
(total / n) is taken with certainty (its contribution is exact) and removed, until none does; the rest are shuffled
by the seed and n' of them drawn systematically from one random start, so each is drawn with probability exactly
pi = n' * showtimes / remaining total. The Horvitz-Thompson estimate of the wrong showtimes is then
sum(certain wrong showtimes) + (remaining total / n') * (wrong draws); its variance is approximated as with-
replacement sampling's (conservative for a shuffled systematic draw), the interval a Wilson score interval on the
drawn share. The per-take rate weights each draw by 1 / pi (a ratio estimate). Re-run monthly; a seed reproduces a draw
of the same population.

THE TAIL (--unit billing). The showtime-weighted draw is a blockbuster's: one wide release fills a country's screens,
so the rare titles where the resolver is least sure are almost never drawn (2026-11-13: 0 wrong in 750, nearly all of
them chain releases). `--unit billing` draws uniformly over BILLINGS -- a country's served (raw title, normalised as
the judgements key it, case aside; TMDB film) pairs -- and for each drawn billing one of its venues, uniformly. A
billing, not a take (venue, title, film), is the unit because a wide release is billed alike at hundreds of venues and
decided once: uniform by take is still ~98% chain releases in the US (83k takes, under 2k of films billed at <= 3
venues), while each billing is one decision, a one-venue retrospective as likely as Avatar. It estimates the share of
served billings on a wrong film (simple random sampling without replacement, a Wilson interval), not the share of
showtimes.
"""

import argparse
import datetime
import json
import math
import os
import random
import re
import sys
from typing import Any, Dict, List, Mapping, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [os.path.join(HERE, "ci"), os.path.join(HERE, "lib")]
from processes import machine  # noqa: E402
from mongo import mongo_local  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from identity_judgements import COUNTRIES, label_of, labels_by_country, normalise, read  # noqa: E402

EXPORT = os.path.join(HERE, "identity-precision-export.js")
JUDGEMENTS = os.path.join(HERE, "..", "test", "resources", "fixtures", "identity-judgements.tsv")
Z95 = 1.959964
Take = Dict[str, Any]
Row = Dict[str, Any]
LINE_BREAKS = re.compile("[\t\n\r\x0b\x0c\x1c-\x1e\x85\u2028\u2029]")
SAMPLE_COLUMNS = ("draw", "country", "venue", "rawTitle", "film", "showtimes", "inclusion", "certain", "verdict",
                  "recordTitle", "recordOriginalTitle", "recordYear", "recordRuntime", "recordDirectors",
                  "billedYear", "billedRuntime", "billedOriginalTitle", "billedDirectors", "billedIds", "basis",
                  "synopsis", "url")


# ── the draw ────────────────────────────────────────────────────────────────────────────────────

def draw(takes: List[Take], n: int, rng: random.Random) -> List[Tuple[Take, float, bool]]:
    """[(take, inclusion probability, certain)] of a randomised systematic PPS draw of n of `takes` (each a dict with
    "showtimes" > 0), without replacement: certainty takes first (pi = 1), then the systematic draws."""
    certain, rest, k, total = certainty_takes([t for t in takes if t["showtimes"] > 0], n)
    sure = [(t, 1.0, True) for t in certain]
    if not rest:
        return sure
    k = min(k, len(rest))
    return sure + [(t, k * t["showtimes"] / total, False) for t in systematic_picks(rest, k, total, rng)]


def certainty_takes(rest: List[Take], n: int) -> Tuple[List[Take], List[Take], int, int]:
    """(the takes certain to be drawn -- those whose showtimes alone reach their share of the n --, the takes left to draw
    from, how many of n are left to draw of them, their showtimes); nothing left to draw once n are certain or none remain."""
    certain: List[Take] = []
    while True:
        k = n - len(certain)
        total = sum(t["showtimes"] for t in rest)
        if k <= 0 or not rest:
            return certain, [], 0, total
        big = [t for t in rest if t["showtimes"] * k >= total]
        if not big:
            return certain, rest, k, total
        certain.extend(big)
        rest = [t for t in rest if t["showtimes"] * k < total]


def systematic_picks(rest: List[Take], k: int, total: int, rng: random.Random) -> List[Take]:
    """The k takes a randomised systematic pass over `rest` (shuffled) lands on, each by its showtimes."""
    rng.shuffle(rest)
    step = total / k
    start = rng.uniform(0, step)
    picks: List[Take] = []
    cumulative, i = 0.0, 0
    for t in rest:
        lo, cumulative = cumulative, cumulative + t["showtimes"]
        while i < k and lo <= start + i * step < cumulative:
            picks.append(t)
            i += 1
    return picks


def billings(takes: List[Take]) -> Dict[Tuple[str, Any], List[Take]]:
    """{(normalised lower-cased raw title, film): [its takes with upcoming showtimes]} -- the units of a billing draw."""
    units: Dict[Tuple[str, Any], List[Take]] = {}
    for t in takes:
        if t["showtimes"] > 0:
            units.setdefault((normalise(t["rawTitle"]).lower(), t["film"]), []).append(t)
    return units


def draw_billings(takes: List[Take], n: int, rng: random.Random) -> List[Tuple[Take, float, bool]]:
    """[(take, inclusion probability, False)] of a uniform draw of n billings without replacement, each represented by
    one of its takes drawn uniformly; the takes are ordered first, so the seed alone decides the draw."""
    units = billings(takes)
    keys = sorted(units)
    k = min(n, len(keys))
    picks = rng.sample(keys, k)
    def by_venue(t: Take) -> Tuple[str, str]:
        return (t["venue"], t["rawTitle"])
    return [(rng.choice(sorted(units[key], key=by_venue)), k / len(keys), False) for key in picks]


def estimate_billings(rows: List[Row], population_billings: int) -> Row:
    """A billing draw's estimate: the drawn share judged wrong, its Wilson interval, in estimate()'s shape (the pool
    weighs each country by its billings)."""
    judged = [r for r in rows if r["verdict"] in ("right", "wrong")]
    wrong = sum(1 for r in judged if r["verdict"] == "wrong")
    low, high = wilson(wrong, len(judged))
    share = wrong / len(judged) if judged else 0.0
    return {"share": share, "low": low, "high": high, "takeRate": share, "n": len(rows), "judged": len(judged),
            "wrong": wrong, "unjudged": len(rows) - len(judged), "_rest": population_billings, "_judged": len(judged),
            "_certainWrong": 0}


# ── the estimate ────────────────────────────────────────────────────────────────────────────────

def wilson(wrong: float, n: float) -> Tuple[float, float]:
    """The 95% Wilson score interval of a share wrong / n."""
    if n == 0:
        return (0.0, 1.0)
    p = wrong / n
    centre = (p + Z95 ** 2 / (2 * n)) / (1 + Z95 ** 2 / n)
    half = Z95 * math.sqrt(p * (1 - p) / n + Z95 ** 2 / (4 * n * n)) / (1 + Z95 ** 2 / n)
    return (max(0.0, centre - half), min(1.0, centre + half))


def estimate(rows: List[Row], population_showtimes: int) -> Row:
    """One country's (or the pool's) estimate from its sample rows (dicts with showtimes, inclusion, certain, verdict):
    {share, low, high, takeRate, judged, wrong, unjudged, n}. Unjudged draws are left out of the drawn share (a missing-
    at-random assumption, reported beside it); a certain take's showtimes count exactly."""
    certain = [r for r in rows if r["certain"]]
    judged = ruled([r for r in rows if not r["certain"]])
    certain_wrong = sum(r["showtimes"] for r in certain if is_wrong(r))
    wrong = count_wrong(judged)
    rest = population_showtimes - sum(r["showtimes"] for r in certain)
    p = wrong / len(judged) if judged else 0.0
    low, high = wilson(wrong, len(judged))
    return {"share": (certain_wrong + rest * p) / population_showtimes,
            "low": (certain_wrong + rest * low) / population_showtimes,
            "high": (certain_wrong + rest * high) / population_showtimes, "takeRate": take_rate(ruled(rows)),
            "n": len(rows), "judged": len(judged) + len(ruled(certain)),
            "wrong": wrong + count_wrong(certain), "unjudged": len(rows) - len(ruled(rows)),
            "_rest": rest, "_judged": len(judged), "_certainWrong": certain_wrong}


def ruled(rows: List[Row]) -> List[Row]:
    """The rows whose verdict is right or wrong."""
    return [r for r in rows if r["verdict"] in ("right", "wrong")]


def count_wrong(rows: List[Row]) -> int:
    return sum(1 for r in rows if is_wrong(r))


def is_wrong(row: Row) -> bool:
    return bool(row["verdict"] == "wrong")


def take_rate(rows: List[Row]) -> float:
    """The inclusion-weighted share of the ruled rows that are wrong."""
    weights = sum(1 / r["inclusion"] for r in rows)
    return sum(1 / r["inclusion"] for r in rows if is_wrong(r)) / weights if weights else 0.0


def pooled(per_country: Mapping[str, Row], totals: Mapping[str, int]) -> Row:
    """The pool of countries: each country's share weighted by its showtimes, its interval a Wilson score interval at the
    pool's effective sample size (Kish: 1 / sum((drawn showtimes share)^2 / judged draws)), which stays a real
    interval when no draw is wrong -- a normal interval would collapse to [0, 0] there."""
    total = sum(totals.values())
    share = sum(e["share"] * totals[cc] for cc, e in per_country.items()) / total
    certain = sum(e["_certainWrong"] for e in per_country.values()) / total
    drawn = sum(e["_rest"] for e in per_country.values()) / total
    terms = [(e["_rest"] / total) ** 2 / e["_judged"] for e in per_country.values() if e["_judged"]]
    if not terms or drawn == 0:
        return {"share": share, "low": share, "high": share}
    effective = drawn ** 2 / sum(terms)
    p = (share - certain) / drawn
    low, high = wilson(p * effective, effective)
    return {"share": share, "low": certain + drawn * low, "high": certain + drawn * high}


# ── I/O ─────────────────────────────────────────────────────────────────────────────────────────

def export(cc: str, now: str, runner: tool_process.Runner, env: Mapping[str, str], mirror: str) -> List[Take]:
    done = runner.capture(tool_process.Command(
        ["mongosh", "--quiet", f"{mirror}/{mongo_local.mirror_database(cc)}", EXPORT], dict(env, NOW=now)))
    return parse_export(done)


def parse_export(done: tool_process.Captured) -> List[Take]:
    """The served takes of a finished mongosh export; the run ends on a failed one."""
    if done.code != 0:
        raise SystemExit(f"mongosh exited {done.code}: {done.stderr.strip()[-400:]}")
    return [json.loads(line) for line in done.stdout.splitlines() if line.strip()]


def cell(value: Any) -> str:
    if isinstance(value, list):
        value = "; ".join(map(str, value))
    elif isinstance(value, dict):
        value = " ".join(f"{k}:{v}" for k, v in sorted(value.items()))
    return "" if value is None else LINE_BREAKS.sub(" ", str(value))


def billing_of(take: Take) -> Take:
    """The venue's billing of a take: of every film the venue bills under its raw title, the one its trace listing names
    by year and directors (ES Ocimax bills a «Dune» of 1984 and of 2021), else the first."""
    if "billings" not in take:
        return take.get("billing") or {}
    listing, billed = take.get("listing") or {}, take["billings"]
    named = [b for b in billed if listing and names_listing(b, listing)]
    return (named or billed or [{}])[0]


def names_listing(billing: Take, listing: Take) -> bool:
    """Whether a billing carries the listing's year and directors."""
    return bool(billing.get("year") == listing.get("year")
                and sorted(billing.get("directors") or []) == sorted(listing.get("directors") or []))


def sample_row(i: int, cc: str, take: Take, inclusion: float, certain: bool, verdict: Optional[str]) -> Row:
    billing, record = billing_of(take), take.get("record") or {}
    return {"draw": i, "country": cc, "venue": take["venue"], "rawTitle": take["rawTitle"], "film": take["film"],
            "showtimes": take["showtimes"], "inclusion": round(inclusion, 6), "certain": certain, "verdict": verdict or "",
            "recordTitle": record.get("title"), "recordOriginalTitle": record.get("originalTitle"),
            "recordYear": record.get("year"), "recordRuntime": record.get("runtime"),
            "recordDirectors": record.get("directors"), "billedYear": billing.get("year"),
            "billedRuntime": billing.get("runtime"), "billedOriginalTitle": billing.get("originalTitle"),
            "billedDirectors": billing.get("directors"), "billedIds": billing.get("ids"), "basis": take.get("basis"),
            "synopsis": billing.get("synopsis"), "url": billing.get("url")}


def write_sample(files: Files, path: str, rows: List[Row]) -> None:
    files.write_text(path, sample_text(rows))


def sample_text(rows: List[Row]) -> str:
    lines = ["\t".join(SAMPLE_COLUMNS)] + ["\t".join(cell(r[c]) for c in SAMPLE_COLUMNS) for r in rows]
    return "\n".join(lines) + "\n"


def read_sample(files: Files, path: str) -> List[Row]:
    return parse_sample(files.read_text(path))


def parse_sample(text: str) -> List[Row]:
    lines = text.split("\n")
    header = lines[0].split("\t")
    rows: List[Dict[str, Any]] = [dict(zip(header, line.split("\t"))) for line in lines[1:] if line.strip()]
    for r in rows:
        r["showtimes"], r["inclusion"], r["certain"] = int(r["showtimes"]), float(r["inclusion"]), r["certain"] == "True"
    return rows


def judge(rows: List[Row], labels: Mapping[str, Any]) -> List[Row]:
    for r in rows:
        # a venue as the judgements key it (ES "Ateneu Cinema " has a trailing space prod keeps)
        r["verdict"] = label_of(labels.get(r["country"], {}), normalise(r["venue"]), r["rawTitle"], r["film"]) or ""
    return rows


def default_out(today: datetime.date) -> str:
    return os.path.expanduser(f"~/.cache/movies-precision/{today.isoformat()}")


def countries_of(text: Optional[str]) -> List[str]:
    ccs = [c for c in (text or ",".join(COUNTRIES)).split(",") if c]
    unknown = [c for c in ccs if c not in COUNTRIES]
    if unknown:
        raise SystemExit(f"unknown countries: {','.join(unknown)}")
    return ccs


def require_fresh_mirror(countries: List[str], runner: tool_process.Runner, env: Mapping[str, str]) -> None:
    """Stops the run, saying so, unless the local prod mirror holds every country's current corpus."""
    if runner.run(tool_process.Command([os.path.join(HERE, "local-mirror", "freshness"), *countries, "--quiet"], env)) != 0:
        raise SystemExit("the local prod mirror is not fresh (scripts/local-mirror/freshness): not sampling a stale corpus")


def cmd_sample(a: argparse.Namespace, files: Files, runner: tool_process.Runner, env: Mapping[str, str]) -> None:
    require_fresh_mirror(a.countries, runner, env)
    files.make_directories(a.out)
    labels = labels_by_country(read(files, a.judgements))
    mirror = mongo_local.local_mongo_server(env)
    meta: Dict[str, Any] = {"seed": a.seed, "n": a.n, "now": a.now, "unit": a.unit, "countries": {}}
    for cc in a.countries:
        meta["countries"][cc] = sample_country(a, cc, labels, files, runner, env, mirror)
    files.write_text(os.path.join(a.out, "sample.json"), json.dumps(meta, indent=1))
    print(f"wrote {a.out}")


def sample_country(a: argparse.Namespace, cc: str, labels: Dict[str, Any], files: Files, runner: tool_process.Runner,
                   env: Mapping[str, str], mirror: str) -> Dict[str, int]:
    """Draw, judge and write one country's sample (and its population), saying what it drew; the country's counts."""
    takes = export(cc, a.now, runner, env, mirror)
    takes.sort(key=lambda t: (t["venue"], t["rawTitle"], t["film"]))  # the seed alone decides the draw
    files.write_text(os.path.join(a.out, f"population-{cc}.jsonl"), "".join(json.dumps(t, ensure_ascii=False) + "\n" for t in takes))
    rows, counts = drawn_sample(takes, a, cc, labels)
    write_sample(files, os.path.join(a.out, f"sample-{cc}.tsv"), rows)
    print(f"{cc}: {len(takes)} served takes, {counts['showtimes']} upcoming showtimes; drew {counts['drawn']}"
          f" ({counts['certain']} certain, {counts['billings']} billings), {already_judged(rows)} already judged")
    return counts


def drawn_sample(takes: List[Take], a: argparse.Namespace, cc: str, labels: Dict[str, Any]) -> Tuple[List[Row], Dict[str, int]]:
    """The seeded draw of the sorted takes, judged by the labels, and the country's counts."""
    rng = random.Random(f"{a.seed}:{cc}")
    drawn = (draw_billings if a.unit == "billing" else draw)(takes, a.n, rng)
    rows = judge([sample_row(i, cc, t, pi, certain, None) for i, (t, pi, certain) in enumerate(drawn, 1)], labels)
    counts = {"takes": len(takes), "showtimes": sum(t["showtimes"] for t in takes), "billings": len(billings(takes)),
              "drawn": len(rows), "certain": sum(1 for r in rows if r["certain"])}
    return rows, counts


def already_judged(rows: List[Row]) -> int:
    return sum(1 for r in rows if r["verdict"])


def report(files: Files, out: str, judgements: str, countries: List[str]) -> str:
    meta = json.loads(files.read_text(os.path.join(out, "sample.json")))
    labels = labels_by_country(read(files, judgements))
    sampled = [cc for cc in countries if cc in meta["countries"]]
    return report_text(meta, {cc: judge(read_sample(files, os.path.join(out, f"sample-{cc}.tsv")), labels) for cc in sampled})


def report_text(meta: Dict[str, Any], samples: Dict[str, List[Row]]) -> str:
    """The estimates table of each country's judged sample rows (in order), and the pool when there are several."""
    per: Dict[str, Row] = {}
    totals: Dict[str, int] = {}
    by_billing = meta.get("unit") == "billing"
    lines = [f"seed {meta['seed']}, n {meta['n']}, served at {meta['now']}, unit {meta.get('unit', 'showtimes')}",
             f"country  {'billings-wrong' if by_billing else 'showtimes-wrong'}  95% CI            per-take  judged  "
             "wrong  unjudged"]
    for cc, rows in samples.items():
        totals[cc] = meta["countries"][cc]["billings" if by_billing else "showtimes"]
        e = per[cc] = (estimate_billings if by_billing else estimate)(rows, totals[cc])
        lines.append(f"{cc:<8} {e['share']:>14.2%}  [{e['low']:.2%}, {e['high']:.2%}]  {e['takeRate']:>8.2%}  "
                     f"{e['judged']:>6}  {e['wrong']:>5}  {e['unjudged']:>8}")
    if len(per) > 1:
        p = pooled(per, totals)
        lines.append(f"{'all':<8} {p['share']:>14.2%}  [{p['low']:.2%}, {p['high']:.2%}]")
    return "\n".join(lines)


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: Optional[Sequence[str]], now: datetime.datetime, env: Mapping[str, str], files: Files,
         runner: tool_process.Runner) -> None:
    """`now`: the clock, read once at the root (UTC); the day's date is its local date."""
    today = now.astimezone().date()
    p = argparse.ArgumentParser(description=DOCSTRING.split("\n")[0])
    sub = p.add_subparsers(dest="cmd", required=True)
    s = sub.add_parser("sample")
    s.add_argument("--n", type=int, default=150)
    s.add_argument("--seed", default=today.isoformat())
    s.add_argument("--unit", choices=("showtimes", "billing"), default="showtimes",
                   help="showtimes: a take drawn in proportion to its upcoming showtimes; billing: every served (title, "
                        "film) billing alike, the tail")
    s.add_argument("--now", default=now.astimezone(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"))
    e = sub.add_parser("estimate")
    for q in (s, e):
        q.add_argument("--countries", default=None)
        q.add_argument("--out", default=None)
        q.add_argument("--judgements", default=JUDGEMENTS)
    a = p.parse_args(argv)
    a.countries, a.out = countries_of(a.countries), a.out or default_out(today)
    if a.cmd == "sample":
        cmd_sample(a, files, runner, env)
    else:
        print(report(files, a.out, a.judgements, a.countries))


if __name__ == "__main__":
    main(None, datetime.datetime.fromtimestamp(machine.wall(), datetime.timezone.utc), machine.environment(), Files.here(), tool_process.SubprocessRunner())
