#!/usr/bin/env python3
# Purpose: The drift explorer's bookkeeping: backlog rows and gate seeds from the nightly explorer
# THE DRIFT EXPLORER'S BOOKKEEPING (the owner, 2026-11-04: "a gate that only fails on what the change adds"; supersedes
# identity_flips_baseline.py). The drift gate replays FIXED seeds (drift-gate-seeds.tsv) and fails only on what a change
# adds over its base, so a flip main shows on a seed the gate does not replay is found here instead:
# .github/workflows/identity-drift-explorer.yml replays main on seeds the gate does not hold, every night, never fails,
# and publishes the flips no backlog row names as the asset `new-flips.tsv` on the release `identity-flip-explorer`.
# Actions cannot push main (the ruleset's bypass is the owner and agentctl's lander app), so AGENTCTL ADOPTS the asset:
# its tick reads it and, for each flip no backlog row names, files ONE item and lands a commit made by `file` below --
# the backlog row (kind drift) and the seed onto the gate (drift-gate-seeds.tsv, drift_seeds.py add), so every later
# change is judged on that seed too. A listing the owner struck as an input artefact (identity-flips-struck.tsv, beside
# the backlog) is never filed. commit_rules.py lets exactly that commit add a drift row (explorer_filing).
#
# usage:
#   drift_explorer.py pick --cc CC --count N|auto --salt S [--file SEEDS_TSV]
#                       N (auto: AUTO's) seeds for CC to explore, space-separated: in 3..999, none on the gate, drawn from S (the run
#                       id: a rerun replays the same)
#   drift_explorer.py new-flips --backlog TSV --date YYYY-MM-DD --ref REF FLIPS_TSV...
#                       the asset rows (NEW_HEADER) of the flips TSVs' listings no backlog row of their country names, one
#                       per listing (its lowest seed); REF names where the replay's output is (`run:<id>/<artifact>`)
#   drift_explorer.py merge [--backlog TSV] EXPLORE_TSV...
#                       one asset of a run's rows' explore-<cc>.tsv: a row per listing (its lowest seed), none the backlog names
#   drift_explorer.py file --asset TSV [--backlog TSV] [--seeds TSV] [--owner WHO]
#                       append each asset row whose listing no backlog row names to the backlog (kind drift) and its seed
#                       to the gate; prints one line per filed flip (`filed <cc> <seed> <venue> | <title>`), exit 0
#                       (nothing new: no line, nothing written)
# Tested by drift_explorer_test.py.

from __future__ import annotations

import csv
import io
import os
import random
import sys
from itertools import chain
from typing import Iterable, NamedTuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402
import cli_options  # noqa: E402
import drift_seeds  # noqa: E402
import header_tsv  # noqa: E402

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
BACKLOG = os.path.join(ROOT, "test/resources/fixtures/identity-flip-backlog.tsv")
FLIP_COLUMNS = ["country", "seed", "venue", "rawTitle", "films", "reasons", "takes"]
NEW_HEADER = ["venue", "rawTitle", "country", "seed", "firstSeen", "slice", "takes"]
BACKLOG_COLUMNS = ["kind", "country", "seed", "slice", "venue", "rawTitle", "takes", "firstSeen", "owner", "note"]


def clean(text: str) -> str:
    return text.replace("\t", " ").replace("\n", " ").strip()


def struck_beside(backlog: str) -> str:
    """The struck flips beside a backlog (identity-flips-struck.tsv; scripts.IdentityDrift.struck): listings whose flips
    the owner struck as an input artefact, never filed as backlog rows again."""
    return os.path.join(os.path.dirname(os.path.abspath(backlog)), "identity-flips-struck.tsv")


def known(backlog: str) -> set[tuple[str, str, str]]:
    """The listings no row is filed for: the backlog's, and the struck ones beside it."""
    return {(r.get("country", ""), r.get("venue", ""), r.get("rawTitle", ""))
            for r in header_tsv.read(backlog, missing_ok=True) + header_tsv.read(struck_beside(backlog), missing_ok=True)}


# The slowest one seed replayed, in minutes, over the explorer's runs #59-#78 (2026-12-05..15), a busy ci-runner included
# (the replay step's time over its seeds; the UK's 26 from #78's own log).
SLOWEST_SEED_MINUTES = {"de": 9, "uk": 26, "us": 16, "pl": 13, "es": 1.2}
# The minutes a row's seeds may take at that pace, of its step's 75: a replay writes its flips at its end, so a row cut
# off loses every seed it walked (#78: the UK's three).
ROW_MINUTES = 60
# `auto`: a row's seeds, one row a country a night, beyond the gate's.
AUTO = {"de": 2, "uk": 2, "us": 3, "pl": 4, "es": 12}


def pick(cc: str, count: int | str, salt: str, path: str | None = None) -> list[int]:
    return pick_beyond(cc, count, salt, set(drift_seeds.fixed(cc, path=path)))


def pick_beyond(cc: str, count: int | str, salt: str, gate: set[int]) -> list[int]:
    """The seeds a country's explorer row walks: `count` (or `auto`'s) of those beyond the gate's, drawn by `salt`."""
    count = AUTO.get(cc, 2) if str(count) == "auto" else int(count)
    pool = [s for s in range(3, 1000) if s not in gate]
    return sorted(random.Random(f"{cc}:{salt}").sample(pool, min(count, len(pool))))


def flip_rows(path: str, text: str) -> list[list[str]]:
    """The data rows of a flips TSV's text (header FLIP_COLUMNS first; an empty file holds none) that name a listing and
    a seed; `path` names it in the error."""
    reader = csv.reader(io.StringIO(text, newline=""), delimiter="\t", quoting=csv.QUOTE_NONE)
    header = next(reader, None)
    if header is None:
        return []
    if header[: len(FLIP_COLUMNS)] != FLIP_COLUMNS:
        raise ValueError(f"{path}: not a flips TSV (header {header!r})")
    return [cols for cols in reader if len(cols) >= 4 and cols[0] and cols[1].isdigit()]


def _flip_rows(path: str) -> list[list[str]]:
    return flip_rows(path, ci_machine.read_text(path, encoding="utf-8"))


def lowest_seed_rows(have: set[tuple[str, str, str]], flips: Iterable[list[str]], date: str, ref: str) -> list[list[str]]:
    """The asset rows of the flips (flips-TSV columns) whose listing `have` does not name, one per listing, its lowest seed."""
    out: dict[tuple[str, str, str], list[str]] = {}
    for cols in flips:
        cc, seed, venue, title = cols[0], int(cols[1]), clean(cols[2]), clean(cols[3])
        key = (cc, venue, title)
        if key not in have and (key not in out or seed < int(out[key][3])):
            out[key] = [venue, title, cc, str(seed), date, ref, clean(cols[6]) if len(cols) > 6 else ""]
    return [out[k] for k in sorted(out)]


def new_flips(backlog: str, date: str, ref: str, paths: list[str]) -> list[list[str]]:
    return lowest_seed_rows(known(backlog), chain.from_iterable(map(_flip_rows, paths)), date, ref)


def _explore_key(r: dict[str, str]) -> tuple[str, str, str]:
    return r.get("country", ""), r.get("venue", ""), r.get("rawTitle", "")


def _is_new_listing(r: dict[str, str], key: tuple[str, str, str], have: set[tuple[str, str, str]]) -> bool:
    """Whether an explore row names a whole listing the backlog lacks, with a numeric seed."""
    return all(key) and key not in have and r.get("seed", "").isdigit()


def merge(backlog: str, paths: list[str]) -> list[list[str]]:
    """The rows (NEW_HEADER) of several explore-<cc>.tsv, one per listing (its lowest seed), none the backlog names now."""
    return merge_rows(known(backlog), [header_tsv.read(path, missing_ok=True) for path in paths])


def merge_rows(have: set[tuple[str, str, str]], files: list[list[dict[str, str]]]) -> list[list[str]]:
    """`merge` over the explore files' rows already read."""
    out: dict[tuple[str, str, str], list[str]] = {}
    for rows in files:
        for r in rows:
            key = _explore_key(r)
            if _is_new_listing(r, key, have) and (key not in out or int(r["seed"]) < int(out[key][3])):
                out[key] = [r.get(c, "") for c in NEW_HEADER]
    return [out[k] for k in sorted(out)]


class Filing(NamedTuple):
    """What filing an asset does: the backlog rows to append, the gate seeds to add (country, seed, why, first seen), and
    the line printed for each filed flip."""
    rows: list[list[str]]
    seeds: list[tuple[str, int, str, str]]
    said: list[str]


def filing(asset_rows: list[dict[str, str]], have: set[tuple[str, str, str]], owner: str) -> Filing:
    """The asset rows whose listing the backlog lacks (a listing once, its first row), as backlog rows, gate seeds and lines."""
    have, rows, seeds, said = set(have), [], [], []
    for r in asset_rows:
        key = _explore_key(r)
        if not _is_new_listing(r, key, have):
            continue
        have.add(key)
        rows.append(["drift", key[0], r["seed"], "", key[1], key[2], r.get("takes", ""), r.get("firstSeen", ""), owner,
                     f"explorer: found on seed {r['seed']} ({r.get('slice', '')}); cut its slice with scripts/identity-slice "
                     f"{key[0]} --venue V --title T --emit-drift-slice"])
        seeds.append((key[0], int(r["seed"]), f"explorer: {key[1]} \"{key[2]}\"", r.get("firstSeen", "")))
        said.append(f"filed {key[0]} {r['seed']} {key[1]} | {key[2]}")
    return Filing(rows, seeds, said)


def backlog_text(rows: list[list[str]]) -> str:
    return "".join("\t".join(clean(c) for c in row) + "\n" for row in rows)


def file(asset: str, backlog: str, seeds: str, owner: str) -> list[str]:
    done = filing(header_tsv.read(asset, missing_ok=True), known(backlog), owner)
    for cc, seed, why, first_seen in done.seeds:
        drift_seeds.add(cc, seed, why, first_seen, path=seeds)
    if done.rows:
        ci_machine.append_text(backlog, backlog_text(done.rows), encoding="utf-8")
    return done.said


def _write_rows(rows: list[list[str]]) -> None:
    sys.stdout.write("\t".join(NEW_HEADER) + "\n" + "".join("\t".join(r) + "\n" for r in rows))


def opt(opts: dict[str, str], name: str, default: str) -> str:
    """An option's value, `default` when it is absent or empty."""
    return opts.get(name) or default


def _pick(rest: list[str], opts: dict[str, str]) -> None:
    print(" ".join(map(str, pick(opts["cc"], opt(opts, "count", "auto"), opt(opts, "salt", ""), opt(opts, "file", "") or None))))


def _new_flips(rest: list[str], opts: dict[str, str]) -> None:
    _write_rows(new_flips(opt(opts, "backlog", BACKLOG), opts["date"], opt(opts, "ref", ""), rest))


def _merge(rest: list[str], opts: dict[str, str]) -> None:
    _write_rows(merge(opt(opts, "backlog", BACKLOG), rest))


def _file(rest: list[str], opts: dict[str, str]) -> None:
    for line in file(opts["asset"], opt(opts, "backlog", BACKLOG), opt(opts, "seeds", drift_seeds.SEEDS_FILE),
                     opt(opts, "owner", "convergence-fixer")):
        print(line)


COMMANDS = {"pick": _pick, "new-flips": _new_flips, "merge": _merge, "file": _file}


def main(argv: list[str]) -> int:
    if not argv or argv[0] not in COMMANDS:
        print(__doc__ or "usage: drift_explorer.py pick|new-flips|file ...", file=sys.stderr)
        return 2
    opts, rest = cli_options.options(argv[1:])
    try:
        COMMANDS[argv[0]](rest, opts)
    except (KeyError, OSError, ValueError) as e:
        print(f"drift_explorer: {e}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
