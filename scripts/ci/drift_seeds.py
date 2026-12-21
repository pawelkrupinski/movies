#!/usr/bin/env python3
# Purpose: The fixed drift seeds each takes-drift row replays
# FIXED DRIFT SEEDS (the owner, 2026-11-04: "a gate that only fails on what the change adds"; supersedes the rotating seeds
# of 2026-10-31) IN ROTATING GROUPS (the owner, 2026-12-03, stage 2 of "cut Main's identity drift-leg runner time"). Each
# convergence leg has ONE incremental = whole row, `takes-drift (<country>)`, and it replays one GROUP of the COMMITTED
# seeds test/resources/fixtures/drift-gate-seeds.tsv assigns the country (column `group`, 1..GROUPS). The group turns
# per drift run, country by country (next_group, decided in Identity takes' preflight by scripts/ci/drift_debounce.py):
# after a green run of group g the next one replays g+1 (GROUPS wraps to 1), after a red one the SAME group again (a red
# stays red until its fix is judged on the seeds it failed), and where the previous group cannot be read every group
# (fail-closed). So every seed is replayed within GROUPS drift runs of the country, and the nightly sweep (`drift-twice`)
# replays every group. A row names its group in a step (`... (seed group G)`, STEP_GROUP) so the next preflight, agentctl's
# blame and scripts/identity-drift-ci can read which seeds it judged.
# GROUPS = 2 (2026-12-03): every seed at least every second drift run, half the replay minutes of every group a run; 3
# would leave four of the five countries (two seeds each) an empty group, and widen a red's blame range to three runs.
# Rotating seeds made the gate a random sampler of old defects: a flip that had always been there failed whichever
# unrelated commit drew its seed (3 of 7 red streaks to 2026-11-04 ended with no identity change). Fixed seeds make
# a row's verdict a property of the change (scripts/ci/identity-drift-check.sh judges it against its BASE on the same
# seeds: only a flip the head adds fails), and THE EXPLORER (.github/workflows/identity-drift-explorer.yml) walks many
# random seeds nightly, appending each seed that found a NEW flip here (`add`), so the gate grows without turning random.
#
# THE SET: initially every seed that ever found a flip (the baselines, the drift slices, the commit history) that fits
# the rows' time (one replay is 3-16 minutes a seed), the rest replayed by the explorer.
#
# PINS: a dispatch's `drift-seeds` names seeds instead -- `S1,S2`, `S1` -- which every row of the run replays, and its
# `drift-groups` (`de:1,uk:2`) the group each named country's row replays (scripts/identity-drift-ci pins a red run's own
# groups to replay exactly what it failed). An unpinned row replays its group, or every group.
#
# A red names its seed (identity-drift-check.sh: the ::error title, verdict.txt, the step summary, the leg's commit
# status) with a one-line reproducer, and every seed found red anywhere is cut into a drift slice
# (docs/design/identity-slice.md, "A red seed becomes a slice") so IdentityDriftSlicesSpec covers it on every run.
#
# usage:
#   drift_seeds.py outputs [--pins P]   `drift-seed-1=S1` and `drift-seed-2=S2` for $GITHUB_OUTPUT: the pins
#   drift_seeds.py seeds --cc CC [--group G] [--pins P] [--file TSV]
#                                       the seeds CC's row replays, space-separated: the pins, else group G's (empty or
#                                       `all`: every group's)
#   drift_seeds.py gate --cc CC [--file TSV]
#                                       every fixed seed of CC, space-separated
#   drift_seeds.py add --cc CC --seed S --why TEXT [--date YYYY-MM-DD] [--file TSV]
#                                       append S to CC's fixed set, in the group of CC's holding fewest (no-op when there)
#   drift_seeds.py pins P               P normalised to `S1,S2` (either side may be empty); exit 2 when malformed
#   drift_seeds.py slices <cc> <fixtures dir> <tsv>...
#                                       the committed drift slices (test/resources/fixtures/drift-slices/<cc>/<name>/)
#                                       whose core listings the TSVs' rows (drift-<cc>.tsv, flips-<cc>.tsv) name, a dir
#                                       a line: the fast reproducer of a red listing that has one
# Tested by drift_seeds_test.py.

from __future__ import annotations

import csv
import gzip
import io
import json
import os
import re
import sys
from typing import Any, Callable, Dict, List, Mapping, Optional, Tuple

GROUPS = 2  # K: the seed groups a country's row turns through (the header says why 2)
ALL = "all"  # a row replaying every group: the sweep, a pin-less dispatch, a preflight that could not read the last group
ROW_PHASE = "takes-drift"  # the leg's phase, and its job `takes-drift (<country>)`
# the step a drift row names its group in (country-convergence-leg.yml): `... (seed group 2)`, `... (seed group all)`
STEP_GROUP = re.compile(r"\(seed group ([0-9]+|all)\)$")
HERE = os.path.dirname(os.path.abspath(__file__))
SEEDS_FILE = os.path.join(HERE, "..", "..", "test", "resources", "fixtures", "drift-gate-seeds.tsv")
COLUMNS = ("country", "seed", "group", "added", "why")
import ci_machine  # noqa: E402
import cli_options  # noqa: E402


def parse_pins(text: str | None) -> tuple[int | None, int | None]:
    """`S1,S2`, `S1,`, `,S2`, `S` (= `S,`) or empty, each seed a positive integer."""
    text = (text or "").strip()
    if text in ("", "both", ","):
        return None, None
    parts = text.split(",")
    if len(parts) == 1:
        parts.append("")
    if len(parts) != 2:
        raise ValueError(f"drift seeds {text!r}: at most two, `S1,S2`")

    def seed(part: str) -> Optional[int]:
        part = part.strip()
        if not part:
            return None
        if not part.isdigit() or int(part) < 1:
            raise ValueError(f"drift seeds {text!r}: {part!r} is no positive seed")
        return int(part)

    return seed(parts[0]), seed(parts[1])


def resolve(run_number: int = 1, pins: str | None = "", drift_only: bool = False) -> tuple[int | None, int | None]:
    """The two PINS, or None: an unpinned run's rows replay their groups (`seeds_of`). The two pins never name one seed.
    (`run_number` and `drift_only` are kept for the callers: neither moves a seed any more.)"""
    one, two = parse_pins(pins)
    if one is not None and one == two:
        raise ValueError(f"drift seeds {pins!r}: the two rows replay two different seeds")
    return one, two


SEEDS_PATH = "test/resources/fixtures/drift-gate-seeds.tsv"


def seeds_source(path: str | None, checkout_holds_it: bool) -> str:
    """The file to read the seeds from: the one given, else the checkout's; "" when the checkout lacks it (HEAD's is read)."""
    return path or (SEEDS_FILE if checkout_holds_it else "")


def seeds_text(path: str | None = None) -> str:
    """The seed file's text: `path`, else the checkout's -- or, where a sparse checkout left test/resources out (the
    convergence preflight checks out scripts/ci and .github alone: #987 died planning its drift rows), the committed
    file as HEAD holds it."""
    source = seeds_source(path, ci_machine.exists(SEEDS_FILE))
    if source:
        return ci_machine.read_text(source, newline="")
    return ci_machine.run(["git", "-C", os.path.join(HERE, "..", ".."), "show", f"HEAD:{SEEDS_PATH}"],
                          check=True, capture_output=True).stdout


def legacy_group(row: Mapping[str, Any]) -> str:
    """A file from before the groups (2026-12-03: column `row`, rows 1, 2, 3, ...) read as groups: row r is group
    (r-1) % GROUPS + 1 -- what agentctl's blame probe meets when it lays main's scripts/ci over an older commit."""
    text = str(row.get("row") or "").strip()
    return str((int(text) - 1) % GROUPS + 1) if text.isdigit() and int(text) >= 1 else text


def seed_row(row: Mapping[str, Any]) -> dict[str, str]:
    """One row of drift-gate-seeds.tsv, checked: a positive seed and a group 1..GROUPS (a file of the old layout, by its row)."""
    group = legacy_group(row) if "group" not in row else (row.get("group") or "").strip()
    if not row.get("seed", "").strip().isdigit() or not group.isdigit() or not 1 <= int(group) <= GROUPS:
        raise ValueError(f"drift-gate-seeds: every row names a country, a positive seed and a group 1..{GROUPS}: {row}")
    return {**{k: (row.get(k) or "").strip() for k in COLUMNS}, "group": group}


def seed_rows_in(text: str) -> list[dict[str, str]]:
    """The rows of drift-gate-seeds.tsv's text (`#` lines and the header aside), each checked."""
    lines = [line for line in text.splitlines(keepends=True) if line.strip() and not line.startswith("#")]
    return [seed_row(row) for row in csv.DictReader(lines, delimiter="\t")]


def read_set(path: str | None = None) -> list[dict[str, str]]:
    """The committed fixed seeds: one dict a row of drift-gate-seeds.tsv (`#` lines and the header aside)."""
    return seed_rows_in(seeds_text(path))


def fixed_in(rows: list[dict[str, str]], cc: str, group: int | None = None) -> list[int]:
    """CC's fixed seeds among `rows` (one group's, or every group's), in file order, each once."""
    seeds = [int(r["seed"]) for r in rows if r["country"] == cc and (group is None or int(r["group"]) == group)]
    return list(dict.fromkeys(seeds))


def fixed(cc: str, group: int | None = None, path: str | None = None) -> list[int]:
    """CC's fixed seeds (one group's, or every group's), in file order, each once."""
    return fixed_in(read_set(path), cc, group)


def row_to_append(text: str, cc: str, seed: int, why: str, date: str) -> str | None:
    """The text `add` appends to the seed file `text` (a missing final newline mended first): `seed` in the group of
    CC's holding fewest of its seeds (the lowest on a tie); None when CC has it already."""
    rows = seed_rows_in(text)
    if seed in fixed_in(rows, cc):
        return None
    counts = {g: len(fixed_in(rows, cc, g)) for g in range(1, GROUPS + 1)}
    group = min(counts, key=lambda g: (counts[g], g))
    line = "\t".join([cc, str(seed), str(group), date, " ".join(why.split())]) + "\n"
    return line if not text or text.endswith("\n") else "\n" + line


def group_number(group: str | None) -> int | None:
    """A group label's number: `1`..GROUPS, or None for every group (empty or `all`). Raises ValueError otherwise."""
    label = (group or "").strip()
    if label in ("", ALL):
        return None
    if not label.isdigit() or not 1 <= int(label) <= GROUPS:
        raise ValueError(f"seed group {label!r}: 1..{GROUPS} or {ALL}")
    return int(label)


def pinned_seeds(pins: str | None) -> list[int]:
    """The seeds a dispatch pins."""
    return [seed for seed in resolve(1, pins) if seed is not None]


def seeds_of(cc: str, group: str | None = "", pins: str | None = "", path: str | None = None) -> list[int]:
    """What CC's row replays: the pinned seeds, else its group's fixed seeds (every group's for none or `all`)."""
    return pinned_seeds(pins) or fixed(cc, group_number(group), path)


def next_group(previous: Optional[Tuple[str, str]]) -> str:
    """The group a country's row replays next, from (the group, the conclusion) of its newest decided drift row: after a
    green group g, g+1 (GROUPS wraps to 1; after every group, 1); after a red one, the same group again; nothing read
    (None, or a row that named no group), every group -- fail-closed, so no seed waits past GROUPS runs unseen."""
    if previous is None or not previous[0]:
        return ALL
    group, conclusion = previous
    if conclusion != "success":
        return group
    number = group_number(group)
    return "1" if number is None else str(number % GROUPS + 1)


def group_of_job(job: Mapping[str, Any]) -> str:
    """The seed group a takes-drift job replayed, from its STEP_GROUP step; empty when it names none."""
    for step in job.get("steps") or []:
        found = STEP_GROUP.search(str(step.get("name") or ""))
        if found:
            return found.group(1)
    return ""


def parse_groups(text: str | None) -> Dict[str, str]:
    """`de:1,uk:all` as {code: group}; empty for none. Raises ValueError on a malformed entry."""
    out: Dict[str, str] = {}
    for entry in (text or "").split(","):
        if entry.strip():
            code, sep, group = entry.strip().partition(":")
            if not sep or not code:
                raise ValueError(f"drift groups {text!r}: each entry `<country>:<group>`")
            group_number(group)
            out[code] = group.strip() or ALL
    return out


def format_groups(groups: Mapping[str, str]) -> str:
    return ",".join(f"{code}:{group}" for code, group in groups.items())


def add(cc: str, seed: int, why: str, date: str, path: str | None = None) -> bool:
    """Append `seed` to CC's fixed set, in the group of CC's holding fewest of its seeds (the lowest on a tie); False when
    there."""
    target = path or SEEDS_FILE
    text = ci_machine.read_text(target, newline="")
    appended = row_to_append(text, cc, seed, why, date)
    if not appended:
        return False
    ci_machine.append_text(target, appended)
    return True


def named_listings(texts: list[str]) -> set[tuple[str, str]]:
    """The (venue, rawTitle) of every row of the TSV texts that has both columns."""
    return {(row["venue"], row["rawTitle"]) for text in texts for row in csv.DictReader(io.StringIO(text, newline=""), delimiter="\t")
            if row.get("venue") is not None and row.get("rawTitle") is not None}


def _text_if_file(path: str) -> str:
    """The text of `path`; a missing file reads as empty (it names nothing)."""
    if not ci_machine.is_file(path):
        return ""
    return ci_machine.read_text(path, newline="")


def _core_of(path: str) -> list[object]:
    """The `core` listings of a slice file; none where it cannot be read."""
    try:
        with gzip.open(path, "rt") as f:
            return json.load(f).get("core") or []
    except (OSError, ValueError):
        return []


def _core_listing(entry: object) -> tuple[str | None, str]:
    """(venue, title) of a core listing: "N\0venue\0url\0title" (a listing) or "P\0venue\0title\0" (a page's)."""
    parts = str(entry).split("\0")
    title = parts[3] if parts[0] == "N" and len(parts) > 3 else parts[2] if len(parts) > 2 else ""
    return (parts[1] if len(parts) > 1 else None, title)


def _slice_names(root: str) -> list[str]:
    return ci_machine.list_directory(root) if ci_machine.is_directory(root) else []


def matching_slices(root: str, named: set[tuple[str, str]], cores: dict[str, list[object]]) -> list[str]:
    """The slice directories under `root` (in `cores`' order) with a core listing that `named` holds."""
    return [os.path.join(root, name) for name, core in cores.items() if any(_core_listing(entry) in named for entry in core)]


def slice_cores(root: str) -> dict[str, list[object]]:
    """The core listings of each drift slice under `root`."""
    return {name: _core_of(os.path.join(root, name, "slice.json.gz")) for name in _slice_names(root)}


def slices(cc: str, fixtures: str, tsvs: list[str]) -> list[str]:
    """The drift slices of `cc` whose core listings a TSV row (columns venue, rawTitle) names."""
    named = named_listings(list(map(_text_if_file, tsvs)))
    if not named:
        return []
    root = os.path.join(fixtures, "drift-slices", cc)
    return matching_slices(root, named, slice_cores(root))


def _outputs(opts: Dict[str, str], rest: List[str]) -> None:
    one, two = resolve(1, opts.get("pins", ""))
    print(f"drift-seed-1={one or ''}")
    print(f"drift-seed-2={two or ''}")


def _seeds(opts: Dict[str, str], rest: List[str]) -> None:
    print(" ".join(map(str, seeds_of(opts["cc"], opts.get("group", ""), opts.get("pins", ""), opts.get("file")))))


def _gate(opts: Dict[str, str], rest: List[str]) -> None:
    print(" ".join(map(str, fixed(opts["cc"], None, opts.get("file")))))


def positive_seed(text: str) -> int:
    """The seed a command line names; ValueError unless positive."""
    seed = int(text)
    if seed < 1:
        raise ValueError(f"seed {seed}: seeds are positive")
    return seed


def added_said(added: bool) -> str:
    """What `add`'s answer says."""
    return "added" if added else "already there"


def add_seed(opts: Dict[str, str], today: str) -> str:
    """`add`'s options applied (the date `today` unless given): what it says, "added" or "already there"."""
    seed = positive_seed(opts["seed"])
    added = add(opts["cc"], seed, opts.get("why", ""), opts.get("date") or today, opts.get("file"))
    return added_said(added)


def _add(opts: Dict[str, str], rest: List[str]) -> None:
    print(add_seed(opts, ci_machine.today().isoformat()))


def _pins(opts: Dict[str, str], rest: List[str]) -> None:
    one, two = parse_pins(rest[0] if rest else "")
    print(f"{one or ''},{two or ''}")


def _slices(opts: Dict[str, str], rest: List[str]) -> None:
    print("\n".join(slices(rest[0], rest[1], rest[2:])))


COMMANDS: Dict[str, Callable[[Dict[str, str], List[str]], None]] = {"outputs": _outputs, "seeds": _seeds, "gate": _gate, "add": _add, "pins": _pins, "slices": _slices}


def main(argv: List[str]) -> int:
    if not argv:
        print("usage: drift_seeds.py outputs|seeds|gate|add|pins|slices ... (see the header)", file=sys.stderr)
        return 2
    command, (opts, rest) = argv[0], cli_options.options(argv[1:])
    if command not in COMMANDS:
        print(f"drift_seeds.py: no command {command!r}", file=sys.stderr)
        return 2
    try:
        COMMANDS[command](opts, rest)
    except (KeyError, ValueError, IndexError) as e:
        print(f"drift_seeds.py {command}: {e}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
