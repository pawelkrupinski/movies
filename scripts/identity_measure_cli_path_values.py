"""THE VALUES of scripts/identity_measure_cli_paths.py: which convergence patterns a ref keeps, what matches.sh's answer
means, the patch-id, a stored measurement's entry and what a run's artifacts must hold to answer a change. No IO here."""
from __future__ import annotations

import enum
import re
from typing import Iterable, List, Optional, Sequence, Set, Tuple

from cli import tool_countries

PLUMBING = re.compile(r"^\s*(\.github/|scripts/)")
TAKES_CHECK = re.compile(r"^scripts/ci/(identity-takes-check\.sh|identity_takes[a-z_]*\.py|corpus_shape_diff\.py)$")
READ_BY_THE_CHECK = ("worker/src/it/**", "worker/src/test/scala/services/identity/UnmatchedClustersRatchetSpec.scala",
                     "test/resources/fixtures/identity-unmatched/**",
                     "!test/resources/fixtures/identity-unmatched/expected-matches.tsv",
                     "!test/resources/fixtures/identity-judgements.tsv")


class PathMatch(enum.Enum):
    """What matches.sh said of a set of paths."""
    MOVES = "some path can move a take"
    NONE_MOVE = "no path can move a take"
    UNKNOWN = "matches.sh failed"


TAKE_MOVING_WORD = {"true": PathMatch.MOVES}  # matches.sh's word for "some path can move a take"


def present(text: Optional[str]) -> str:
    return text if text is not None else ""


def storable(downloaded: bool, patterns: Optional[str]) -> bool:
    """A run can answer a change only once downloaded, and where the ref has take-moving patterns."""
    return downloaded and patterns is not None


def reusable(patterns: Optional[str], change: str) -> bool:
    """A stored measurement can be looked up only with patterns and a change id made."""
    return bool(patterns) and bool(change)


def patterns_text(listed: Optional[str]) -> Optional[str]:
    """The take-moving patterns of a ref's convergence-paths.txt (matches.sh's dialect), None when it has none: the
    plumbing left out, the takes check's own scripts and what it reads added."""
    lines = present(listed).splitlines()
    kept = [line for line in lines if not PLUMBING.match(line)]
    if listed is None or not kept:
        return None
    kept += [line for line in lines if TAKES_CHECK.match(line)] + list(READ_BY_THE_CHECK)
    return "".join(line + "\n" for line in kept)


def path_match(code: int, stdout: str) -> PathMatch:
    """Whether any path can move a take; UNKNOWN when matches.sh failed."""
    if code != 0:
        return PathMatch.UNKNOWN
    return TAKE_MOVING_WORD.get(stdout.strip(), PathMatch.NONE_MOVE)


def patch_id(code: int, stdout: str) -> str:
    """`git patch-id`'s id, "" when it failed."""
    return stdout.split(" ", 1)[0].strip() if code == 0 else ""


def lines_of(paths: Iterable[str]) -> str:
    return "".join(p + "\n" for p in paths)


def footprint_countries(code: int, stdout: str) -> str:
    """The countries identity_impact.py named, in the tools' order; every one when it failed or said `all`."""
    reach = stdout.strip().split(",") if code == 0 else ["all"]
    return ",".join(cc for cc in tool_countries.CODES if "all" in reach or cc in reach)


def parse_entry(first_line: str) -> Optional[Tuple[str, str, int]]:
    """(run, head, dispatched at) of a stored measurement's `<run>\\t<head>\\t<at>` line."""
    fields = first_line.rstrip("\n").split("\t")
    if len(fields) < 3 or not fields[2].lstrip("-").isdigit():
        return None
    return fields[0], fields[1], int(fields[2])


def names_recording(lines: Iterable[str]) -> bool:
    return any(line.startswith("named") for line in lines)


def visible(names: Iterable[str]) -> List[str]:
    return [name for name in names if not name.startswith(".")]


def holds_countries(countries: str, present_dirs: Set[str], named: Sequence[bool]) -> bool:
    """A run's artifacts hold a takes directory for every country asked and no recording of a named one."""
    return all(f"identity-takes-{cc}" in present_dirs for cc in countries.split(",")) and not any(named)


def reuse_hours(setting: Optional[str]) -> int:
    return int(setting or 24)
