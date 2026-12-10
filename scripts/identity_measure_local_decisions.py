"""THE DECISIONS of scripts/identity-measure-local, as values: which recording and countries a run measures, what a held
lock says, what a finished session reports, which staged takes are finished and the verdict's words. No IO here: the tool
(scripts/identity_measure_local.py) reads what they take and does what they return."""
from __future__ import annotations

import fnmatch
import os
import re
from dataclasses import dataclass
from typing import FrozenSet, Iterable, List, Mapping, Sequence, Tuple

TOOL = "identity-measure-local"
EXCEPTION = re.compile(r"([A-Za-z_$][A-Za-z0-9_$]*\.)+[A-Za-z0-9_$]*(Exception|Error)(: |$)|\[ratchet\] no takes written")


class Failed(Exception):
    """A setup error: `<tool>: <message>` on stderr, exit 2 (the shell's DIE_STATUS=2)."""


def cache_of(env: Mapping[str, str]) -> str:
    return env.get("KINOWO_IDENTITY_CACHE") or os.path.join(env.get("HOME", ""), ".cache", "kinowo-identity")


def landing(clean: bool, passed: bool) -> Tuple[int, str]:
    """(exit status, verdict line). The classification decides (a right take lost or turned wrong, a new wrong one); a
    move nobody judged fails the takes diff alone, and must be judged before landing, as CI's measure says."""
    if not clean:
        return 1, "NOT LANDABLE (local): see the classification above"
    if not passed:
        return 1, "LANDABLE ONCE JUDGED (local): judge every unjudged move listed above first"
    return 0, "LANDABLE (local)"


@dataclass(frozen=True)
class Kept:
    """One staged name moved into whole/: a finished file, or the final takes' directory (which replaces the old one)."""
    name: str
    directory: bool


def kept_moves(names: Sequence[str], filled: FrozenSet[str], ratchet_filled: bool, countries: Sequence[str],
               ratchet: str) -> List[Kept]:
    """What of a session's staging is finished, to keep: each country's files once its dump holds something (every
    `*-<cc>.*` name, hidden ones not matched as a glob does not), and the final takes once they hold something."""
    files = [Kept(name, False) for cc in countries if f"decisions-{cc}.jsonl" in filled for name in names
             if not name.startswith(".") and fnmatch.fnmatchcase(name, f"*-{cc}.*")]
    return files + ([Kept(ratchet, True)] if ratchet_filled else [])

def session_lines(sha: str, status: int, seconds: int, log: str) -> List[Tuple[str, bool]]:
    """(line, on stderr) of a finished session's report."""
    lines = [(f"{TOOL}: {sha} resolved in {seconds}s (exit {status}, log {log})", False)]
    failed = [(f"{TOOL}: {sha}'s session failed (exit {status}): nothing it wrote is kept", True)]
    return lines + (failed if status else [])



def lock_limits(env: Mapping[str, str]) -> Tuple[float, float]:
    """(seconds to wait for a ref's lock before calling its holder hung, seconds between tries)."""
    return float(env.get("KINOWO_MEASURE_LOCAL_LOCK_WAIT") or str(4 * 3600)), float(env.get("KINOWO_MEASURE_LOCAL_POLL") or "5")


def waiting(name: str, holder: str, now: float, deadline: float, waited: bool, bound: float) -> str:
    """What to say on a failed try for a ref's lock: the first wait is announced, one past the deadline is a setup error."""
    if now >= deadline:
        raise Failed(f"{name} is still being resolved by pid {holder} after {bound:g}s "
                     "(KINOWO_MEASURE_LOCAL_LOCK_WAIT): stop that run, or it is hung")
    return "" if waited else f"{TOOL}: {name} is being resolved by pid {holder}: waiting for it"


def first_exception(lines: Sequence[str]) -> str:
    """The first line naming an exception, and the line after it."""
    return next(("\n".join(lines[i:i + 2]) for i, line in enumerate(lines) if EXCEPTION.search(line)), "")

def chosen_recording(requested: str, laid: Iterable[str], cache: str) -> str:
    """The asked recording, else the newest numbered one among the laid corpora."""
    runs = [int(run) for run in (corpus.split(os.sep)[-6] for corpus in laid) if re.fullmatch(r"[0-9]+", run)]
    if requested:
        return requested
    if not runs:
        raise Failed(f"no laid recording in {cache}/recordings (lay one with scripts/identity-slice first)")
    return str(max(runs))

def countries_in(requested: List[str], directories: Iterable[str]) -> List[str]:
    """The asked countries, else every country the recording holds an enrichment tree for."""
    return requested or [os.path.basename(d)[len("enrichment-"):] for d in directories]
