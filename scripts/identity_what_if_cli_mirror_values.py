"""THE VALUES of scripts/identity_what_if_cli_mirror.py: freshness's report read, a fence file's line and what becomes of
it, and when a mirror is far enough behind to drain. No IO here (the clock is a parameter)."""
from __future__ import annotations

import enum
import hashlib
import re
from typing import Optional, Tuple

DIGITS = re.compile(r"^[0-9]+$")
FENCE_PREFIX = "what-if-"


def field_of(report: str, kind: str, cc: str, column: int) -> str:
    """awk's `$1 == kind && $2 == cc { print $column }` over the report."""
    found = [f[column] if len(f) > column else "" for f in (line.split() for line in report.split("\n"))
             if len(f) > 1 and f[0] == kind and f[1] == cc]
    return "\n".join(found)


def generation_of(report: str, cc: str) -> Tuple[str, str]:
    """(the pinned generation, why there is none): `<seed generation>-tail<digest of the tail position>`, or the bare
    `seeding` / `reseed-due`; the reason names what freshness's report lacked."""
    gen, tail = field_of(report, "GENERATION", cc, 2), field_of(report, "TAIL", cc, 2)
    if not gen:
        return "", f"{cc}: mirror not ready: freshness reported no seed generation"
    if gen in ("seeding", "reseed-due"):
        return gen, ""
    if not tail:
        return "", f"{cc}: mirror not ready: freshness reported no tail position"
    return f"{gen}-tail{hashlib.sha1(tail.encode()).hexdigest()[:12]}", ""


def not_ready(cc: str, generation: str) -> str:
    """Why a mirror at `generation` cannot be pinned to, empty when it can: a seed is in flight, or a re-seed is due."""
    if generation == "seeding":
        return (f"{cc}: mirror not ready: a seed is in flight (or died, leaving a torn copy): its collections are "
                f"fragments until it finishes -- wait for scripts/local-mirror/freshness {cc} to stop warning, then run again")
    if generation == "reseed-due":
        return (f"{cc}: mirror not ready: its stream state is gone and a re-seed is due -- wait for it to finish "
                f"(scripts/local-mirror/freshness {cc}), then run again")
    return ""


def generation_drift(cc: str, pinned: str, now: str, when: str) -> str:
    """What the mirror did since `pinned`, as a harness error; empty when it is still at `pinned`."""
    if now == pinned:
        return ""
    if now.split("-tail")[0] == pinned.split("-tail")[0]:
        return (f"{cc}: the mirror tailed a write during the run (generation {pinned} before the base, {now} {when}): "
                "the sides read different corpora, so no take is reported moved and nothing is recorded -- its fence "
                "did not hold (is the mirror service running a checkout with scripts/local-mirror/fence-rule.js? a "
                "fence older than its limits?); run again")
    return (f"{cc}: the mirror was re-seeded during the run (generation {pinned} before the base, {now} {when}): "
            "the sides read different corpora, so no take is reported moved and nothing is recorded -- run again "
            f"once scripts/local-mirror/freshness {cc} is quiet")


def unparsed_lines(report: str) -> str:
    """The report's lines that are no GENERATION or TAIL line: what freshness said besides, to be shown as it said it."""
    return "".join(line + "\n" for line in report.rstrip("\n").split("\n")
                   if line and not re.match(r"^(GENERATION|TAIL) ", line))


def behind_of(synced: str, now: int) -> str:
    """The seconds the tail's last change (ms since the epoch) lies behind `now`, `?` without one."""
    return str(int(now - int(synced) / 1000)) if DIGITS.match(synced) else "?"


def tail_state_of(report: str, cc: str, now: int) -> Optional[Tuple[str, str]]:
    """(tail position, seconds behind or `?`) of `cc`'s first TAIL line of freshness's report."""
    for line in report.split("\n"):
        f = line.split() + ["", ""]
        if f[0] == "TAIL" and f[1] == cc:
            return f[2], behind_of(f[3], now)
    return None


def behind_of_state(state: Optional[Tuple[str, str]]) -> str:
    return state[1] if state else ""


def tail_position_and_behind(state: Optional[Tuple[str, str]]) -> Tuple[str, str]:
    return state if state else ("", "")


def needs_drain(behind: str, drain_minutes: int) -> bool:
    """Whether a mirror `behind` seconds is past the drain limit (no number: never)."""
    return bool(DIGITS.match(behind)) and int(behind) > drain_minutes * 60


def is_fence_name(name: str) -> bool:
    return name.startswith(FENCE_PREFIX)


def parse_fence(first_line: str) -> Tuple[str, str]:
    """(expiry, kind) of a fence file's `<expiry> <kind>` line; empty strings where it has none."""
    parts = first_line.split(None, 1)
    return (parts[0] if parts else ""), (parts[1].strip() if len(parts) > 1 else "")


def is_expired(expiry: str, now: int) -> bool:
    """`[ "${expiry:-0}" -le now ]`: an expiry that is no number is no answer, never expired."""
    value = expiry or "0"
    return bool(re.match(r"^-?[0-9]+$", value)) and int(value) <= now


class FenceFate(enum.Enum):
    REMOVE = "expired, or a dead run's"
    OTHER_RUN = "another live run's"
    KEEP = "this run's, or a live linger"


def fence_fate(expired: bool, kind: str, holder_alive: bool, own: bool) -> FenceFate:
    if expired or not holder_alive:
        return FenceFate.REMOVE
    return FenceFate.OTHER_RUN if kind == "run" and not own else FenceFate.KEEP
