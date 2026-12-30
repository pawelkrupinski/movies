"""WHAT THE HOOK'S RUN DECIDES, over values it already read (pre_push_run reads, asks these, then acts): where the push comes
from, the step after the selection, the exit a failed run has, and the checks --verify-only adds. No git, no process, no file."""
from __future__ import annotations

from enum import Enum
from typing import List, Mapping, NamedTuple, Optional, Sequence

from pre_push_hook.pre_push_names import DRY_RUNS

STALLED = 75
MEASURE_CACHE = "RATCHETS_MEASURE_CACHE"  # the shared ratchets library's measure cache (ratchets.measure_cache), off unless named
STALE_MEASURE_DAYS = 14


def measure_cache_dir(common_dir: str, env: "Mapping[str, str]") -> Optional[str]:
    """Where the checks keep the library's per-file measures: the checkout family's own git dir, so every worktree and every
    check shares them (a measure is keyed by the file's text and the library's code, so a hit is the same answer, never a stale
    one). None when the caller named one already or there is no git dir."""
    return None if env.get(MEASURE_CACHE) or not common_dir else f"{common_dir}/kinowo-cache/ratchets-measure"


class PushSource(Enum):
    """Where a push's ranges come from."""
    GIT_STDIN = "git hands them on stdin"
    DRY_RANGE = "a dry run names them (--range A..B)"
    DRY_WITHOUT_RANGE = "a dry run that names none"


def push_source(args: Sequence[str]) -> PushSource:
    if not (args[:1] and args[0] in DRY_RUNS):
        return PushSource.GIT_STDIN
    return PushSource.DRY_WITHOUT_RANGE if len(args) < 2 else PushSource.DRY_RANGE


def squash_guarded(to_main: bool, agentctl_installed: bool) -> bool:
    """agentctl's squash guard speaks for a push to main, where it is installed."""
    return to_main and agentctl_installed


class Next(Enum):
    """What follows the selection."""
    LIST_CHECKS = "PREPUSH_LIST=1 prints them"
    NOTHING_TO_RUN = "no check is selected"
    RUN_CHECKS = "the selected checks run"


def next_after_selection(list_asked: Optional[str], checks: Sequence[str], fast_only: bool) -> Next:
    if list_asked == "1":
        return Next.LIST_CHECKS
    return Next.NOTHING_TO_RUN if not checks and not fast_only else Next.RUN_CHECKS


def blocked_status(failed: Sequence[str], stalled: Sequence[str]) -> int:
    """The run's exit: 0 when no check failed, 75 when one stalled, else 1."""
    if not failed:
        return 0
    return STALLED if stalled else 1


class VerifyExtras(NamedTuple):
    """--verify-only's additions to the selection: the repo-wide readers flag the checks read, and the checks."""
    readers: str
    checks: List[str]


def verify_extras(readers_hold: bool, unit_plan: Optional[List[str]], checks: Sequence[str]) -> VerifyExtras:
    """THE REPO-WIDE SELF-TESTS a changed path's readers hold (`scripttests` added), and the touched modules' unit tests
    (`sbt` first, unless it is selected)."""
    chosen = [*checks, "scripttests"] if readers_hold else list(checks)
    return VerifyExtras("1" if readers_hold else "", ["sbt", *chosen] if unit_plan and "sbt" not in chosen else chosen)


def blocked_notes(failed: Sequence[str], seconds: int, baseline_note: str) -> List[str]:
    """What to warn of a blocked push: the baseline's note when there is one, then the failed checks and how to bypass."""
    blocked = (f"blocked by:{''.join(' ' + c for c in failed)} ({seconds}s). Fix, or bypass "
               f"with PREPUSH_SKIP=\"{' '.join(failed)}\" / --no-verify.")
    return [baseline_note, blocked] if baseline_note else [blocked]


def clear_note(known: Sequence[str], seconds: int) -> str:
    """The pass's line: all clear, naming main's own known red checks when some failed only there."""
    if known:
        return f"all clear but main's own known red:{''.join(' ' + c for c in known)} ({seconds}s)"
    return f"all clear ({seconds}s)"


def long_run_note(args: Sequence[str], took: int, limit: int) -> str:
    """What to say of a hook that held the push's connection open `took` seconds, `limit` or more; nothing (empty) for a
    dry run (--range, --checks-only: no connection) or a quick one."""
    if args[:1] and args[0] in ("--range", "--checks-only") or took < limit:
        return ""
    remote = args[0] if args else "<remote>"
    return (f"this hook ran {took}s with the push's connection open (git connects first): if the push now "
            "dies with \"closed by remote host\" / \"Broken pipe\" / \"unexpected disconnect\", run the same "
            "git push again -- this pass is stored and is reused in seconds. Next time check first: "
            f"scripts/hooks/pre-push --range {remote}/main..HEAD, then git push")


def remote_and_url(args: Sequence[str]) -> List[str]:
    """The remote and URL git hands the hook (`origin` and none when it hands none)."""
    return [args[0] if args else "origin", args[1] if len(args) > 1 else ""]


def run_banner(checks: Sequence[str], paths: Sequence[str]) -> str:
    """The line before the checks run: which, and for how many changed paths."""
    return f"{' '.join(checks)} — for {len(paths) or 1} changed path(s)"
