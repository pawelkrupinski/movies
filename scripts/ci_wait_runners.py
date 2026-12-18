"""THE EFFECT EDGE of ci-wait (ci_wait.py decides, this runs): gh and git through the injected Runner, each bounded --
gh at CI_WAIT_GH_TIMEOUT (60 s), git at 30 s -- and the answers as plain values (an exit status and stdout, an Ancestry)."""
from __future__ import annotations

import enum
import re
import sys
from typing import Callable, List, Mapping, Tuple

import tool_process
from tool_process import Captured, Command, Runner

GhRun = Callable[[List[str]], Tuple[int, str]]  # gh's arguments -> (exit status, stdout)
GitCheck = Callable[[str, str], "Ancestry"]  # (base, head) -> whether head is base or a descendant of it


def gh_timeout_of(env: Mapping[str, str]) -> float:
    return float(env.get("CI_WAIT_GH_TIMEOUT", "60"))


def max_misses_of(env: Mapping[str, str]) -> int:
    return int(env.get("CI_WAIT_MAX_MISSES", "10"))


def gh_answer(argv: List[str], done: Captured) -> Tuple[int, str, str]:
    """gh's answer as (exit status, stdout, the line to say, "" for none): a timeout is 124, a gh that cannot be run 127."""
    if done.code == tool_process.TIMED_OUT:
        return 124, "", ""
    if done.code in (tool_process.NOT_FOUND, tool_process.NOT_EXECUTABLE):
        return 127, done.stderr, ""
    failed = done.code != 0 and bool(done.stderr.strip())
    return done.code, done.stdout, f"gh {' '.join(argv[:2])}: {done.stderr.strip().splitlines()[-1]}" if failed else ""


def gh_runner(runner: Runner, env: Mapping[str, str]) -> GhRun:
    """(argv) -> (exit status, stdout): gh, ended once it outlasts CI_WAIT_GH_TIMEOUT (124, as `bounded` says it)."""
    gh, gh_timeout = env.get("KINOWO_GH") or "gh", gh_timeout_of(env)

    def run(argv: List[str]) -> Tuple[int, str]:
        status, out, note = gh_answer(argv, runner.capture(Command([gh] + argv, env, closed_stdin=True, timeout=gh_timeout)))
        if note:
            say(note)
        return status, out
    return run


def say(message: str) -> None:
    print(f"ci-wait: {message}", file=sys.stderr, flush=True)


class Ancestry(enum.Enum):
    """Whether one commit is another or a descendant of it."""
    DESCENDS = "descends"
    DIVERGES = "diverges"
    UNKNOWN = "unknown"  # a commit this checkout lacks, GitHub unreachable: asked again, never taken for no


def never_asked(base: str, head: str) -> Ancestry:
    """The ancestry check of a wait that never follows a cancelled run (follow=False asks no commit's lineage)."""
    return Ancestry.UNKNOWN


def git_check(runner: Runner, env: Mapping[str, str]) -> GitCheck:
    """(base, head) -> whether head descends from base, by this checkout's own git (bounded at 30 s)."""

    def check(base: str, head: str) -> Ancestry:
        done = runner.capture(Command(["git", "merge-base", "--is-ancestor", base, head], env, timeout=30))
        return {0: Ancestry.DESCENDS, 1: Ancestry.DIVERGES}.get(done.code, Ancestry.UNKNOWN)  # 128: a commit this checkout lacks
    return check


def resolve_sha(ref: str, runner: Runner, env: Mapping[str, str]) -> str:
    if re.fullmatch(r"[0-9a-f]{40}", ref):
        return ref
    done = runner.capture(Command(["git", "rev-parse", "--verify", "--quiet", ref + "^{commit}"], env, timeout=30))
    if done.code != 0:
        raise SystemExit(f"ci-wait: --sha {ref}: not a commit this checkout knows (give the full 40-character sha)")
    return done.stdout.strip()
