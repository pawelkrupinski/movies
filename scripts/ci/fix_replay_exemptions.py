#!/usr/bin/env python3
"""THE WEEKLY FIX-REPLAY EXEMPTION LIST (the owner, 2026-11-20: "3 approve and enforce for gate reds").

A `Fixes-Red:` commit for a gate red (Main, Identity model convergence, Identity takes) carries `Fix-Replay:
<command>`, which agentctl's land runs at origin/main and at the fix (base=FAIL head=PASS), or the escape hatch
`Fix-Replay: none — <why>` for a red that genuinely cannot replay (infra, a CI-only race). The escape hatches are
listed weekly for the owner, beside the coupling exemptions (.github/workflows/coupling-exemptions.yml), so he can
judge each reason.

  scripts/ci/fix_replay_exemptions.py [--since 7d] [--rev REV]

prints, as Markdown, each commit of REV (default origin/main, else HEAD) since `since` whose final trailer block holds
`Fix-Replay: none ...`: its date, sha, the reds it names and the reason. Exit 0 always (a report, never a gate)."""

from __future__ import annotations

import argparse
import os
import re
import sys
from typing import List, NamedTuple, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import tool_git  # noqa: E402

NONE = re.compile(r"(?i)^none\b\s*(?:—|–|--|-|:)?\s*(.*)$")
FIELD, RECORD = "\x1f", "\x1e"


class Exemption(NamedTuple):
    day: str
    sha: str
    subject: str
    fixes: str
    reason: str


GIT = tool_git.Git.here()
git = GIT.text


def default_rev() -> str:
    return "origin/main" if GIT.ok("rev-parse", "-q", "--verify", "origin/main", quiet=True) else "HEAD"


def git_since(since: str) -> str:
    """`--since=` for git log: `7d` as `7 days ago`, anything else as given."""
    days = re.fullmatch(r"(\d+)d", since)
    return f"--since={days.group(1)} days ago" if days else f"--since={since}"


def weekly_options(argv: List[str], description: str) -> Tuple[str, str]:
    """A weekly list's command line, `[--since 7d] [--rev REV]`: (since, the rev, origin/main else HEAD by default)."""
    parser = argparse.ArgumentParser(description=description)
    parser.add_argument("--since", default="7d")
    parser.add_argument("--rev", default="")
    args = parser.parse_args(argv)
    return args.since, args.rev or default_rev()


def _commit_records(since: str, rev: str) -> List[List[str]]:
    """The columns (sha, day, subject, Fixes-Red, Fix-Replay) of each commit of rev since `since`, oldest first."""
    fmt = FIELD.join(("%H", "%cs", "%s", "%(trailers:key=Fixes-Red,valueonly,unfold,separator=%x2c )",
                      "%(trailers:key=Fix-Replay,valueonly,unfold,separator=%x1d)")) + RECORD
    records = git("log", "--reverse", git_since(since), f"--format={fmt}", rev).split(RECORD)
    return [cols for cols in (record.strip("\n").split(FIELD) for record in records) if len(cols) >= 5]


def exemptions(since: str, rev: str) -> List[Exemption]:
    """The `Fix-Replay: none` trailers (git's own trailer parse: the final block only) of rev's commits since `since`
    (`7d`, or anything `git log --since` reads), oldest first."""
    out = []
    for sha, day, subject, fixes, replays in (cols[:5] for cols in _commit_records(since, rev)):
        for value in replays.split("\x1d"):
            m = NONE.match(value.strip())
            if value.strip() and m:
                out.append(Exemption(day, sha, subject, fixes.strip() or "-", m.group(1).strip()))
    return out


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: List[str]) -> int:
    since, rev = weekly_options(argv, DOCSTRING.splitlines()[0])
    found = exemptions(since, rev)
    print(f"# Fix-Replay exemptions since {since} (on {rev})\n")
    for e in found:
        print(f"- {e.day} {e.sha[:9]} Fixes-Red: {e.fixes}: {e.reason}")
        print(f"  commit: {e.subject}")
    if not found:
        print("No `Fix-Replay: none` exemptions.")
    print("\nEach is a gate red's fix landed without a replay agentctl ran; a reason you do not accept: say so, and the "
          "next fix of that kind replays.")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
