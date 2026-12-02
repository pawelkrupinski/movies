#!/usr/bin/env python3
"""THE WEEKLY DESIGN-TRAILER LIST (the owner, 2026-11-30: the `Design: <why>` escape stays, listed weekly like the
coupling exemptions).

A new direct effect outside an adapter, a new mixed function, an adapter row added -- each lands only with `Design:
<why>` in the commit's final trailer block (CLAUDE.md, "Injected effects"). The escapes are listed every Monday beside
the coupling exemptions (.github/workflows/coupling-exemptions.yml), so the owner can judge each reason.

  scripts/ci/design_trailers.py [--since 7d] [--rev REV]

prints, as Markdown, each commit of REV (default origin/main, else HEAD) since `since` whose final trailer block holds
`Design:` (scripts/ci/trailers.py's reading): its date, sha, subject, the reason, and the design rows it added (the
lines it added to DESIGN_TABLES). Exit 0 always (a report, never a gate)."""

from __future__ import annotations

import os
import sys
from collections import Counter
from typing import List, NamedTuple, Optional

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import fix_replay_exemptions  # noqa: E402  (its weekly command line; it puts scripts/lib on the path)
import tool_git  # noqa: E402
import trailers  # noqa: E402

DESIGN_TABLES = ("test/resources/design-baseline.tsv", "test/resources/design-exemptions.tsv",
                 "test/resources/design-rules.tsv", "test/resources/scala-mixed-baseline.tsv",
                 "test/resources/sleep-exceptions.tsv", "test/resources/synchronized-baseline.tsv")

ROWS_SHOWN = 20  # a commit freezing a whole measure adds hundreds: the first ones, then a count


class Escape(NamedTuple):
    day: str
    sha: str
    subject: str
    reason: str
    rows: List[str]  # `<table>: <row>` for each row the commit added


def added_rows(before: str, after: str) -> List[str]:
    """The rows (comments and blank lines aside) `after` holds more of than `before`, in `after`'s order."""
    left = Counter(before.splitlines())
    rows = []
    for line in after.splitlines():
        if left[line]:
            left[line] -= 1
        elif line.strip() and not line.startswith("#"):
            rows.append(line)
    return rows


def escape(sha: str, day: str, repo: tool_git.GitRepo) -> Optional[Escape]:
    """`sha` as an Escape when its final trailer block carries `Design:`, else None."""
    if not trailers.carries(sha, "Design", repo):
        return None
    reason = " ".join(value.strip() for value in repo.trailer_values(sha, "Design"))
    rows = [f"{os.path.basename(path)}: {row}" for path in DESIGN_TABLES
            for row in added_rows(trailers.text_at(f"{sha}^", path, repo), trailers.text_at(sha, path, repo))]
    return Escape(day, sha, repo.subject(sha), reason, rows)


def listing(escapes: List[Escape], since: str, rev: str) -> str:
    lines = [f"# Design: trailers since {since} (on {rev})", ""]
    for e in escapes:
        lines.append(f"- {e.day} {e.sha[:9]} {e.subject}")
        lines.append(f"  Design: {e.reason}")
        lines += [f"  + {row}" for row in e.rows[:ROWS_SHOWN]] or ["  (no design row added)"]
        if len(e.rows) > ROWS_SHOWN:
            lines.append(f"  ... and {len(e.rows) - ROWS_SHOWN} more row(s): git show {e.sha[:9]}")
    if not escapes:
        lines.append("No `Design:` trailers.")
    lines += ["", "Each is a new effect, mixed function or adapter row landed on its reason; a reason you do not accept: "
              "say so, and the next change of that kind injects the effect instead."]
    return "\n".join(lines) + "\n"


def commits_since(git: tool_git.Git, since: str, rev: str) -> List[List[str]]:
    """(sha, day) of each commit of rev since `since` (`7d`, or anything `git log --since` reads), oldest first."""
    return [line.split(" ", 1) for line in git.lines("log", "--reverse", fix_replay_exemptions.git_since(since),
                                                     "--format=%H %cs", rev)]


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: List[str]) -> int:
    since, rev = fix_replay_exemptions.weekly_options(argv, DOCSTRING.splitlines()[0])
    git, repo = tool_git.Git.here(), tool_git.SubprocessGitRepo.here()
    found = [e for sha, day in commits_since(git, since, rev) if (e := escape(sha, day, repo)) is not None]
    sys.stdout.write(listing(found, since, rev))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
