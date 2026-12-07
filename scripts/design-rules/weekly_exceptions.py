#!/usr/bin/env python3
# Purpose: The weekly exception report: every row added to an exception table and every `Design:` trailer of the week, one list (a report, never a gate)
"""THE WEEKLY EXCEPTION REPORT (the owner, 2026-11-19 and 2026-11-30: agents may exempt a class or take a `Design:`
escape on two conditions -- a specific reason, and the rows listed weekly so he can strike what he does not accept).
ONE listing over the registry of exception tables (exception_tables.py), where the coupling exemptions' and the design
trailers' listings were two:

  scripts/design-rules/weekly_exceptions.py [--since 7d] [--rev REV] [--standing]

prints, as Markdown, a count summary, then each commit of REV (default origin/main, else HEAD) since `since`, NEWEST FIRST,
that adds a row to an exception table or whose final trailer block holds one of the escape trailers (`Design:`,
`Coupling:`, `Complexity:`, `Length:`, `Duplication:`, `Typing:`, `Naming:`): its date, sha and subject, the trailer values
that admit it, and the rows it added (`+ <table>: <the row>`: the rows still standing, the first ROWS_SHOWN, then a count; a row
the table no longer holds is counted as struck since, not listed). A trailer's commit also lists the rows it ADDED or RAISED in the ratchet baselines
that trailer admits (WATCHED; a baseline the commit created is one line, a fall is no row). A commit adding an `adapter` row
to design-rules.tsv is listed too, trailer or not, with the reason from its message. `--standing` instead prints the
MONTHLY listing: every row standing in the tables that keep an exception on purpose (Table.standing). Exit 0 always."""
from __future__ import annotations

import os
import re
import sys
from collections import Counter
from typing import Dict, List, NamedTuple, Sequence, Set, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (importing it puts the engine and the seams on the path)
import exception_tables  # noqa: E402
import exemptions  # noqa: E402
import fix_replay_exemptions  # noqa: E402  (its weekly command line)
import tool_git  # noqa: E402
import trailers  # noqa: E402

SCRIPTS = table_cli.SCRIPTS  # table_cli is imported for the path it sets up; this is the name that keeps the import read
ROWS_SHOWN = 8  # a commit freezing a whole measure adds hundreds: the first ones, then a count
STRUCK = " (struck since)"
REASON_PREFIX = "adapter reason"


class Listed(NamedTuple):
    day: str
    sha: str
    subject: str
    trailer_lines: List[str]  # `<Trailer>: <value>` of each trailer that admits the commit
    rows: List[str]           # `<table>: <row>[ (struck since)]` of each row it added


def added_lines(before: str, after: str) -> List[str]:
    """The rows (comments and blank lines aside) `after` holds more of than `before`, in `after`'s order."""
    left = Counter(before.splitlines())
    rows: List[str] = []
    for line in after.splitlines():
        if left[line]:
            left[line] -= 1
        elif line.strip() and not line.startswith("#"):
            rows.append(line)
    return rows


def keyed_additions(before: str, after: str, now: str) -> List[str]:
    """The rows of `after` whose (kind, key) `before` lacked, or whose limit it raised (the two a trailer must admit), each
    marked once `now` (the table at REV) lacks the key."""
    old, current = exemptions.parse(before), exemptions.parse(now)
    old_limits, new_limits = exemptions.limits(before), exemptions.limits(after)
    keys = {key for key in exemptions.parse(after)
            if key not in old or exemptions.loosened(old_limits.get(key), new_limits.get(key))}
    return [line + ("" if tuple(line.split("\t")[:2]) in current else " (struck since)")
            for line in added_lines(before, after) if tuple(line.split("\t")[:2]) in keys]


def table_rows(sha: str, table: exemptions.Table, rev: str, repo: tool_git.GitRepo, touched: Set[str]) -> List[str]:
    """The rows commit `sha` adds to `table` (all of them, in the commit creating it), as the report's lines."""
    if table.path not in touched:
        return []
    before, after = trailers.text_at(f"{sha}^", table.path, repo), trailers.text_at(sha, table.path, repo)
    if not after:
        return []
    return [f"{os.path.basename(table.path)}: {row}" for row in keyed_additions(before, after, trailers.text_at(rev, table.path, repo))]


def risen_rows(before: str, after: str) -> List[str]:
    """The rows of `after` whose (kind, key) `before` lacked or whose last column (a number) it raised: a fall or an
    untouched row is no addition."""
    old = {tuple(line.split("\t")[:2]): line.split("\t")[-1] for line in before.splitlines() if line.strip() and not line.startswith("#")}
    return [line for line in added_lines(before, after)
            if (key := tuple(line.split("\t")[:2])) not in old or _raised(old[key], line.split("\t")[-1])]


def _raised(was: str, now: str) -> bool:
    try:
        return float(now) > float(was)
    except ValueError:
        return False


def marked(row: str, now: str) -> str:
    """`row` marked struck when its (kind, key) is gone from `now`, the table's text at REV."""
    keys = {tuple(line.split("\t")[:2]) for line in now.splitlines()}
    return row + ("" if tuple(row.split("\t")[:2]) in keys else STRUCK)


def watched_rows(sha: str, trailer: str, rev: str, repo: tool_git.GitRepo, touched: Set[str]) -> List[str]:
    out: List[str] = []
    for path in (p for p in exception_tables.WATCHED.get(trailer, ()) if p in touched):
        before, after, now = trailers.text_at(f"{sha}^", path, repo), trailers.text_at(sha, path, repo), trailers.text_at(rev, path, repo)
        name = os.path.basename(path)
        if not before:
            out.append(f"{name}: created with {len([x for x in after.splitlines() if x.strip() and not x.startswith('#')])} rows" + ("" if now else STRUCK))
        else:
            out += [f"{name}: {marked(row, now)}" for row in risen_rows(before, after)]
    return out


ADAPTER_RULES = "test/resources/design-rules.tsv"
REASON_SHOWN = 300
TRAILER_LINE = re.compile(r"^[A-Za-z][A-Za-z-]*: ")


def adapter_rows(sha: str, rev: str, repo: tool_git.GitRepo, touched: Set[str]) -> List[str]:
    """The `adapter` rows commit `sha` adds to the design rules: an adapter is a module allowed to touch the world directly,
    so each new one is listed whatever trailer the commit carries (the owner, 2026-12-03), to be struck."""
    if ADAPTER_RULES not in touched:
        return []
    added = added_lines(trailers.text_at(f"{sha}^", ADAPTER_RULES, repo), trailers.text_at(sha, ADAPTER_RULES, repo))
    now = trailers.text_at(rev, ADAPTER_RULES, repo)
    return [f"{os.path.basename(ADAPTER_RULES)}: {marked(row, now)}" for row in added if row.startswith("adapter\t")]


def reason_of(sha: str, repo: tool_git.GitRepo) -> str:
    """The first paragraph of the commit's message body (its subject and trailers aside), on one line."""
    blocks = repo.message(sha).strip().split("\n\n")[1:]
    if blocks and all(TRAILER_LINE.match(line) for line in blocks[-1].splitlines()):
        blocks = blocks[:-1]  # the final trailer block
    body = next((" ".join(b.split()) for b in blocks if b.strip()), "")
    return body if len(body) <= REASON_SHOWN else body[:REASON_SHOWN - 1] + "…"


def admitting(sha: str, trailer_names: Sequence[str], repo: tool_git.GitRepo) -> List[str]:
    """`<Trailer>: <value>` for each of the commit's final-block trailers named."""
    return [f"{name}: {'; '.join(v.strip() for v in repo.trailer_values(sha, name) if v.strip())}"
            for name in trailer_names if " ".join(repo.trailer_values(sha, name)).strip()]


def trailer_names(escapes: List[str], by_table: Dict[str, List[str]]) -> List[str]:
    """The trailers that admit a commit: the escapes it carries, then those of each table it added rows to."""
    return list(dict.fromkeys(escapes + [name for t in exception_tables.TABLES if by_table[t.path] for name in t.trailers]))


def listed_rows(sha: str, rev: str, by_table: Dict[str, List[str]], escapes: List[str], adapters: List[str],
                repo: tool_git.GitRepo, touched: Set[str]) -> List[str]:
    """Every row a commit is listed for: each table's, the escape trailers' watched baselines', then its adapter rows (once)."""
    rows = [row for t in exception_tables.TABLES for row in by_table[t.path]]
    rows += [row for name in escapes for row in watched_rows(sha, name, rev, repo, touched)]
    return rows + [row for row in adapters if row not in rows]


def listed(sha: str, day: str, touched: Set[str], rev: str, repo: tool_git.GitRepo) -> "Listed | None":
    """`sha` as a Listed when it adds a row to an exception table or carries an escape trailer, else None."""
    by_table = {t.path: table_rows(sha, t, rev, repo, touched) for t in exception_tables.TABLES}
    escapes = [name for name in exception_tables.ESCAPE_TRAILERS if trailers.carries(sha, name, repo)]
    adapters = adapter_rows(sha, rev, repo, touched)
    if not escapes and not adapters and not any(by_table.values()):
        return None
    rows = listed_rows(sha, rev, by_table, escapes, adapters, repo, touched)
    lines = admitting(sha, trailer_names(escapes, by_table), repo)
    if adapters:
        lines.append(f"{REASON_PREFIX} (commit message): {reason_of(sha, repo) or 'none given'}")
    return Listed(day, sha, repo.subject(sha), lines, rows)


def summary(found: List[Listed]) -> str:
    """The count line on top: commits, rows added and how many still stand, commits per trailer (pure)."""
    rows = [row for e in found for row in e.rows]
    struck = sum(row.endswith(STRUCK) for row in rows)
    names = Counter(line.split(":", 1)[0] for e in found for line in e.trailer_lines if not line.startswith(REASON_PREFIX))
    by_trailer = ", ".join(f"{name} {n}" for name, n in sorted(names.items(), key=lambda item: (-item[1], item[0]))) or "none"
    return (f"Summary: {len(found)} commit(s) listed; {len(rows)} row(s) added, {len(rows) - struck} still standing, "
            f"{struck} struck since; commits per trailer: {by_trailer}.")


def entry_lines(e: Listed) -> List[str]:
    """One commit's lines: its trailers, then the rows still standing (the first ROWS_SHOWN) -- a struck row is no longer an
    exception to review, so it is only counted (pure)."""
    standing = [row for row in e.rows if not row.endswith(STRUCK)]
    lines = [f"- {e.day} {e.sha[:9]} {e.subject}"]
    lines += [f"  {line}" for line in e.trailer_lines]
    lines += [f"  + {row}" for row in standing[:ROWS_SHOWN]]
    if len(standing) > ROWS_SHOWN:
        lines.append(f"  ... and {len(standing) - ROWS_SHOWN} more standing row(s): git show {e.sha[:9]}")
    if len(standing) < len(e.rows):
        lines.append(f"  ({len(e.rows) - len(standing)} of its {len(e.rows)} row(s) struck since)")
    return lines


def listing(found: List[Listed], since: str, rev: str) -> str:
    """The report, the newest commit first (pure)."""
    lines = [f"# Exception rows and trailers since {since} (on {rev})", ""]
    if not found:
        lines.append("No exception rows added and no `Design:` trailers.")
    else:
        lines += [summary(found), ""]
        for e in reversed(found):
            lines += entry_lines(e)
    lines += ["", "Each is a row an agent excepted from a rule, or a new effect, mixed function or adapter row landed on its reason; "
              "to strike one, drop its row (no trailer needed) and cut the code below the rule; a reason you do not accept: say so."]
    return "\n".join(lines) + "\n"


def commits_since(git: tool_git.Git, since: str, rev: str) -> List[Tuple[str, str, Set[str]]]:
    """(sha, day, the paths it changed) of each commit of rev since `since` (`7d`, or anything `git log --since` reads), oldest first."""
    out: List[Tuple[str, str, Set[str]]] = []
    for line in git.lines("log", "--reverse", fix_replay_exemptions.git_since(since), "--format=%x01%H %cs", "--name-only", rev):
        if line.startswith("\x01"):
            sha, day = line[1:].split(" ", 1)
            out.append((sha, day, set()))
        elif line:
            out[-1][2].add(line)
    return out


def standing_listing(rev: str, repo: tool_git.GitRepo) -> str:
    """THE MONTHLY LISTING (the owner, 2026-12-03): every row standing in the tables that keep an exception on purpose
    (`Table.standing`: the mixed rows kept as thin dispatch), each with its date and reason, so he can strike one."""
    lines = [f"# Standing kept exceptions (on {rev})", ""]
    for table in (t for t in exception_tables.TABLES if t.standing):
        rows = exemptions.parse(trailers.text_at(rev, table.path, repo))
        lines.append(f"## {table.standing} ({os.path.basename(table.path)}): {len(rows)}")
        lines += [f"- {key} (added {added}): {why}" for (_, key), (added, why) in sorted(rows.items())] or ["- none"]
        lines.append("")
    lines.append("To strike one, drop its row and split the method (decision up, IO down); a reason you do not accept: say so.")
    return "\n".join(lines) + "\n"


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: List[str]) -> int:
    standing = "--standing" in argv
    since, rev = fix_replay_exemptions.weekly_options([a for a in argv if a != "--standing"], DOCSTRING.splitlines()[0])
    git, repo = tool_git.Git.here(), tool_git.SubprocessGitRepo.here()
    if standing:
        sys.stdout.write(standing_listing(rev, repo))
        return 0
    found = [e for sha, day, touched in commits_since(git, since, rev) if (e := listed(sha, day, touched, rev, repo)) is not None]
    sys.stdout.write(listing(found, since, rev))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
