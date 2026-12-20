#!/usr/bin/env python3
# Purpose: The weekly exception report: every row added to an exception table and every `Design:` trailer of the week, one list (a report, never a gate)
"""THE WEEKLY EXCEPTION REPORT (the owner, 2026-11-19 and 2026-11-30: agents may exempt a class or take a `Design:`
escape on two conditions -- a specific reason, and the rows listed weekly so he can strike what he does not accept).
ONE listing over the registry of exception tables (exception_tables.py), where the coupling exemptions' and the design
trailers' listings were two:

  scripts/design-rules/weekly_exceptions.py [--since 7d] [--rev REV] [--standing] [--commit SHA --json]

prints, as Markdown, a count summary, then each commit of REV (default origin/main, else HEAD) since `since`, NEWEST FIRST,
that adds a row to an exception table or whose final trailer block holds one of the escape trailers (`Design:`,
`Coupling:`, `Complexity:`, `Length:`, `Duplication:`, `Typing:`, `Naming:`): its date, sha and subject, the trailer values
that admit it, and the rows it added (`+ <table>: <the row>`: the rows still standing, the first ROWS_SHOWN, then a count; a row
the table no longer holds is counted as struck since, not listed). A trailer's commit also lists the rows it ADDED or RAISED in the ratchet baselines
that trailer admits (WATCHED; a baseline the commit created is one line, a fall is no row). A commit adding an `adapter` row
to design-rules.tsv is listed too, trailer or not, with the reason from its message. `--standing` instead prints the
MONTHLY listing: every row standing in the tables that keep an exception on purpose (Table.standing). `--families` instead
prints the families of implementations frozen in scala-family-baseline.tsv past its `family` limit, worst score first (the review lanes' work list).
Exit 0 always.

Each listed commit also shows its EXCEPTION REVIEW's verdict (exception_reviews.py: agentctl's `exception list --all --json`,
"not reviewed" when agentctl is absent). `--commit SHA --json` (repeatable) is the per-commit mode agentctl's reviewer reads:
a JSON list of {sha, parent, subject, day, escapes: [{trailer, reason}], rows, skipped: [{class, detail}]} -- the escapes and
rows a reviewer reads, and under `skipped` the classes the ratchet proves itself (pure-move, split, rename, fall)."""
from __future__ import annotations

import argparse
import json
import os
import re
import sys
from collections import Counter
from typing import Any, Dict, List, Mapping, NamedTuple, Sequence, Set, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # table_cli.py beside it, under `python3 -I` too
import table_cli  # noqa: E402  (importing it puts the engine and the seams on the path)
import exception_tables  # noqa: E402
import exception_reviews  # noqa: E402
import exemptions  # noqa: E402
import row_moves  # noqa: E402
import fix_replay_exemptions  # noqa: E402  (its weekly command line)
import tool_git  # noqa: E402
import trailers  # noqa: E402
from ratchets.tool_git import GitRepo  # noqa: E402  (the library's: the trailers readings take it, the seams' own GitRepo is another type)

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
    moved = set(row_moves.renamed(before, after))  # the rename rule keeps its row: no new exception
    keys = {key for key in exemptions.parse(after)
            if key not in old or exemptions.loosened(old_limits.get(key), new_limits.get(key))}
    return [line + ("" if tuple(line.split("\t")[:2]) in current else " (struck since)")
            for line in added_lines(before, after) if tuple(line.split("\t")[:2]) in keys and line not in moved]


def table_rows(sha: str, table: exemptions.Table, rev: str, repo: GitRepo, touched: Set[str]) -> List[str]:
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
    moved = set(row_moves.renamed(before, after))
    return [line for line in added_lines(before, after) if line not in moved
            and ((key := tuple(line.split("\t")[:2])) not in old or _raised(old[key], line.split("\t")[-1]))]


def _raised(was: str, now: str) -> bool:
    try:
        return float(now) > float(was)
    except ValueError:
        return False


def marked(row: str, now: str) -> str:
    """`row` marked struck when its (kind, key) is gone from `now`, the table's text at REV."""
    keys = {tuple(line.split("\t")[:2]) for line in now.splitlines()}
    return row + ("" if tuple(row.split("\t")[:2]) in keys else STRUCK)


def watched_rows(sha: str, trailer: str, rev: str, repo: GitRepo, touched: Set[str]) -> List[str]:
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


def adapter_rows(sha: str, rev: str, repo: GitRepo, touched: Set[str]) -> List[str]:
    """The `adapter` rows commit `sha` adds to the design rules: an adapter is a module allowed to touch the world directly,
    so each new one is listed whatever trailer the commit carries (the owner, 2026-12-03), to be struck."""
    if ADAPTER_RULES not in touched:
        return []
    added = added_lines(trailers.text_at(f"{sha}^", ADAPTER_RULES, repo), trailers.text_at(sha, ADAPTER_RULES, repo))
    now = trailers.text_at(rev, ADAPTER_RULES, repo)
    return [f"{os.path.basename(ADAPTER_RULES)}: {marked(row, now)}" for row in added if row.startswith("adapter\t")]


def reason_of(sha: str, repo: GitRepo) -> str:
    """The first paragraph of the commit's message body (its subject and trailers aside), on one line."""
    blocks = repo.message(sha).strip().split("\n\n")[1:]
    if blocks and all(TRAILER_LINE.match(line) for line in blocks[-1].splitlines()):
        blocks = blocks[:-1]  # the final trailer block
    body = next((" ".join(b.split()) for b in blocks if b.strip()), "")
    return body if len(body) <= REASON_SHOWN else body[:REASON_SHOWN - 1] + "…"


def admitting(sha: str, trailer_names: Sequence[str], repo: GitRepo) -> List[str]:
    """`<Trailer>: <value>` for each of the commit's final-block trailers named."""
    return [f"{name}: {'; '.join(v.strip() for v in repo.trailer_values(sha, name) if v.strip())}"
            for name in trailer_names if " ".join(repo.trailer_values(sha, name)).strip()]


def trailer_names(escapes: List[str], by_table: Dict[str, List[str]]) -> List[str]:
    """The trailers that admit a commit: the escapes it carries, then those of each table it added rows to."""
    return list(dict.fromkeys(escapes + [name for t in exception_tables.TABLES if by_table[t.path] for name in t.trailers]))


def listed_rows(sha: str, rev: str, by_table: Dict[str, List[str]], escapes: List[str], adapters: List[str],
                repo: GitRepo, touched: Set[str]) -> List[str]:
    """Every row a commit is listed for: each table's, the escape trailers' watched baselines', then its adapter rows (once)."""
    rows = [row for t in exception_tables.TABLES for row in by_table[t.path]]
    rows += [row for name in escapes for row in watched_rows(sha, name, rev, repo, touched)]
    return rows + [row for row in adapters if row not in rows]


def listed(sha: str, day: str, touched: Set[str], rev: str, repo: GitRepo) -> "Listed | None":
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


def entry_lines(e: Listed, reviews: Mapping[str, exception_reviews.Review]) -> List[str]:
    """One commit's lines: its trailers, its review's verdict (or that it has none), then the rows still standing (the
    first ROWS_SHOWN) -- a struck row is no longer an exception to review, so it is only counted (pure)."""
    standing = [row for row in e.rows if not row.endswith(STRUCK)]
    lines = [f"- {e.day} {e.sha[:9]} {e.subject}"]
    lines += [f"  {line}" for line in e.trailer_lines]
    lines.append(f"  {exception_reviews.review_line(e.sha, reviews)}")
    lines += [f"  + {row}" for row in standing[:ROWS_SHOWN]]
    if len(standing) > ROWS_SHOWN:
        lines.append(f"  ... and {len(standing) - ROWS_SHOWN} more standing row(s): git show {e.sha[:9]}")
    if len(standing) < len(e.rows):
        lines.append(f"  ({len(e.rows) - len(standing)} of its {len(e.rows)} row(s) struck since)")
    return lines


def listing(found: List[Listed], since: str, rev: str, reviews: Mapping[str, exception_reviews.Review]) -> str:
    """The report, the newest commit first, each escape with its review's verdict (pure)."""
    lines = [f"# Exception rows and trailers since {since} (on {rev})", ""]
    if not found:
        lines.append("No exception rows added and no `Design:` trailers.")
    else:
        lines += [summary(found), ""]
        for e in reversed(found):
            lines += entry_lines(e, reviews)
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


def standing_listing(rev: str, repo: GitRepo) -> str:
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


FAMILY_BASELINE = "test/resources/scala-family-baseline.tsv"
FAMILY_TOP = 10
FAMILY_COMPONENTS = ("family-clones", "family-concepts", "family-bypass", "family-over-limit", "family-drift")


def family_values(baseline: str) -> Dict[Tuple[str, str], str]:
    """The baseline's frozen rows, (kind, key) -> value: comments and limits left out."""
    cells = [line.split("\t") for line in baseline.splitlines() if line.strip() and not line.startswith("#")]
    return {(c[0], c[1]): c[2] for c in cells if len(c) > 2 and c[0] != "limit"}


def family_limit(baseline: str) -> int:
    """The baseline's `limit family` row, the work list's line (0 with none)."""
    cells = [line.split("\t") for line in baseline.splitlines() if line.startswith("limit\tfamily\t")]
    return int(cells[0][2]) if cells and len(cells[0]) > 2 else 0


def family_lines(baseline: str, top: int = FAMILY_TOP) -> List[str]:
    """The `top` families of the frozen baseline past its score limit (quality.Families' rows), worst score first, each with its
    smell components. Every family is frozen (the owner, 2026-12-15); only those past `family-score` are review lanes."""
    values, limit = family_values(baseline), family_limit(baseline)
    scored = sorted(((int(v), key) for (kind, key), v in values.items() if kind == "family" and int(v) > limit),
                    key=lambda s: (-s[0], s[1]))
    return [f"- `{key}` score {score}: " + ", ".join(f"{kind.removeprefix('family-')} {values.get((kind, key), '0')}" for kind in FAMILY_COMPONENTS)
            for score, key in scored[:top]]


def family_listing(rev: str, repo: GitRepo) -> str:
    """THE FAMILY WORK LIST (CLAUDE.md, "A family of implementations is reviewed as one"; the owner, 2026-12-14): the frozen
    families past the score limit worst first, read from the baseline at `rev` (no sbt run), for a review lane per top family."""
    listed = family_lines(trailers.text_at(rev, FAMILY_BASELINE, repo))
    return "\n".join([f"# Families of implementations to review (on {rev})", "", *(listed or ["- none"]), "",
                      "Each is reviewed as one (scripts/family-report; scripts/ratchet-explain family <root>): a shared base or"
                      " decorators, one classifier, fakes sharing the real logic, repeated concepts folded."]) + "\n"


SPLIT_PREFIX = "split of"


def reviewable_trailers(sha: str, repo: GitRepo) -> Tuple[List[Dict[str, str]], List[Dict[str, str]]]:
    """(the escape trailers a reviewer reads, the skipped ones) of `sha`, each `{trailer, reason}` / `{class, detail}`: a
    `Coupling: split of ...` value is the split rule's own proof, so it is skipped (pure but for the commit's message)."""
    escapes: List[Dict[str, str]] = []
    skipped: List[Dict[str, str]] = []
    for name in exception_tables.ESCAPE_TRAILERS:
        for value in (v.strip() for v in repo.trailer_values(sha, name)):
            if value and name == "Coupling" and value.lower().startswith(SPLIT_PREFIX):
                skipped.append({"class": "split", "detail": value})
            elif value:
                escapes.append({"trailer": name, "reason": value})
    return escapes, skipped


def moved_changes(sha: str, touched: Set[str], repo: GitRepo) -> List[Dict[str, str]]:
    """The renames and falls of `sha` in every table and watched baseline it touched: rows no escape lists."""
    paths = [t.path for t in exception_tables.TABLES] + [p for ps in exception_tables.WATCHED.values() for p in ps]
    out: List[Dict[str, str]] = []
    for path in dict.fromkeys(p for p in paths if p in touched):
        counts = row_moves.counts(trailers.text_at(f"{sha}^", path, repo), trailers.text_at(sha, path, repo))
        out += [{"class": name, "detail": f"{os.path.basename(path)}: {n} row(s)"} for name, n in counts.items() if n]
    return out


def escape_record(sha: str, day: str, touched: Set[str], rev: str, repo: GitRepo) -> Dict[str, Any]:
    """`sha`'s escapes as the exception review reads them (`--commit SHA --json`): its trailers with reasons and the rows it
    added or raised in every registered table and baseline, with what is skipped and why -- a `Pure-Move:` commit, a split,
    a renamed row, a fall -- named under `skipped`, never silently dropped."""
    parent = repo.resolve(f"{sha}^") or ""
    record: Dict[str, Any] = {"sha": sha, "parent": parent, "subject": repo.subject(sha), "day": day,
                              "escapes": [], "rows": [], "skipped": []}
    if trailers.carries(sha, "Pure-Move", repo):
        record["skipped"] = [{"class": "pure-move", "detail": "; ".join(repo.trailer_values(sha, "Pure-Move"))}]
        return record
    escapes, skipped = reviewable_trailers(sha, repo)
    by_table = {t.path: table_rows(sha, t, rev, repo, touched) for t in exception_tables.TABLES}
    names = list(dict.fromkeys(e["trailer"] for e in escapes))
    record["escapes"], record["skipped"] = escapes, skipped + moved_changes(sha, touched, repo)
    record["rows"] = listed_rows(sha, rev, by_table, names, adapter_rows(sha, rev, repo, touched), repo, touched)
    return record


def commit_records(shas: Sequence[str], rev: str, git: tool_git.Git, repo: GitRepo) -> "List[Dict[str, Any]] | None":
    """`escape_record` of each of `shas` (any rev a commit is named by), None when one names no commit."""
    out: List[Dict[str, Any]] = []
    for name in shas:
        sha = repo.resolve(name)
        if sha is None:
            return None
        day = git.line("show", "-s", "--format=%cs", sha) or ""
        out.append(escape_record(sha, day, set(repo.changed_in(sha)), rev, repo))
    return out


DOCSTRING = __doc__ or ""  # None under python -OO


def parse_arguments(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=DOCSTRING.splitlines()[0])
    parser.add_argument("--since", default="7d")
    parser.add_argument("--rev", default="")
    parser.add_argument("--standing", action="store_true")
    parser.add_argument("--families", action="store_true", help="the frozen families of implementations, worst first")
    parser.add_argument("--commit", action="append", default=[], metavar="SHA",
                        help="with --json: this commit's escapes, one JSON list over every --commit given")
    parser.add_argument("--json", action="store_true")
    args = parser.parse_args(argv)
    if bool(args.commit) != args.json:
        parser.error("--commit and --json go together")
    return args


def main(argv: List[str]) -> int:
    args = parse_arguments(argv)
    rev = args.rev or fix_replay_exemptions.default_rev()
    git, repo = tool_git.Git.here(), trailers.repository(None)
    if args.standing:
        sys.stdout.write(standing_listing(rev, repo))
        return 0
    if args.families:
        sys.stdout.write(family_listing(rev, repo))
        return 0
    if args.commit:
        records = commit_records(args.commit, rev, git, repo)
        if records is None:
            sys.stderr.write(f"weekly_exceptions: no such commit among {', '.join(args.commit)}\n")
            return 2
        sys.stdout.write(json.dumps(records, indent=1) + "\n")
        return 0
    found = [e for sha, day, touched in commits_since(git, args.since, rev) if (e := listed(sha, day, touched, rev, repo)) is not None]
    reviews = exception_reviews.read_reviews(git.runner, git.env, exception_reviews.agentctl_path(git.env))
    sys.stdout.write(listing(found, args.since, rev, reviews))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
