#!/usr/bin/env python3
# Purpose: Living docs name no missing path: a backticked scripts/, .github/, docs/, test/resources/ or infra/ path in CLAUDE.md, docs/, or a skill that git does not track is refused, and so is a CLAUDE.md past its size limit (the pre-push `docrefs` check)
"""LIVING DOCS NAME NO MISSING PATH. A rename or deletion that leaves CLAUDE.md, a living doc or a skill pointing at a
path that is gone sends the next reader (an agent, mostly) looking for it. This flags every backticked token beginning
`scripts/`, `.github/`, `docs/`, `test/resources/` or `infra/` that is neither a tracked file nor the directory of one.

Read: CLAUDE.md, docs/*.md, docs/design/**/*.md and .claude/skills/**/*.md. Not read: HISTORY, which names paths as they
were (docs/identity-experiments/, docs/investigations/, docs/proposals/, docs/synopsis-resolution/, the dated logs in
HISTORY_DOCS). Not flagged: a glob or placeholder (`*`, `<x>`, `{a,b}`, `$X`), a `...` elision, an absolute or `~` path, a token with a
`:line` or `#anchor` tail (the tail is cut), and any (doc, path) pair of test/resources/doc-refs-allow.tsv, which says why
the mention is deliberate (`<doc><TAB><path><TAB><why>`).

CLAUDE.md is also held to MAX_CLAUDE_MD characters: every session loads it whole, and Claude Code warns once it and the
user's own CLAUDE.md pass 150,000 together (167,800 on 2026-12-30). Detail goes to docs/design-rules.md,
docs/identity-and-ci-rules.md or a skill.

usage: doc_refs.py [--root DIR]   (exit 1 with each finding as `doc:line: path`)
"""

from __future__ import annotations

import argparse
import os
import sys
from typing import Dict, FrozenSet, List, NamedTuple, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import tool_git  # noqa: E402
from pre_push_hook.plan.pre_push_paths import is_living, mentions  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ALLOW = "test/resources/doc-refs-allow.tsv"
MIN_WHY = 20
MAX_CLAUDE_MD = 100_000


class Finding(NamedTuple):
    doc: str
    line: int
    path: str


def exists(path: str, tracked: FrozenSet[str], directories: FrozenSet[str]) -> bool:
    return path in tracked or path.rstrip("/") in directories


def directories_of(tracked: Sequence[str]) -> FrozenSet[str]:
    return frozenset("/".join(p.split("/")[:i]) for p in tracked for i in range(1, p.count("/") + 1))


def findings(docs: Dict[str, str], tracked: Sequence[str], allowed: Set[Tuple[str, str]]) -> List[Finding]:
    """The mentions of living docs that name nothing tracked and are no allowed pair (pure)."""
    files, directories = frozenset(tracked), directories_of(tracked)
    return [Finding(doc, number, path) for doc, text in sorted(docs.items()) if is_living(doc)
            for number, path in mentions(text)
            if not exists(path, files, directories) and (doc, path) not in allowed]


def parse_allow(text: str) -> Tuple[Set[Tuple[str, str]], List[str]]:
    """The allowed (doc, path) pairs, and a complaint per row that is malformed or gives no real why (pure)."""
    pairs: Set[Tuple[str, str]] = set()
    complaints: List[str] = []
    for number, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.startswith("#"):
            continue
        cells = line.split("\t")
        if len(cells) != 3 or len(cells[2].strip()) < MIN_WHY:
            complaints.append(f"{ALLOW}:{number}: want `<doc><TAB><path><TAB><why, {MIN_WHY}+ characters>`")
        else:
            pairs.add((cells[0], cells[1]))
    return pairs, complaints


def oversized(docs: Dict[str, str]) -> List[str]:
    """A complaint when CLAUDE.md is past the size every session can load (pure)."""
    size = len(docs.get("CLAUDE.md", ""))
    if size <= MAX_CLAUDE_MD:
        return []
    return [f"CLAUDE.md: {size} characters, the limit is {MAX_CLAUDE_MD}: keep the rule, move its detail to docs/ or a skill"]


def check(root: str, files: Files, git: tool_git.Git) -> List[str]:
    """Every complaint about the checkout at `root`: the allow-list's, CLAUDE.md's size, then one per missing path."""
    tracked = git.lines("ls-files")
    docs = {p: files.read_text(files.path(root, p)) for p in tracked if is_living(p)}
    pairs, complaints = parse_allow(files.read_text_or(files.path(root, ALLOW), ""))
    found = findings(docs, tracked, pairs)
    return complaints + oversized(docs) + [f"{f.doc}:{f.line}: `{f.path}` is not a tracked path" for f in found]


def main(argv: "Sequence[str] | None" = None) -> int:
    parser = argparse.ArgumentParser(description="Refuses a missing path named in a living doc.")
    parser.add_argument("--root", default=os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
    args = parser.parse_args(argv)
    problems = check(args.root, Files.here(), tool_git.Git.here(args.root))
    for problem in problems:
        print(problem)
    if problems:
        print(f"doc_refs: {len(problems)} problem(s): fix the doc, or allow a deliberate mention of a missing path in {ALLOW} with its why"
              " (history docs are not read)", file=sys.stderr)
    return int(bool(problems))


if __name__ == "__main__":
    sys.exit(main())
