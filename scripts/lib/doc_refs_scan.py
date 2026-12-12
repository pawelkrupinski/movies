"""WHAT A LIVING DOC NAMES (pure; scripts/ci/doc_refs.py checks it against git, the pre-push plan's `docrefs` selection
reads it to know which changed paths a doc names): which tracked files are living docs, and each repository path their
backticks mention."""
from __future__ import annotations

import re
from typing import List, Tuple

PREFIXES = ("scripts/", ".github/", "docs/", "test/resources/", "infra/")
HISTORY_PREFIXES = ("docs/identity-experiments/", "docs/investigations/", "docs/proposals/", "docs/synopsis-resolution/",
                    "docs/venue-maps/")
HISTORY_DOCS = frozenset({"docs/agent-workflow-history.md", "docs/design/identity-known-wrongs-and-todos.md",
                          "docs/white-cinema-investigations.md"})
SPAN = re.compile(r"`([^`\n]+)`")
PLACEHOLDER = re.compile(r"[*<>{}$\[\]|=()]|\.\.\.|…")
TAIL = re.compile(r"(?::\d+(?:-\d+)?|#.*)$")


def is_living(path: str) -> bool:
    """Whether a tracked file is a doc this check reads (pure)."""
    if not path.endswith(".md") or path in HISTORY_DOCS or path.startswith(HISTORY_PREFIXES):
        return False
    return path == "CLAUDE.md" or path.startswith(".claude/skills/") or (
        path.startswith("docs/") and (path.count("/") == 1 or path.startswith("docs/design/")))


def named_path(token: str) -> str:
    """The repository path a backticked word names, its `:line` or `#anchor` tail and punctuation cut; "" when none (pure)."""
    path = TAIL.sub("", token.strip(",;:.'\"")).rstrip(",;:.")
    return path if path.startswith(PREFIXES) and not PLACEHOLDER.search(path) else ""


def words_of(span: str) -> List[str]:
    """The words of a backticked span that may name a path: none for an absolute or `~` one, outside the repository (pure)."""
    return [] if span.startswith(("~", "/")) else span.split()


def mentions(text: str) -> List[Tuple[int, str]]:
    """Each (line, path) a doc's backticks name under a watched prefix (pure)."""
    named = [(number, named_path(word)) for number, line in enumerate(text.splitlines(), 1)
             for span in SPAN.findall(line) for word in words_of(span)]
    return [(number, path) for number, path in named if path]
