"""WHAT GIT SAYS OF A RANGE, for the coupling ratchet's rename and split evidence (coupling_renames.py, coupling_splits.py): a
file's text at a revision, the range's name-status lines, the production Scala sources it changed, the sources declaring a
class, the commits touching paths, and whether scripts/pure-move-check calls a commit PURE. `History` is the boundary:
`GitHistory` asks git and the check, tests hand an in-memory one (coupling_renames_test.py)."""
from __future__ import annotations

import os
import sys
from typing import List, Protocol, Sequence

import ci_machine
import tool_git
from processes import tool_python
from trailers import text_at

HERE = os.path.dirname(os.path.abspath(__file__))


class History(Protocol):
    def file_at(self, rev: str, path: str) -> str: ...

    def name_status(self, *args: str) -> str: ...

    def changed_sources(self, base: str, head: str) -> List[str]: ...

    def declaring(self, rev: str, simple: str) -> str: ...

    def commits(self, rng: str, paths: Sequence[str]) -> List[str]: ...

    def pure_move(self, sha: str) -> bool: ...


def pure_move_check() -> str:
    """scripts/pure-move-check's code; COUPLING_PURE_MOVE_CHECK names it for a copy of this tool elsewhere (the mutation test's)."""
    return (ci_machine.environment().get("COUPLING_PURE_MOVE_CHECK")
            or os.path.join(os.path.dirname(HERE), "pure_move_check.py"))


class GitHistory:
    """git over this checkout, and the pure-move check."""

    def file_at(self, rev: str, path: str) -> str:
        return text_at(rev, path)

    def name_status(self, *args: str) -> str:
        """`git diff <args> --name-status`."""
        return tool_git.Git.here().text("diff", *args, "--name-status")

    def changed_sources(self, base: str, head: str) -> List[str]:
        """The production Scala sources added, copied, modified or renamed between `base` and `head`."""
        return tool_git.Git.here().text("diff", "--name-only", "--diff-filter=ACMR", "-M", base, head, "--",
                                        "*/src/main/*.scala").split()

    def declaring(self, rev: str, simple: str) -> str:
        """`git grep -l` of the sources at `rev` declaring a type named `simple` (rev:path lines)."""
        return ci_machine.run(["git", "grep", "-l", "-E", rf"(class|object|trait|enum)[[:space:]]+{simple}([^[:alnum:]_]|$)",
                               rev, "--", "*/src/main/*.scala"], capture_output=True).stdout

    def commits(self, rng: str, paths: Sequence[str]) -> List[str]:
        """The commits of `rng` touching `paths`, oldest first (none for no paths)."""
        return tool_git.Git.here().text("rev-list", "--reverse", rng, "--", *paths).split() if paths else []

    def pure_move(self, sha: str) -> bool:
        """Whether scripts/pure-move-check calls commit `sha` a PURE MOVE (exit 0; NOT PURE and undecidable are not)."""
        done = ci_machine.run(tool_python.isolated(pure_move_check(), f"{sha}^..{sha}", "--quiet", python=sys.executable),
                              capture_output=True)
        return done.returncode == 0
