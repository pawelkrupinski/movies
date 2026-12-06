"""WHERE A LANE'S WORKTREE GOES (the owner, 2026-12-06): on the no-log APFS volume /Volumes/kinowo-cache, where FSEvents
logging and Spotlight are off, because the sbt `target/` churn of ~20 worktrees fed fseventsd. The convention is
`git worktree add -b <branch> ../wt/movies-<name> origin/main` from the root checkout: `~/projects/wt` is a symlink to
`<volume>/worktrees` (and `~/bin-wt` one to `<volume>/bin-wt`, agentctl's). The decisions, pure (the tool that acts on
them: scripts/worktree-new):

  placement(root, name, mounted)  the worktree's path: <projects>/wt/<root's name>-<name> with the volume mounted, else
                                  the old sibling <projects>/<root's name>-<name> -- the FALLBACK: a laptop without the
                                  volume works as before (a refusal would wedge every lane on a detached disk; the
                                  sibling path costs only the churn the volume exists to avoid)
  link_step(link, kind, points_to) what ensuring a link does: create it, keep it, or report a conflict (never clobber)

Git stores a worktree's REAL path (`<volume>/worktrees/movies-x`), while an agent reaches it through the symlink, so
any code comparing a path with git's must `real_path` both sides (same_place)."""
from __future__ import annotations

import os
from dataclasses import dataclass
from typing import Optional

VOLUME = "/Volumes/kinowo-cache"
LANE_DIR = "wt"  # <projects>/wt -> <volume>/worktrees


@dataclass(frozen=True)
class Link:
    link: str
    target: str


def links(projects: str, home: str, volume: str = VOLUME) -> list[Link]:
    """The two symlinks of the convention and where each points."""
    return [Link(os.path.join(projects, LANE_DIR), os.path.join(volume, "worktrees")),
            Link(os.path.join(home, "bin-wt"), os.path.join(volume, "bin-wt"))]


def placement(root: str, name: str, mounted: bool) -> str:
    """The path of worktree `name` of the clone at `root`: on the volume's link when mounted, else a sibling."""
    projects, clone = os.path.split(os.path.normpath(root))
    leaf = f"{clone}-{name}"
    return os.path.join(projects, LANE_DIR, leaf) if mounted else os.path.join(projects, leaf)


def link_step(link: Link, kind: Optional[str], points_to: Optional[str]) -> str:
    """`create` a missing link, `keep` one already right, `conflict` for anything else at its path (a real directory, a
    link elsewhere): left alone, said, never replaced -- it may hold live worktrees. `kind` is "link", "directory",
    "file" or None (nothing there); `points_to` is the link's target."""
    if kind is None:
        return "create"
    if kind == "link" and points_to is not None and os.path.normpath(points_to) == os.path.normpath(link.target):
        return "keep"
    return "conflict"


def same_place(a: str, b: str) -> bool:
    """Whether two paths name one place, one of them through a symlink (git lists a worktree by its real path)."""
    return real_path(a) == real_path(b)


def real_path(path: str) -> str:
    return os.path.realpath(path)
