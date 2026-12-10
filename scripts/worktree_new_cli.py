#!/usr/bin/env python3
"""scripts/worktree-new: make a lane's worktree on the no-log volume, ensuring the symlinks first.

  scripts/worktree-new <name> [--branch B] [--base REF]   `git worktree add -b B <projects>/wt/<clone>-<name> REF`
                                                          (B defaults to <name>, REF to origin/main), run against this
                                                          clone's root checkout; prints the new worktree's path
  scripts/worktree-new --ensure                           only the symlinks and their target directories

`~/projects/wt` -> /Volumes/kinowo-cache/worktrees and `~/bin-wt` -> /Volumes/kinowo-cache/bin-wt are created when
missing (idempotent; a real directory or another link at either path is reported and left alone). With the volume
absent or read-only the worktree goes to the old sibling path `<projects>/<clone>-<name>`, saying so on stderr: nothing
else needs the volume. KINOWO_WT_VOLUME names another volume (tests). The decisions: scripts/worktree_place.py.
Exit: git's; 64 usage."""
from __future__ import annotations

import argparse
import os
import subprocess
import sys
from typing import Mapping, Optional

import worktree_place


def kind_of(path: str) -> Optional[str]:
    if os.path.islink(path):
        return "link"
    if os.path.isdir(path):
        return "directory"
    return "file" if os.path.exists(path) else None


def ensure_links(projects: str, home: str, volume: str) -> None:
    for link in worktree_place.links(projects, home, volume):
        os.makedirs(link.target, exist_ok=True)
        points_to = os.readlink(link.link) if os.path.islink(link.link) else None
        step = worktree_place.link_step(link, kind_of(link.link), points_to)
        if step == "create":
            os.symlink(link.target, link.link)
        elif step == "conflict":
            print(f"worktree-new: {link.link} exists and is not a link to {link.target}: left alone", file=sys.stderr)


def volume_of(environ: Mapping[str, str]) -> str:
    """KINOWO_WT_VOLUME, else the default: a variable set but EMPTY is no volume named (`environ.get(name, default)` would
    return "" and the lane would silently take the sibling path)."""
    return environ.get("KINOWO_WT_VOLUME") or worktree_place.VOLUME


def volume_usable(volume: str) -> bool:
    return os.path.isdir(volume) and os.access(volume, os.W_OK)


def root_checkout(here: str) -> str:
    out = subprocess.run(["git", "-C", here, "worktree", "list", "--porcelain"], capture_output=True, text=True,
                         env={k: v for k, v in os.environ.items() if not k.startswith("GIT_")}).stdout
    first = out.splitlines()[0] if out else ""
    if not first.startswith("worktree "):
        sys.exit("worktree-new: not inside a git clone")
    return first[len("worktree "):]


def main(argv: list[str], home: str, volume: str) -> int:
    parser = argparse.ArgumentParser(prog="worktree-new")
    parser.add_argument("name", nargs="?")
    parser.add_argument("--branch")
    parser.add_argument("--base", default="origin/main")
    parser.add_argument("--ensure", action="store_true")
    args = parser.parse_args(argv)
    if not args.ensure and not args.name:
        parser.error("a worktree name, or --ensure")
    mounted = volume_usable(volume)
    root = root_checkout(os.getcwd())
    projects = os.path.dirname(root)
    if mounted:
        ensure_links(projects, home, volume)
    else:
        print(f"worktree-new: {volume} is not mounted or not writable: using the old sibling path", file=sys.stderr)
    if args.ensure:
        return 0
    path = worktree_place.placement(root, args.name, mounted)
    result = subprocess.run(["git", "-C", root, "worktree", "add", "-q", "-b", args.branch or args.name, path, args.base])
    if result.returncode == 0:
        print(path)
    return result.returncode


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.path.expanduser(os.environ.get("HOME", "~")),
                  volume_of(os.environ)))
