"""PINNED NODE TOOLS, installed OUTSIDE the checkout: a tool's package.json and its lock, `npm ci`'d once per lock into
~/.cache/kinowo/<tool>/<lock hash> ($KINOWO_TOOL_CACHE for ~/.cache/kinowo, else $XDG_CACHE_HOME/kinowo) and shared by
every worktree -- a node_modules left in the tree was read by the next self-test's `grep -r` (Order independence #99).
Used by scripts/js_quality_report.py (ESLint, jscpd, dependency-cruiser) and the library's pyright_run;
each keys its own directory and says its own errors.

  cache_root(env)                              ~/.cache/kinowo, or where the environment moves it
  npm_ci(sources, manifests, installed, ...)   the install, built aside and renamed into place: two installs at
                                               once each finish, and one rename wins; NpmFailed when npm ci fails"""
from __future__ import annotations

import os
import sys
from typing import Mapping, Optional, Sequence

import tool_process
from seams.tool_files import Files


class NpmFailed(Exception):
    """`npm ci` exited non-zero: where it ran, and the tail of what it said when that was captured."""

    def __init__(self, build: str, said: str) -> None:
        super().__init__(f"npm ci failed in {build}")
        self.build = build
        self.said = said


def cache_root(env: Mapping[str, str]) -> str:
    return env.get("KINOWO_TOOL_CACHE") or os.path.join(
        env.get("XDG_CACHE_HOME") or os.path.join(os.path.expanduser("~"), ".cache"), "kinowo")


def copy_manifests(files: Files, sources: str, build: str, manifests: Sequence[str]) -> None:
    """Each manifest copied from `sources` into the build directory."""
    for name in manifests:
        files.copy_file(os.path.join(sources, name), os.path.join(build, name))


def require_installed(code: int, stderr: Optional[str], build: str) -> None:
    """NpmFailed (with the end of npm's stderr) unless `npm ci` exited 0."""
    if code != 0:
        raise NpmFailed(build, (stderr or "").strip()[-400:])


def npm_ci(sources: str, manifests: Sequence[str], installed: str, *, capture: bool, runner: tool_process.Runner,
           env: Mapping[str, str], files: Files) -> None:
    """`npm ci` of `sources`' `manifests` into a directory beside `installed`, renamed into place. `capture`: npm's
    output kept for NpmFailed; otherwise all of it goes to this process's stderr, as it runs. The `runner` runs npm, in
    `env` and the files through `files` (the caller's composition root hands them)."""
    build = files.new_directory(os.path.dirname(installed), os.path.basename(installed) + ".build.")
    try:
        copy_manifests(files, sources, build, manifests)
        sys.stderr.flush()
        done = runner.capture(tool_process.Command(["npm", "ci", "--no-audit", "--no-fund", "--silent"], env, cwd=build,
                                                   stderr_through=not capture))
        require_installed(done.code, done.stderr, build)
        files.rename(build, installed)  # False: another install won the rename
    finally:
        files.remove_tree(build)
