"""THE CHECKOUT THIS PROCESS JUDGES, built once (the shared library's engine takes its checkout, never fetches one:
`ratchets.checkout.Checkout` = the files, git's history and ratchets.tsv, parsed). The movies tools keep module-level
entry points (a ratchet's `main` reads the working directory); this is their composition root, the one place the three
are built, once per working directory and run, and handed down. A unit test hands the library its own in-memory ones."""
from __future__ import annotations

import functools
import os

import ratchets_path

ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import config, tool_git, tool_process  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402


@functools.lru_cache(maxsize=None)
def checkout_at(root: str) -> Checkout:
    """The checkout at `root`: its files, its git, its registry."""
    files = Files(Files.here().disk, root)
    return Checkout(files, tool_git.SubprocessGitRepo(tool_git.Git.here(root)), config.load(files, root, tool_process.environment()))


def here() -> Checkout:
    """The checkout of the working directory (what a ratchet judges when it is run)."""
    return checkout_at(os.getcwd())
