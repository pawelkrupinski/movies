#!/usr/bin/env python3
# Purpose: The commit-trailer readings every ratchet shares (THE ATTRIBUTION RULE), over the shared library's ratchets.trailers
"""THE COMMIT TRAILERS, movies' entry to the shared library's `ratchets.trailers` (vendor/ratchets; the reading itself, THE
ATTRIBUTION RULE and THE KNOWN KEYS, is the library's, held by its tests). This file only hands the library what it asks of
its caller, from the one checkout of the run (scripts/ratchets_lib/movies_checkout.py: the repository, and the registry's
`trailer` and `plumbing` rows): a caller of a reading with no `repo` gets the working directory's.

  scripts/ci/trailers.py lint --range A..B [--range ...]   warn (stderr) about every misplaced known-trailer line of the pushed
                                                           commits, and every Fixes-Red commit of plumbing alone; exit 0"""
from __future__ import annotations

import os
import sys
from typing import Iterable, List, Optional, Set, Tuple

SCRIPTS = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path[:0] = [os.path.join(SCRIPTS, "ratchets_lib"), os.path.join(SCRIPTS, "lib")]  # the library's path; scripts/lib, as importing this has always put it
import movies_checkout  # noqa: E402
from ratchets import tool_git, trailers as library  # noqa: E402
from ratchets.checkout import Checkout  # noqa: E402
from ratchets.trailers import Misplaced as Misplaced, counted as counted, explain as explain, main as main, unread_among as unread_among  # noqa: E402  (re-exported)


def checkout() -> Checkout:
    """The checkout of the working directory (files, repository and registry, built once per run)."""
    return movies_checkout.here()


def repository(repo: Optional[tool_git.GitRepo]) -> tool_git.GitRepo:
    """`repo`, or the working directory's."""
    return repo if repo is not None else checkout().repo


def known_keys() -> Tuple[str, ...]:
    """The trailer keys a ratchet, commit rule or the red gate reads (the registry's `trailer` rows, and the library's)."""
    return movies_checkout.here().registry.trailers


def parsed(message: str, repo: Optional[tool_git.GitRepo] = None) -> Set[Tuple[str, str]]:
    return library.parsed(message, repository(repo))


def misplaced(message: str, keys: Optional[Iterable[str]] = None, repo: Optional[tool_git.GitRepo] = None) -> List[Misplaced]:
    return library.misplaced(message, known_keys() if keys is None else keys, repository(repo))


def misplaced_notes(rng: str, key: str, path: Optional[str] = None, repo: Optional[tool_git.GitRepo] = None) -> List[str]:
    return library.misplaced_notes(rng, key, path, repository(repo))


def print_misplaced(rng: str, key: str, path: Optional[str] = None, repo: Optional[tool_git.GitRepo] = None) -> None:
    library.print_misplaced(rng, key, path, repository(repo))


def carries(sha: str, key: str, repo: Optional[tool_git.GitRepo] = None, prefix: str = "") -> bool:
    return library.carries(sha, key, repository(repo), prefix)


def text_at(rev: str, path: str, repo: Optional[tool_git.GitRepo] = None) -> str:
    return library.text_at(rev, path, repository(repo))


def exists_at(rev: str, path: str, repo: Optional[tool_git.GitRepo] = None) -> bool:
    return library.exists_at(rev, path, repository(repo))


def unjustified_rises(rng: str, path: str, key: str, rose, repo: Optional[tool_git.GitRepo] = None,  # type: ignore[no-untyped-def]
                      net_grew: bool = True, prefix: str = "") -> List[str]:
    return library.unjustified_rises(rng, path, key, rose, repository(repo), net_grew=net_grew, prefix=prefix)


def plumbing_only(paths: Iterable[str]) -> bool:
    return library.plumbing_only(paths, movies_checkout.here().registry.plumbing)


def diagnoses_hint(sha: str, repo: tool_git.GitRepo) -> Optional[str]:
    return library.diagnoses_hint(sha, repo, movies_checkout.here().registry.plumbing)


def refusal(text: str, repo: Optional[tool_git.GitRepo] = None) -> str:
    return library.refusal(text, known_keys(), repository(repo))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
