"""THE BASELINE RATCHET ENGINE every quality ratchet shares, movies' entry to the shared library's `ratchets.baseline_ratchet`
(vendor/ratchets; the engine -- THE FALL LOCK, the exception table's keys, the trailer rules, the split credit, the unadmitted
kinds -- is the library's, held by its tests; its header says what it holds). Each ratchet (js_quality_ratchet.py,
py_quality_ratchet.py, the Scala quality_ratchet.py, ...) hands in a `Spec` and gets the one check and the one update.

This file only hands the library what it asks of its caller: the one checkout of the run (the files, the repository and the
registry, scripts/ratchets_lib/movies_checkout.py, built once per working directory), where the library's engine takes it
as an argument. A caller passing none judges the working directory's. The pure readings (rows, limits, falls, growth) are
re-exported as the library has them."""
from __future__ import annotations

import os
import sys
from typing import List, Optional

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # trailers.py beside it, under `python3 -I` too
import trailers  # noqa: E402  (puts the shared library and scripts/lib on the path; the one place the working directory's repository is chosen)
from ratchets import baseline_ratchet as library, tool_git  # noqa: E402
from ratchets.baseline_ratchet import (ANY_NEW as ANY_NEW, FAMILY_COMPONENTS as FAMILY_COMPONENTS, FAMILY_KINDS as FAMILY_KINDS,  # noqa: E402  (re-exported)
                                       Follows as Follows, Grown as Grown, N as N, Renames as Renames, Rows as Rows, Spec as Spec,
                                       baseline_text as baseline_text, carried as carried, commit_split_refusals as commit_split_refusals,
                                       excepted_split as excepted_split, fallen_rows as fallen_rows, falls as falls, gated as gated,
                                       grown_rows as grown_rows, growth as growth, kind_growth as kind_growth, kind_violations as kind_violations,
                                       limit_of as limit_of, moved_family as moved_family, moved_from as moved_from, moved_key as moved_key,
                                       new_family_within_limit as new_family_within_limit, of_kind as of_kind, parse as parse, parse_rows as parse_rows,
                                       past_rows as past_rows, refused_falls as refused_falls, say_lines as say_lines, say_rises as say_rises,
                                       say_unadmitted_rises as say_unadmitted_rises, show as show, split_refusals as split_refusals,
                                       split_values as split_values, strict_violations as strict_violations, violations as violations)
from ratchets.checkout import Checkout  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402


def checkout_repo() -> tool_git.GitRepo:
    """The repository the ratchet runs in (its working directory's)."""
    return trailers.repository(None)


def unjustified_growth(spec: Spec, rng: str, baseline: Rows, renames: Follows, repo: Optional[tool_git.GitRepo] = None) -> bool:
    return library.unjustified_growth(spec, rng, baseline, renames, repo or checkout_repo())


def say_split_refusals(spec: Spec, ranges: List[str], renames: Follows, repo: Optional[tool_git.GitRepo] = None) -> bool:
    return library.say_split_refusals(spec, ranges, renames, repo or checkout_repo())


def unadmitted_rises(spec: Spec, ranges: List[str], baseline: Rows, renames: Follows, repo: Optional[tool_git.GitRepo] = None) -> List[str]:
    return library.unadmitted_rises(spec, ranges, baseline, renames, repo or checkout_repo())


def ranges_refused(spec: Spec, ranges: List[str], baseline: Rows, renames: Follows, repo: Optional[tool_git.GitRepo] = None) -> bool:
    return library.ranges_refused(spec, ranges, baseline, renames, repo or checkout_repo())


def file_text(path: str, files: Optional[Files] = None) -> Optional[str]:
    return library.file_text(path, files or trailers.checkout().files)


def baseline_rows(spec: Spec, files: Optional[Files] = None) -> Optional[Rows]:
    return library.baseline_rows(spec, files or trailers.checkout().files)


def exception_text(spec: Spec, files: Optional[Files] = None) -> str:
    return library.exception_text(spec, files or trailers.checkout().files)


def read_baseline(spec: Spec, files: Optional[Files] = None) -> Optional[Rows]:
    return library.read_baseline(spec, files or trailers.checkout().files)


def check(spec: Spec, measured: Rows, ranges: List[str], checkout: Optional[Checkout] = None) -> bool:
    return library.check(spec, measured, ranges, checkout or trailers.checkout())


def update(spec: Spec, current: Rows, files: Optional[Files] = None) -> None:
    library.update(spec, current, files or trailers.checkout().files)


def update_saying_rises(spec: Spec, measured: Rows, files: Optional[Files] = None) -> bool:
    return library.update_saying_rises(spec, measured, files or trailers.checkout().files)


def run(spec: Spec, command: str, current_file: str, ranges: List[str], checkout: Optional[Checkout] = None) -> int:
    return library.run(spec, command, current_file, ranges, checkout or trailers.checkout())
