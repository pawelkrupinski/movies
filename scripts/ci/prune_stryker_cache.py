#!/usr/bin/env python3
# Purpose: After mutation-changed saves its mutated compile, deletes the older stryker4s-compile cache entries, keeping the newest few
"""KEEP THE ACTIONS CACHE'S STRYKER4S-COMPILE ENTRIES FEW (mutation-changed.yml). Each run saves its mutated compile under
a key of its own run id (~15 MB), so entries pile up and GitHub, at 10 GB, evicts the least recently used -- main's sbt
target caches among them (2026-12-29: 8.66 GB of 10, 92 entries). After the save this deletes every entry of the key
prefix that is NOT among the newest `--keep` and is OLDER than the entry just saved (`--saved`): a concurrent run's fresher
entry, or the one just saved, is never deleted, and a restore by the prefix still finds the newest.

usage: prune_stryker_cache.py --repository owner/repo --prefix stryker4s-compile-Linux- --saved <key> [--keep 2]   env: GH_TOKEN
Prints what it deleted and what is left; exits 0, or 1 when a list fails or a delete fails. Tested by prune_stryker_cache_test.py."""
from __future__ import annotations

import argparse
import os
import sys
from typing import Any, List, Mapping, Optional, Sequence, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from seams import tool_files  # noqa: E402
from vcs import tool_github  # noqa: E402

LISTED = 100  # entries read; far above what the prefix holds once pruned
TIMEOUT = 60.0


def to_delete(entries: Sequence[Mapping[str, Any]], saved: str, keep: int) -> List[Mapping[str, Any]]:
    """The entries (newest first) beyond the newest `keep` that are older than `saved`; none when `saved` is not listed."""
    saved_at = next((str(e["createdAt"]) for e in entries if e["key"] == saved), None)
    if saved_at is None:
        return []
    return [e for e in entries[keep:] if e["key"] != saved and str(e["createdAt"]) < saved_at]


def megabytes(entries: Sequence[Mapping[str, Any]]) -> float:
    return sum(int(e["sizeInBytes"]) for e in entries) / 1e6


def prune(github: tool_github.GitHub, repository: str, prefix: str, saved: str, keep: int) -> Tuple[int, str]:
    """(exit code, what happened)."""
    listed = github.json(["cache", "list", "-R", repository, "--key", prefix, "-L", str(LISTED), "--json", "id,key,createdAt,sizeInBytes"], TIMEOUT)
    if not isinstance(listed, list):
        return 1, "could not list the caches"
    entries = sorted(listed, key=lambda e: str(e["createdAt"]), reverse=True)
    doomed = to_delete(entries, saved, keep)
    failed = [e for e in doomed if not github.succeeds(["cache", "delete", str(e["id"]), "-R", repository], TIMEOUT, quiet=False)]
    left = [e for e in entries if e not in doomed or e in failed]
    text = (f"{prefix}: {len(entries)} entries, {megabytes(entries):.1f} MB before; deleted {len(doomed) - len(failed)}; "
            f"{len(left)} entries, {megabytes(left):.1f} MB after")
    return (1 if failed else 0), text


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repository", required=True)
    parser.add_argument("--prefix", required=True)
    parser.add_argument("--saved", required=True)
    parser.add_argument("--keep", type=int, default=2)
    args = parser.parse_args(argv)
    code, text = prune(tool_github.GitHub.here(tool_files.Files.here()), args.repository, args.prefix, args.saved, args.keep)
    print(text)
    return code


if __name__ == "__main__":
    sys.exit(main())
