"""The pure decisions of identity_measure_cli_results.py (the result cache): which files key the tooling hash and how their
blobs are digested, whether this request caches, whether a verdict is stored, the record stored, and the notices printed."""
from __future__ import annotations

import datetime
import hashlib
import os
from typing import Any, List, Mapping, Sequence, Tuple


def tooling_files(present: Sequence[str], closure: Sequence[str], globbed: Sequence[str], root: str) -> List[str]:
    """The files the tooling hash covers: the listed ones that exist, the entry points' import closure, then what the
    globs found (their tests and fixtures aside), as paths under `root`."""
    kept = sorted(os.path.relpath(p, root) for p in globbed if not p.endswith(("_test.py", "_fixture.py")))
    return [*present, *closure, *kept]


def listing_digest(blobs: Sequence[Tuple[str, str]]) -> str:
    """The tooling hash: sha256 over a `<file> <blob>` line each, its first 16 hex digits."""
    listing = "".join(f"{f} {blob}\n" for f, blob in blobs)
    return hashlib.sha256(listing.encode()).hexdigest()[:16]


def caching(no_cache: bool, no_store: bool, json: bool) -> bool:
    """Whether this request keeps its verdict at all: none with --no-cache, --no-store or --json."""
    return not (no_cache or no_store or json)


def stores(caching_request: bool, verdict: int, table: str, table_bytes: int) -> bool:
    """Whether a finished measurement's verdict is stored: caching, a verdict of 0 or 1, and a table that has rows."""
    return caching_request and verdict <= 1 and bool(table) and table_bytes > 0


def store_message(stored: bool, name: str, release: str) -> str:
    """What the tool says after trying to store the record."""
    if stored:
        return f"cache: stored as {name} on release {release}"
    return f"cache: could not store {name} on release {release} (the next request measures again)"


def cached_notice(mode: str, run: str, recording: str, countries: str, stored_at: int) -> str:
    """The line announcing an answer from the result cache."""
    when = datetime.datetime.fromtimestamp(stored_at, datetime.timezone.utc).strftime("%Y-%m-%dT%H:%MZ")
    return (f"CACHED verdict of run {run} ({mode}, {recording or 'pinned'} {countries}, stored {when}) -- "
            "--no-cache to measure again")


def run_of(stored: Mapping[str, Any]) -> str:
    return str(stored.get("run") or "?")


def moved_line(stored: Mapping[str, Any]) -> str:
    """The `moved` file's text the cross-country follow-up reads."""
    return f"{stored.get('moved') or ''}\n"


def result_key_line(fields: Sequence[str]) -> str:
    return "\t".join(fields) + "\n"
