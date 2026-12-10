#!/usr/bin/env python3
"""Prune registry.kinowo.net's images, run daily by modules/roles/registry.nix before the garbage collector.

    registry-prune <registry API base, e.g. http://127.0.0.1:5000/v2> <keep> <storage root> <fresh minutes>

KEEP THE NEWEST <keep> `main-<14-digit UTC timestamp>-<sha7>` TAGS PER REPOSITORY, by digest, plus
whatever `latest` points at; delete every other manifest. Those tags are what Flux's image
policies order on (movies-gitops image-automation/automation.yaml), so whatever is deployed is
always among them. The fixed-width timestamp is why a plain reverse sort is a time sort.

A REPOSITORY WITH NO main-* TAG IS LEFT ALONE: no ordering means no notion of "newest", and
guessing is how a prune deletes the one image something runs.

A COMMIT-SHA TAG PUSHED WITHIN <fresh minutes> IS KEPT TOO: it is ci's hand-off. ci pushes `<sha>`, and main.yml's
publish jobs re-tag those same bytes `main-*` once ci is green, minutes later. A prune in between deleted the image
the re-tag was about to name, and that commit never shipped (Main #2257: pushed 03:49, pruned 04:00, "not found"
04:01). Its age is its tag link's mtime under <storage root>, which the registry writes at the push. A sha tag never
published (its ci red) goes once it is older than that, as before.

FAIL CLOSED: a keeper whose digest cannot be read (a transient registry error) would be missing from the keepers and
then deleted, so one failure skips the whole repository (exit 1 at the end, the others still pruned); a registry that
cannot be asked at all (the catalog, a repository's tag list) ends the run with exit 1 and nothing more deleted.

One self-contained file: modules/roles/registry.nix packages it with writePython3Bin, which ships this file alone, so
its two leaves (the registry's HTTP API, the storage's tag links) are the classes below, in the design rules' `adapter`
row for this path. Standard library only. Tested by registry_prune_test.py, against a fake registry."""
from __future__ import annotations

import json
import os
import re
import sys
import time
import urllib.error
import urllib.request
from dataclasses import dataclass, field
from http.client import HTTPResponse
from typing import Dict, List, Optional, Protocol, Sequence

ACCEPT = ("application/vnd.oci.image.index.v1+json,application/vnd.oci.image.manifest.v1+json,"
          "application/vnd.docker.distribution.manifest.list.v2+json,application/vnd.docker.distribution.manifest.v2+json")
MAIN_TAG = re.compile(r"^main-[0-9]{14}-[0-9a-f]{7}$")
COMMIT_TAG = re.compile(r"^[0-9a-f]{40}$")
CATALOG_SIZE = 1000
REQUEST_SECONDS = 120
USAGE = "usage: registry-prune <registry API base> <keep> <storage root> <fresh minutes>"


class RegistryError(Exception):
    """The registry (or its answer) could not be used: what the run ends with, when nothing smaller skips it."""


class Registry(Protocol):
    def repositories(self) -> List[str]:
        ...

    def tags(self, repository: str) -> List[str]:
        ...

    def digest(self, repository: str, reference: str) -> Optional[str]:
        ...  # None: it cannot be read

    def delete(self, repository: str, digest: str) -> bool:
        ...


class Storage(Protocol):
    def minutes_since_push(self, repository: str, tag: str) -> Optional[float]:
        ...  # None: no tag link


class HttpRegistry:
    """The Docker Registry v2 API over HTTP: a leaf, one request each."""

    def __init__(self, api: str) -> None:
        self.api = api
        self.opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))  # the host's own registry, never via a proxy

    def request(self, path: str, method: str = "GET", accept: str = "") -> HTTPResponse:
        wanted = urllib.request.Request(f"{self.api}/{path}", method=method, headers={"Accept": accept} if accept else {})
        try:
            return self.opener.open(wanted, timeout=REQUEST_SECONDS)
        except (urllib.error.URLError, OSError) as failed:
            raise RegistryError(f"{method} {self.api}/{path}: {failed}") from failed

    def listing(self, path: str, key: str) -> List[str]:
        with self.request(path) as answer:
            names = json.load(answer).get(key) or []
        return [str(name) for name in names]

    def repositories(self) -> List[str]:
        return self.listing(f"_catalog?n={CATALOG_SIZE}", "repositories")

    def tags(self, repository: str) -> List[str]:
        return self.listing(f"{repository}/tags/list", "tags")

    def digest(self, repository: str, reference: str) -> Optional[str]:
        try:
            with self.request(f"{repository}/manifests/{reference}", "HEAD", ACCEPT) as answer:
                return answer.headers.get("Docker-Content-Digest") or None
        except RegistryError:
            return None

    def delete(self, repository: str, digest: str) -> bool:
        try:
            with self.request(f"{repository}/manifests/{digest}", "DELETE"):
                return True
        except RegistryError as failed:
            sys.stderr.write(f"registry-prune: {failed}\n")
            return False


class TagLinks:
    """The registry's storage, read for when a tag was pushed (the mtime of the tag's link), against the moment the run began."""

    def __init__(self, root: str, now: float) -> None:
        self.root, self.now = root, now

    def minutes_since_push(self, repository: str, tag: str) -> Optional[float]:
        link = os.path.join(self.root, "docker/registry/v2/repositories", repository, "_manifests/tags", tag, "current/link")
        try:
            return (self.now - os.stat(link).st_mtime) / 60
        except OSError:
            return None


@dataclass(frozen=True)
class Outcome:
    """What a repository's prune decided: a `note` to say as it is (nothing to delete), an `error` (it failed, nothing
    is deleted), or the number of images kept and the digests to delete."""
    repository: str
    note: str = ""
    error: str = ""
    kept: int = 0
    doomed: Sequence[str] = field(default_factory=tuple)


def newest_main_tags(tags: Sequence[str], keep: int) -> List[str]:
    """The newest `keep` main-* tags: the fixed-width timestamp makes a reverse sort a time sort."""
    return sorted((t for t in tags if MAIN_TAG.match(t)), reverse=True)[:max(keep, 0)]


def is_handoff(tag: str, minutes_since_push: Optional[float], fresh_minutes: float) -> bool:
    """A commit-sha tag pushed within the last `fresh_minutes`: ci's hand-off to publish's re-tag."""
    return bool(COMMIT_TAG.match(tag)) and minutes_since_push is not None and minutes_since_push < fresh_minutes


def keeper_tags(tags: Sequence[str], newest: Sequence[str], handoffs: Sequence[str]) -> List[str]:
    return [*newest, *(["latest"] if "latest" in tags else []), *handoffs]


def digests_to_delete(digest_by_tag: Dict[str, Optional[str]], keepers: Sequence[str]) -> List[str]:
    """The digests of the tags that could be read and are no keeper's, each once, in tag order: a digest shared by several
    tags goes with the first (the others then answer 404, harmlessly)."""
    doomed: List[str] = []
    for digest in digest_by_tag.values():
        if digest and digest not in keepers and digest not in doomed:
            doomed.append(digest)
    return doomed


def read_keepers(registry: Registry, repository: str, tags: Sequence[str]) -> Optional[List[str]]:
    """The keepers' digests, each once; None when any cannot be read."""
    found: List[str] = []
    for tag in tags:
        digest = registry.digest(repository, tag)
        if not digest:
            return None
        if digest not in found:
            found.append(digest)
    return found


def prune_repository(registry: Registry, storage: Storage, repository: str, keep: int, fresh_minutes: float) -> Outcome:
    """Read everything, then decide: the outcome says which digests go, the caller deletes them."""
    tags = registry.tags(repository)
    newest = newest_main_tags(tags, keep)
    if not newest:
        return Outcome(repository, note=f"{repository}: no main-* tags, left alone")
    handoffs = [t for t in tags if is_handoff(t, storage.minutes_since_push(repository, t), fresh_minutes)]
    keepers = read_keepers(registry, repository, keeper_tags(tags, newest, handoffs))
    if keepers is None:
        return Outcome(repository, error=f"{repository}: could not read every keeper's digest, skipped (nothing deleted)")
    doomed = digests_to_delete({t: registry.digest(repository, t) for t in tags}, keepers)
    return Outcome(repository, kept=len(keepers), doomed=doomed)


def run_repository(registry: Registry, storage: Storage, repository: str, keep: int, fresh_minutes: float) -> bool:
    """One repository pruned, its line said; whether it failed."""
    outcome = prune_repository(registry, storage, repository, keep, fresh_minutes)
    if outcome.error:
        sys.stderr.write(outcome.error + "\n")
    elif outcome.note:
        print(outcome.note)
    else:
        deleted = [d for d in outcome.doomed if registry.delete(repository, d)]
        print(f"{repository}: kept {outcome.kept} image(s), deleted {len(deleted)}")
    return bool(outcome.error)


def prune_all(registry: Registry, storage: Storage, keep: int, fresh_minutes: float) -> int:
    failures = [run_repository(registry, storage, r, keep, fresh_minutes) for r in registry.repositories()]
    return 1 if any(failures) else 0


def main(argv: Sequence[str]) -> int:
    if len(argv) != 4 or not argv[1].isdigit() or not argv[3].isdigit():
        sys.stderr.write(f"registry-prune: {USAGE}\n")
        return 2
    try:
        return prune_all(HttpRegistry(argv[0].rstrip("/")), TagLinks(argv[2], time.time()), int(argv[1]), float(argv[3]))
    except RegistryError as failed:
        sys.stderr.write(f"registry-prune: {failed}\n")
        return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
