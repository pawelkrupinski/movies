"""The Prometheus binary the local backtest replays on (infra/bin/backtest-alerts-local, step 2): the override, the movies
flake's own build when its version is the one production ran, else the upstream release, checksum-verified and kept under
the cache. SyncError is every step of that tool's failure to bring its copy up to date (exit 2 with the reason)."""

from __future__ import annotations

import hashlib
import os
import pathlib
import io
import platform
import sys
import tarfile
from typing import Dict, Optional

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "scripts" / "lib"))
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_http import Http, HttpFailed  # noqa: E402
from backtest_local_binary_values import built_binary, checksum_matches, checksums, first_present, flake_verdict, release_name

INFRA = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NIX_FLAGS = ("--extra-experimental-features", "nix-command flakes")
NIX_CANDIDATES = ("nix", "/nix/var/nix/profiles/default/bin/nix", os.path.expanduser("~/.nix-profile/bin/nix"))


class SyncError(Exception):
    """The copy could not be brought up to date; exit 2 with the reason."""


def find_nix() -> Optional[str]:
    return first_present([machine.on_path(candidate, None) for candidate in NIX_CANDIDATES])


def nix_prometheus(version: str) -> Optional[str]:
    """The movies flake's nixpkgs prometheus, when it is `version`; else None."""
    nix = find_nix()
    return flake_prometheus(nix, version) if nix else None


def flake_prometheus(nix: str, version: str) -> Optional[str]:
    return flake_build(nix) if flake_has(nix, version) else None


def flake_has(nix: str, version: str) -> bool:
    """Whether the flake's nixpkgs prometheus is `version` (saying so when it is another)."""
    code, stdout = machine.output([nix, *NIX_FLAGS, "eval", "--raw", "--inputs-from", INFRA, "nixpkgs#prometheus.version"])
    matches, said = flake_verdict(code, stdout, version)
    if said:
        print(said)
    return matches


def flake_build(nix: str) -> Optional[str]:
    """The flake's prometheus built, its binary when it is executable."""
    code, stdout = machine.output([nix, *NIX_FLAGS, "build", "--no-link", "--print-out-paths", "--inputs-from", INFRA,
                                   "nixpkgs#prometheus"])
    binary = built_binary(code, stdout)
    return binary if machine.is_executable(binary) else None


def executable(files: Files, path: str) -> bool:
    return files.is_file(path) and bool(files.mode(path) & 0o111)


def fetched(http: Http, url: str) -> bytes:
    """What `url` serves; SyncError when it answers no or not with a 2xx."""
    try:
        answer = http.get(url, timeout=600)
    except HttpFailed as failure:
        raise SyncError("could not download %s: %s" % (url, failure))
    if not answer.ok:
        raise SyncError("could not download %s: HTTP %d" % (url, answer.status))
    return answer.body


def unpacked(files: Files, archive: bytes, into: str) -> None:
    """The release archive's directories and regular files written below `into`, as `tarfile`'s "data" filter keeps them
    (no link, device or path leaving `into`), each with its permission bits."""
    with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
        for member in tar.getmembers():
            path = os.path.normpath(os.path.join(into, member.name))
            if not path.startswith(into + os.sep):
                continue
            if member.isdir():
                files.make_directories(path)
            elif member.isfile():
                content = tar.extractfile(member)
                files.make_directories(os.path.dirname(path))
                files.replace_bytes(path, content.read() if content else b"", member.mode & 0o777)


def release_prometheus(version: str, cache_root: str, files: Files, http: Http) -> str:
    """The upstream release of `version` for this machine, checksum-verified, kept under the cache."""
    name = release_name(platform.system(), platform.machine(), version)
    target = os.path.join(cache_root, "prometheus", name, "prometheus")
    if executable(files, target):
        return target
    base = "https://github.com/prometheus/prometheus/releases/download/v%s/" % version
    scratch = files.new_directory(cache_root, ".prometheus-")
    try:
        archive = fetched(http, base + name + ".tar.gz")
        verify(archive, checksums(fetched(http, base + "sha256sums.txt").decode()), name)
        unpacked(files, archive, scratch)
        files.make_directories(os.path.dirname(os.path.dirname(target)))
        files.rename(os.path.join(scratch, name), os.path.dirname(target))  # False when another installer's is there first
        return installed(files, target)
    finally:
        files.remove_tree(scratch)


def installed(files: Files, target: str) -> str:
    """`target` once the rename into the cache has run; SyncError when no executable stands there (the archive held no
    such directory, or the rename failed), never a path to nothing."""
    if not executable(files, target):
        raise SyncError("prometheus not installed at %s: the release archive's directory could not be moved there" % target)
    return target


def verify(archive: bytes, sums: Dict[str, str], name: str) -> None:
    """Raise SyncError unless the archive's sha256 is the release's listed one."""
    digest = hashlib.sha256(archive).hexdigest()
    if not checksum_matches(digest, sums, name + ".tar.gz"):
        raise SyncError("the downloaded %s.tar.gz does not match the release's sha256sums.txt" % name)


def built_prometheus(version: str, cache_root: str, files: Files, http: Http) -> str:
    return nix_prometheus(version) or release_prometheus(version, cache_root, files, http)


def prometheus_for(version: str, cache_root: str, override: Optional[str], files: Files, http: Http) -> str:
    """The binary `override` names (BACKTEST_PROMETHEUS_BINARY, read once by the tool), else the flake's, else the release's."""
    return override or built_prometheus(version, cache_root, files, http)
