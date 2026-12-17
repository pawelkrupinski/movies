"""The Prometheus binary the local backtest replays on (infra/bin/backtest-alerts-local, step 2): the override, the movies
flake's own build when its version is the one production ran, else the upstream release, checksum-verified and kept under
the cache. SyncError is every step of that tool's failure to bring its copy up to date (exit 2 with the reason)."""

from __future__ import annotations

import hashlib
import os
import platform
import shutil
import subprocess
import tarfile
import tempfile
import urllib.request
from typing import Dict, Optional

from backtest_local_binary_values import built_binary, checksum_matches, checksums, first_present, flake_verdict, release_name

INFRA = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NIX_FLAGS = ("--extra-experimental-features", "nix-command flakes")
NIX_CANDIDATES = ("nix", "/nix/var/nix/profiles/default/bin/nix", os.path.expanduser("~/.nix-profile/bin/nix"))


class SyncError(Exception):
    """The copy could not be brought up to date; exit 2 with the reason."""


def find_nix() -> Optional[str]:
    return first_present([shutil.which(candidate) for candidate in NIX_CANDIDATES])


def nix_prometheus(version: str) -> Optional[str]:
    """The movies flake's nixpkgs prometheus, when it is `version`; else None."""
    nix = find_nix()
    return flake_prometheus(nix, version) if nix else None


def flake_prometheus(nix: str, version: str) -> Optional[str]:
    return flake_build(nix) if flake_has(nix, version) else None


def flake_has(nix: str, version: str) -> bool:
    """Whether the flake's nixpkgs prometheus is `version` (saying so when it is another)."""
    flake_version = subprocess.run([nix, *NIX_FLAGS, "eval", "--raw", "--inputs-from", INFRA, "nixpkgs#prometheus.version"],
                                   capture_output=True, text=True)
    matches, said = flake_verdict(flake_version.returncode, flake_version.stdout, version)
    if said:
        print(said)
    return matches


def flake_build(nix: str) -> Optional[str]:
    """The flake's prometheus built, its binary when it is executable."""
    built = subprocess.run([nix, *NIX_FLAGS, "build", "--no-link", "--print-out-paths", "--inputs-from", INFRA,
                            "nixpkgs#prometheus"], capture_output=True, text=True)
    binary = built_binary(built.returncode, built.stdout)
    return binary if os.access(binary, os.X_OK) else None


def release_prometheus(version: str, cache_root: str) -> str:
    """The upstream release of `version` for this machine, checksum-verified, kept under the cache."""
    name = release_name(platform.system(), platform.machine(), version)
    target = os.path.join(cache_root, "prometheus", name, "prometheus")
    if os.access(target, os.X_OK):
        return target
    base = "https://github.com/prometheus/prometheus/releases/download/v%s/" % version
    scratch = tempfile.mkdtemp(prefix=".prometheus-", dir=cache_root)
    try:
        archive = os.path.join(scratch, name + ".tar.gz")
        urllib.request.urlretrieve(base + name + ".tar.gz", archive)
        with urllib.request.urlopen(base + "sha256sums.txt") as response:
            listing: str = response.read().decode()
        verify(archive, checksums(listing), name)
        with tarfile.open(archive) as tar:
            tar.extractall(scratch, filter="data")
        os.makedirs(os.path.dirname(os.path.dirname(target)), exist_ok=True)
        os.replace(os.path.join(scratch, name), os.path.dirname(target))
        return target
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def verify(archive: str, sums: Dict[str, str], name: str) -> None:
    """Raise SyncError unless the archive's sha256 is the release's listed one."""
    with open(archive, "rb") as handle:
        digest = hashlib.sha256(handle.read()).hexdigest()
    if not checksum_matches(digest, sums, name + ".tar.gz"):
        raise SyncError("the downloaded %s.tar.gz does not match the release's sha256sums.txt" % name)


def built_prometheus(version: str, cache_root: str) -> str:
    return nix_prometheus(version) or release_prometheus(version, cache_root)


def prometheus_for(version: str, cache_root: str, override: Optional[str]) -> str:
    """The binary `override` names (BACKTEST_PROMETHEUS_BINARY, read once by the tool), else the flake's, else the release's."""
    return override or built_prometheus(version, cache_root)
