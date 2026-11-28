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
from typing import Optional

INFRA = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
NIX_CANDIDATES = ("nix", "/nix/var/nix/profiles/default/bin/nix", os.path.expanduser("~/.nix-profile/bin/nix"))


class SyncError(Exception):
    """The copy could not be brought up to date; exit 2 with the reason."""


def find_nix() -> Optional[str]:
    for candidate in NIX_CANDIDATES:
        found = shutil.which(candidate)
        if found:
            return found
    return None


def nix_prometheus(version: str) -> Optional[str]:
    """The movies flake's nixpkgs prometheus, when it is `version`; else None."""
    nix = find_nix()
    if not nix:
        return None
    common = [nix, "--extra-experimental-features", "nix-command flakes"]
    flake_version = subprocess.run(common + ["eval", "--raw", "--inputs-from", INFRA, "nixpkgs#prometheus.version"],
                                   capture_output=True, text=True)
    if flake_version.returncode != 0 or flake_version.stdout.strip() != version:
        if flake_version.returncode == 0:
            print("prometheus: the flake's nixpkgs has %s, production ran %s: using the upstream release"
                  % (flake_version.stdout.strip(), version))
        return None
    built = subprocess.run(common + ["build", "--no-link", "--print-out-paths", "--inputs-from", INFRA,
                                     "nixpkgs#prometheus"], capture_output=True, text=True)
    if built.returncode != 0:
        return None
    binary = os.path.join(built.stdout.strip().splitlines()[-1], "bin", "prometheus")
    return binary if os.access(binary, os.X_OK) else None


def release_prometheus(version: str, cache_root: str) -> str:
    """The upstream release of `version` for this machine, checksum-verified, kept under the cache."""
    system = platform.system().lower()
    arch = {"x86_64": "amd64", "amd64": "amd64", "arm64": "arm64", "aarch64": "arm64"}[platform.machine().lower()]
    name = "prometheus-%s.%s-%s" % (version, system, arch)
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
        sums = {fields[1]: fields[0] for fields in (line.split() for line in listing.splitlines()) if fields}
        with open(archive, "rb") as handle:
            if hashlib.sha256(handle.read()).hexdigest() != sums.get(name + ".tar.gz"):
                raise SyncError("the downloaded %s.tar.gz does not match the release's sha256sums.txt" % name)
        with tarfile.open(archive) as tar:
            tar.extractall(scratch, filter="data")
        os.makedirs(os.path.dirname(os.path.dirname(target)), exist_ok=True)
        os.replace(os.path.join(scratch, name), os.path.dirname(target))
        return target
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def prometheus_for(version: str, cache_root: str) -> str:
    override = os.environ.get("BACKTEST_PROMETHEUS_BINARY")
    if override:
        return override
    return nix_prometheus(version) or release_prometheus(version, cache_root)
