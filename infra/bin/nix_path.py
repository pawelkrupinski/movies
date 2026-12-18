#!/usr/bin/env python3
"""Where nix is: PATH if it has it, else the standard install locations. The ONE place infra/bin's tools
(deploy, stage-nixos-closures, nix-update, fleet_hosts.py, check) find nix.

WHY (2026-11-17). Nix was reinstalled (Determinate, 2026-11-15) at /nix/var/nix/profiles/default/bin/nix, and a
login shell's PATH does not always carry it: the installer's shell hook is in /etc/zshrc, which a macOS upgrade
rewrites and a non-interactive shell never reads. `infra/bin/deploy monitoring-1` then answered
`COULD NOT MEASURE: nix is not on PATH` with nix installed and working. The tools now look where nix installs, and
put its bin directory on their own PATH, so every nix-* they start (nix-store, nix-env, nix's own helpers) is found
the same way. Not found anywhere is an ERROR that says what to do -- never a skipped measurement.

    import nix_path; nix_path.put_nix_on_path()     # in a Python tool, before its first nix call
    PATH="$(python3 bin/nix_path.py):$PATH"         # in a shell tool: prints nix's bin directory, or exits 1

NIX_PATH_CANDIDATES (colon-separated) overrides the install locations; the tests use it.
"""
import os
import sys
from typing import MutableMapping, Optional, Protocol, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts", "lib"))
from processes import machine  # noqa: E402

# Determinate's and the upstream multi-user installer's default profile; a single-user install's profile; NixOS.
CANDIDATES = ("/nix/var/nix/profiles/default/bin/nix", "~/.nix-profile/bin/nix", "/run/current-system/sw/bin/nix")


class NixNotFound(Exception):
    """nix is on neither PATH nor any install location."""


class Reads(Protocol):
    """What the search reads of the machine: the environment, PATH's lookup, an executable file."""

    def environment(self) -> MutableMapping[str, str]: ...

    def which(self, path: str) -> Optional[str]: ...

    def is_executable(self, path: str) -> bool: ...


class LiveReads:
    """The real machine: one effect a method."""

    def environment(self) -> MutableMapping[str, str]:
        return machine.environment()

    def which(self, path: str) -> Optional[str]:
        return machine.on_path("nix", path)

    def is_executable(self, path: str) -> bool:
        return machine.is_executable(path)


LIVE = LiveReads()


def install_locations(override: Optional[str]) -> Sequence[str]:
    return tuple(override.split(":")) if override else CANDIDATES


def resolved(candidate: str, home: str) -> str:
    return home + candidate[1:] if candidate.startswith("~/") else candidate


def not_found_message(candidates: Sequence[str]) -> str:
    return ("nix not found on PATH or at " + ", ".join(candidates) + "; install it "
            "(curl -fsSL https://install.determinate.systems/nix | sh -s -- install) or add its bin directory to "
            "PATH (export PATH=/nix/var/nix/profiles/default/bin:$PATH)")


def path_with(nix: str, path: str) -> str:
    return os.path.dirname(nix) + (":" + path if path else "")


def find_nix(path: Optional[str] = None, home: Optional[str] = None, candidates: Optional[Sequence[str]] = None,
             reads: Reads = LIVE) -> str:
    """nix's absolute path: the one PATH finds, else the first executable install location."""
    environ = reads.environment()
    found = reads.which(environ.get("PATH", os.defpath) if path is None else path)
    if found:
        return os.path.abspath(found)
    home = os.path.expanduser("~") if home is None else home
    candidates = install_locations(environ.get("NIX_PATH_CANDIDATES")) if candidates is None else candidates
    for candidate in candidates:
        resolved_path = resolved(candidate, home)
        if reads.is_executable(resolved_path):
            return resolved_path
    raise NixNotFound(not_found_message(candidates))


def put_nix_on_path(environ: Optional[MutableMapping[str, str]] = None, candidates: Optional[Sequence[str]] = None,
                    reads: Reads = LIVE) -> str:
    """Find nix and make sure `environ`'s PATH (the process's own by default) reaches it, so a bare `nix` in an
    argv -- and every nix-* tool beside it -- runs. Returns nix's path; raises NixNotFound."""
    environ = reads.environment() if environ is None else environ
    path = environ.get("PATH", os.defpath)
    nix = find_nix(path=path, home=environ.get("HOME"), candidates=candidates, reads=reads)
    if not reads.which(path):
        environ["PATH"] = path_with(nix, path)
    return nix


def main():
    try:
        print(os.path.dirname(find_nix()))
    except NixNotFound as exc:
        print(exc, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
