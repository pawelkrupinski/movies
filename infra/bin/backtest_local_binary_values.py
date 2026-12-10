"""THE VALUES of infra/bin/backtest_local_binary.py: the first nix found, what the flake's prometheus version says, the
built binary's path, the release's name and its checksum listing. No IO."""
from typing import Dict, Optional, Sequence, Tuple

ARCHITECTURES = {"x86_64": "amd64", "amd64": "amd64", "arm64": "arm64", "aarch64": "arm64"}


def first_present(found: Sequence[Optional[str]]) -> Optional[str]:
    """The first of the lookups that found something."""
    return next((path for path in found if path), None)


def flake_verdict(code: int, stdout: str, version: str) -> Tuple[bool, str]:
    """Whether the flake's nixpkgs prometheus is `version`, and what to say when it is another one ("" otherwise)."""
    if code != 0:
        return False, ""
    flake = stdout.strip()
    if flake == version:
        return True, ""
    return False, "prometheus: the flake's nixpkgs has %s, production ran %s: using the upstream release" % (flake, version)


def built_binary(code: int, stdout: str) -> str:
    """The prometheus binary a `nix build --print-out-paths` made, "" when it failed."""
    return "" if code != 0 else stdout.strip().splitlines()[-1] + "/bin/prometheus"


def release_name(system: str, machine: str, version: str) -> str:
    """`prometheus-<version>.<system>-<arch>`: the release's directory and archive stem for this machine."""
    return "prometheus-%s.%s-%s" % (version, system.lower(), ARCHITECTURES[machine.lower()])


def checksums(listing: str) -> Dict[str, str]:
    """A sha256sums.txt: file name -> digest."""
    return {fields[1]: fields[0] for fields in (line.split() for line in listing.splitlines()) if fields}


def checksum_matches(digest: str, sums: Dict[str, str], archive_name: str) -> bool:
    return digest == sums.get(archive_name)
