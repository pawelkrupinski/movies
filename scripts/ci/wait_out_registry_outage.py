#!/usr/bin/env python3
"""Run a command against the image registry, and when it lost the registry, wait for it to answer and run it once more.

  wait_out_registry_outage.py <registry host> -- <command>...
  env: IMAGE_PUSH_WAIT_SECONDS (default 600), IMAGE_PUSH_POLL_SECONDS (15)

main.yml's publish-web / publish-worker run their `docker login` + `docker buildx imagetools create` through it.

THE REGISTRY GONE. registry.kinowo.net sits on k3s-worker-1, whose nixos-auto-apply switches the host once a pushed
commit's closure is staged -- for an infra commit, while that same commit's Main run is still going. Main #2906
(2026-11-25 20:57Z, a nixpkgs bump staged at 20:42) met Caddy restarting: `docker login` got "dial tcp ...:443: connect:
connection refused" and both publish jobs failed, with nothing wrong in the image. The daily 04:00 UTC registry-prune
stops the registry the same way (infra/nix/modules/roles/registry.nix). Such an outage is minutes long and ENDS, so,
as scripts/ci/build-image.sh does for the build, a command whose output has a line naming the registry with a refused
connection, a reset, a timeout or a 502/503 waits, bounded, until the registry's /v2/ answers (200, or 401 asking for a
login) and runs once more, saying on the run what it lost and how long it waited -- never a silent retry. A registry
still gone at the deadline fails naming it; any other failure is the command's verdict as it stands.

Stdlib only: the publish jobs check out .github and scripts/ci, nothing else. Tested by wait_out_registry_outage_test.py."""
from __future__ import annotations

import datetime
import re
import sys
from typing import Callable, List, Optional, Protocol, Tuple
import ci_machine  # noqa: E402

LOST = re.compile(r"connection refused|connection reset by peer|i/o timeout|no such host|502 Bad Gateway"
                  r"|503 Service Unavailable")
SERVING = ("200", "401")


class Registry(Protocol):
    """What the wait asks of the machine: `LiveRegistry` answers from it, a unit test's from a table."""

    def execute(self, command: List[str]) -> Tuple[int, str]: ...

    def probe(self, host: str) -> str: ...  # the HTTP status curl printed; empty when it printed none

    def monotonic(self) -> float: ...

    def sleep(self, seconds: float) -> None: ...


class LiveRegistry:
    """The command, curl, the monotonic clock and sleep (the leaf: each method one effect)."""

    def execute(self, command: List[str]) -> Tuple[int, str]:
        """The command's exit status and what it said (stdout and stderr, merged)."""
        done = ci_machine.run(command, stdout=ci_machine.PIPE, stderr=ci_machine.STDOUT)
        return done.returncode, done.stdout or ""

    def probe(self, host: str) -> str:
        done = ci_machine.run(["curl", "-s", "-o", "/dev/null", "-w", "%{http_code}", "--max-time", "10",
                               f"https://{host}/v2/"], capture_output=True)
        return (done.stdout or "").strip()

    def monotonic(self) -> float:
        return ci_machine.monotonic()

    def sleep(self, seconds: float) -> None:
        ci_machine.sleep(seconds)


LIVE: Registry = LiveRegistry()  # what each call uses unless handed another


def run(command: List[str], registry: Registry = LIVE) -> Tuple[int, str]:
    """The command's exit status and what it said (stdout and stderr, merged), echoed as it ends."""
    status, said = registry.execute(command)
    sys.stdout.write(said)
    sys.stdout.flush()
    return status, said


def lost_registry(host: str, said: str) -> Optional[str]:
    """What took the registry away, when a line naming it says it went (else None)."""
    for line in said.splitlines():
        found = LOST.search(line) if host in line else None
        if found:
            return found.group(0)
    return None


def wait_for(host: str, lost: str, limit: float, poll: float, registry: Registry = LIVE) -> Tuple[str, float]:
    """Probe until the registry serves or `limit` seconds pass: (its last answer, seconds waited)."""
    started = registry.monotonic()
    while True:
        answer = registry.probe(host) or "000"  # curl said nothing: no connection
        waited = registry.monotonic() - started
        if answer in SERVING or waited >= limit:
            return answer, waited
        print(f"lost {host} ({lost}): it answers {answer}, waiting for it ({waited:.0f} s of {limit:.0f} s)", flush=True)
        registry.sleep(poll)


def why_gone(wall: float) -> str:
    """The reason to give for the outage, by the UTC time of day `wall` (epoch seconds) it was met at."""
    hhmm = datetime.datetime.fromtimestamp(wall, datetime.timezone.utc).strftime("%H%M")
    if "0400" <= hhmm < "0420":
        return "the image registry was stopped by its daily 04:00 UTC registry-prune (infra/nix/modules/roles/registry.nix)"
    return "the image registry was down or restarting (a host switch on k3s-worker-1, or its daily prune)"


def main(argv: List[str], wall: Callable[[], float], registry: Registry = LIVE) -> int:
    if len(argv) < 3 or argv[1] != "--":
        print("usage: wait_out_registry_outage.py <registry host> -- <command>...", file=sys.stderr)
        return 2
    host, command = argv[0], argv[2:]
    status, said = run(command, registry)
    lost = lost_registry(host, said) if status else None
    if not lost:
        return status
    why = why_gone(wall())
    limit = float(ci_machine.environment().get("IMAGE_PUSH_WAIT_SECONDS", "600"))
    answer, waited = wait_for(host, lost, limit, float(ci_machine.environment().get("IMAGE_PUSH_POLL_SECONDS", "15")), registry)
    if answer not in SERVING:
        print(f"::error::lost {host}: {lost}, and it still answered {answer} after {limit:.0f} s -- {why}, not the command")
        return status
    print(f"::warning::lost {host}: {lost} -- {why}; it answered again after {waited:.0f} s: running once more", flush=True)
    return run(command, registry)[0]


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], ci_machine.wall))
