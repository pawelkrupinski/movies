#!/usr/bin/env python3
"""FREE DISK ON A GITHUB.COM HOSTED RUNNER and start the job's peak sampler (.github/actions/free-disk, its one step; a
`run:` block until 2026-11-28). Where / has less than FREE_DISK_ENOUGH_GB (default 40) available, removes the toolchains no
movies job uses (Android SDK, .NET, GHC, CodeQL, Swift, PowerShell, Julia, the preinstalled docker images: every path
optional, a runner image without one just has less to free) and logs and summarises what it freed. Then starts a detached
sampler (`free_disk.py --sample FILE`) that every 5 s rewrites FILE ($RUNNER_TEMP/runner-peaks) with the job's highest
memory in use (MemTotal - MemAvailable) and least free disk on / and on the workspace's filesystem, which
.github/actions/runner-peaks reports at the end. It dies with the job's other processes.

  free_disk.py                  env: FREE_DISK_ENOUGH_GB, RUNNER_TEMP, GITHUB_WORKSPACE, GITHUB_STEP_SUMMARY
  free_disk.py --sample FILE"""
from __future__ import annotations

import math
import os
import sys
from dataclasses import dataclass
from typing import Callable, List, Mapping, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TOOLCHAINS = ["/usr/local/lib/android", "/usr/share/dotnet", "/opt/ghc", "/usr/local/.ghcup", "/opt/hostedtoolcache/CodeQL",
              "/usr/share/swift", "/usr/local/share/powershell"]
JULIA = "/usr/local/julia*"
MEGABYTE, GIGABYTE = 1 << 20, 1 << 30


@dataclass(frozen=True)
class Machine:
    """What the step touches: free bytes of a path, a command's status, a glob, the clock (seconds) and the log."""
    available: Callable[[str], int]
    run: Callable[[Sequence[str]], int]
    glob: Callable[[str], List[str]]
    clock: Callable[[], float]
    say: Callable[[str], None]


def gigabytes(machine: Machine) -> int:
    """`df -BG` rounds up."""
    return math.ceil(machine.available("/") / GIGABYTE)


def free(env: Mapping[str, str], machine: Machine, files: Files) -> None:
    before, start = gigabytes(machine), machine.clock()
    enough = int(env.get("FREE_DISK_ENOUGH_GB") or 40)
    # Only where the room is short: ubuntu-22.04's image (mongod's runner) has ~86 GB free, and deleting the toolchains
    # there cost 225 s of a leg (github.com 41216580092) for nothing a leg needed.
    if before >= enough:
        machine.say(f"free disk on /: {before} GB, enough -- nothing removed")
    else:
        machine.run(["sudo", "rm", "-rf", *TOOLCHAINS, *(machine.glob(JULIA) or [JULIA])])
        machine.run(["docker", "image", "prune", "--all", "--force"])
    after, seconds = gigabytes(machine), int(machine.clock() - start)
    machine.say(f"free disk on /: {before} GB -> {after} GB in {seconds} s")
    files.append_text(env["GITHUB_STEP_SUMMARY"], f"free-disk: {before} GB -> {after} GB free on / ({seconds} s)\n")


def peaks_text(peak_mem_mb: int, min_free_disk_mb: int) -> str:
    return f"peak_mem_mb={peak_mem_mb}\nmin_free_disk_mb={min_free_disk_mb}\n"


def memory_in_use_mb(meminfo: str) -> int:
    """(MemTotal - MemAvailable) in MB from /proc/meminfo's text (kB)."""
    kilobytes = {line.split(":")[0]: int(line.split()[1]) for line in meminfo.splitlines() if line.startswith("Mem")}
    return (kilobytes.get("MemTotal", 0) - kilobytes.get("MemAvailable", 0)) // 1024


def least_free_mb(machine: Machine, paths: Sequence[str]) -> Optional[int]:
    """The smallest free space among the paths' filesystems, in MB (`df -BM` rounds up); None when none can be read."""
    sizes = []
    for path in paths:
        try:
            sizes.append(math.ceil(machine.available(path) / MEGABYTE))
        except OSError:
            pass
    return min(sizes) if sizes else None


def sample_once(peak_mem_mb: int, min_free_disk_mb: int, meminfo: str, free_mb: Optional[int]) -> "tuple[int, int]":
    """The highest memory and least free disk seen so far, after one more look."""
    return max(peak_mem_mb, memory_in_use_mb(meminfo)), min(min_free_disk_mb, free_mb) if free_mb is not None else min_free_disk_mb


def sample(path: str, env: Mapping[str, str], machine: Machine, files: Files, sleep: Callable[[float], None],
           rounds: Optional[int] = None) -> None:
    """The sampler's loop: each pass rewrites `path` whole; `rounds` bounds it for a test (None: until killed)."""
    peak, least = 0, 999999
    while rounds is None or rounds > 0:
        peak, least = sample_once(peak, least, files.read_text("/proc/meminfo"),
                                  least_free_mb(machine, ["/", env["GITHUB_WORKSPACE"]]))
        files.replace_text(path, peaks_text(peak, least))
        sleep(5)
        rounds = None if rounds is None else rounds - 1


def main() -> int:
    """The composition root: the environment, the disk, the processes and the clock."""
    env, files = ci_machine.environment(), Files.here()
    machine = Machine(ci_machine.available_bytes, lambda argv: ci_machine.run(argv).returncode, ci_machine.glob,
                      ci_machine.wall, print)
    if sys.argv[1:2] == ["--sample"]:
        sample(sys.argv[2], env, machine, files, ci_machine.sleep)
        return 0
    free(env, machine, files)
    ci_machine.spawn_detached([sys.executable, os.path.abspath(__file__), "--sample",
                               os.path.join(env["RUNNER_TEMP"], "runner-peaks")])
    return 0


if __name__ == "__main__":
    sys.exit(main())
