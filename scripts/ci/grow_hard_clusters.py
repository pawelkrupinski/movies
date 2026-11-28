#!/usr/bin/env python3
"""GROW THE HARD-CLUSTER FIXTURE FROM A LEG'S FINDINGS (.github/actions/hard-clusters-ratchet, "Grow the hard-cluster fixture
from this leg's findings"; a `run:` block until 2026-11-28). Runs `scripts/hard-clusters.sh ratchet CODE LOG` under a 20
minute `timeout`, its output teed to hard-clusters-ratchet.log. A ratchet that failed (its extend or re-record red, or past
20m) leaves a half-grown fixture: the step fails with its status and offers nothing to commit. Otherwise the hard-cluster
fixtures it changed are copied to hard-clusters-out/ and, when there are any, the step summary names the films it added.

  grow_hard_clusters.py CODE LOG NAME      env: GITHUB_STEP_SUMMARY"""
from __future__ import annotations

import os
import re
import sys
from typing import Callable, List, Mapping, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

RATCHET_LOG = "hard-clusters-ratchet.log"
OUT = "hard-clusters-out"
FIXTURES = "test/resources/fixtures/corpus/*hard-clusters*"
FILM_LINE = re.compile(r"^\s+[a-z]{2}\s")


def summary(code: str, name: str, log_text: str) -> str:
    films = [line for line in log_text.splitlines() if FILM_LINE.match(line)][:40]
    return "\n".join([f"### hard-cluster ratchet ({code})", "",
                      "The films this leg named, added to the itAll hard-cluster fixture. Download the",
                      f"`hard-clusters-{name}` artifact into `test/resources/fixtures/corpus/`",
                      "and commit it with the fix.", "", "```", *films, "```"]) + "\n"


def grow(argv: Sequence[str], env: Mapping[str, str], files: Files, ratchet: Callable[[Sequence[str], Callable[[str], None]], int],
         changed: Callable[[], List[str]], say: Callable[[str], None]) -> int:
    code, log, name = argv
    if not files.exists(log) or files.size(log) == 0:
        say("no suite log — nothing to read")
        return 0
    files.write_text(RATCHET_LOG, "")

    def tee(line: str) -> None:
        say(line)
        files.append_text(RATCHET_LOG, line + "\n")

    status = ratchet(["timeout", "20m", "scripts/hard-clusters.sh", "ratchet", code, log], tee)
    if status != 0:
        say(f"::warning::hard-cluster ratchet failed (exit {status}): see {RATCHET_LOG} above; no fixture offered")
        return status
    files.make_directories(OUT)
    for path in changed():
        files.disk.write(files.path(OUT, os.path.basename(path)), files.read_bytes(path))
    if files.list(OUT):
        files.append_text(env["GITHUB_STEP_SUMMARY"], summary(code, name, files.read_text(RATCHET_LOG)))
    return 0


def porcelain_paths(porcelain: str) -> List[str]:
    """The paths `git status --porcelain` reports (each line's second field)."""
    return [line.split()[1] for line in porcelain.splitlines() if len(line.split()) > 1]


def changed_fixtures() -> List[str]:
    return porcelain_paths(ci_machine.run(["git", "status", "--porcelain", "--", FIXTURES], capture_output=True, check=True).stdout)


def main() -> int:
    """The composition root: the environment, the disk, scripts/hard-clusters.sh and git."""
    return grow(sys.argv[1:], ci_machine.environment(), Files.here(), ci_machine.stream_lines, changed_fixtures, print)


if __name__ == "__main__":
    sys.exit(main())
