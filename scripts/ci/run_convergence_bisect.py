#!/usr/bin/env python3
"""BISECT A CONVERGENCE LEG OVER THE PIPELINE COMMITS SINCE THE LAST GREEN ONE (.github/workflows/convergence-bisect.yml,
bisect job, "Bisect over the pipeline commits since the last green leg"; a `run:` block until 2026-11-28). The bisect tools
are copied OUT of the checkout first, to $RUNNER_TEMP/bisect: `git bisect` rewrites the working tree under a running
script (this one is loaded whole before it starts; it imports nothing later). Then `convergence-bisect.sh last-green` finds
the newest green leg of this country (exit 1: none in the last 60 runs, so the summary says there is nothing to bisect from
and the step passes; any other failure is an unreadable run list, an outage, which fails the step so it is seen) and
`convergence-bisect.sh bisect GOOD BAD` replays the sample between them. The first bad commit, when one was pinned, goes
to $GITHUB_OUTPUT as `first-bad`.

  run_convergence_bisect.py        env: RUNNER_TEMP, COUNTRY, WORKFLOW, BAD, GITHUB_OUTPUT, GITHUB_STEP_SUMMARY (and
                                   what the sample replays run on: the step's env)"""
from __future__ import annotations

import os
import sys
from typing import Callable, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TOOLS = [".github/scripts/convergence-bisect.sh", ".github/scripts/convergence_bisect.py",
         ".github/scripts/convergence-bisect-step.sh", ".github/convergence-paths.txt"]
Capture = Callable[[Sequence[str], Mapping[str, str]], Tuple[int, str]]  # argv, extra environment -> (status, stdout)
Stream = Callable[[Sequence[str], Mapping[str, str]], int]  # the same, its output left in the log: the status


def bisect(env: Mapping[str, str], files: Files, capture: Capture, stream: Stream, say: Callable[[str], None]) -> int:
    tools = files.path(env["RUNNER_TEMP"], "bisect")
    for source in TOOLS:
        files.copy_script(source, files.path(tools, os.path.basename(source)))
    first_bad = files.path(tools, "first-bad")
    # One replay of the sample at whatever commit bisect checked out: 0 green, 1 red, 125 untestable.
    extra = {"CONVERGENCE_PATHS_FILE": files.path(tools, "convergence-paths.txt"), "FIRST_BAD_FILE": first_bad,
             "STEP_COMMAND": files.path(tools, "convergence-bisect-step.sh")}
    script = files.path(tools, "convergence-bisect.sh")
    stream(["git", "checkout", "-q", "--", "test/resources"], extra)
    found, good = capture([script, "last-green"], extra)
    country = env["COUNTRY"]
    if found == 1:
        files.append_text(env["GITHUB_STEP_SUMMARY"], f"### Convergence bisect — {country}\n"
                          f"No green {country} leg in the last 60 runs — nothing to bisect from.\n")
        return 0
    if found != 0:
        say(f"::error::could not read the earlier {env['WORKFLOW']} runs to find the last green {country} leg")
        return 1
    status = stream([script, "bisect", good.rstrip("\n"), env["BAD"]], extra)
    if status != 0:
        return status
    if files.exists(first_bad) and files.size(first_bad) > 0:
        files.append_text(env["GITHUB_OUTPUT"], f"first-bad={files.read_text(first_bad).rstrip(chr(10))}\n")
    return 0


def capture(argv: Sequence[str], extra: Mapping[str, str]) -> Tuple[int, str]:
    """The command's status and stdout (its stderr stays in the log)."""
    done = ci_machine.run(argv, stdout=ci_machine.PIPE, extra_env=extra)
    return done.returncode, done.stdout or ""


def main() -> int:
    """The composition root: the environment, the disk and the bisect tools."""
    return bisect(ci_machine.environment(), Files.here(), capture,
                  lambda argv, extra: ci_machine.run(argv, extra_env=extra).returncode, print)


if __name__ == "__main__":
    sys.exit(main())
