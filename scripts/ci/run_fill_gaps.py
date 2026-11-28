#!/usr/bin/env python3
"""FILL THE GAPS THE LAST LEG LISTED, BEFORE THE SUITE (.github/workflows/country-convergence-leg.yml, "Fill the gaps the last
leg listed, before the suite"; a `run:` block until 2026-11-28, after its `. scripts/ci/bounded-step.sh`). The convergence row
alone fills: .github/scripts/convergence-fill.sh `gaps` lists the fetchable gaps of the pinned recording, and when there are some
`worker/Fixtures/runMain scripts.FillMissingFixtures` fetches them for FILL_SECONDS (90) and `pack` archives what it got. The sbt is
ENDED BY THE STEP ITSELF (scripts/lib/processes/tool_bounded.py), inside the step's 5 minutes (280 s from its start): the runner
abandons a step at its timeout without ending it, and an sbt compiled on beside the suite's in the same target/ (run #1880's
germany row: "value forCountry is not a member" of a class both had; scripts/ci/stop-stray-sbt.sh). The runner's CPU is sampled
(scripts/ci/cpu-sampler.sh 15) for the log while it runs.

  run_fill_gaps.py CODE HEAP        env: JVM_OPTIONS, KINOWO_CONVERGENCE_PIN_CORPUS_RUN, FILL_SECONDS, RUNNER_TEMP, GITHUB_WORKSPACE
                                    (+ what the sbt reads: GH_TOKEN, TMDB_API_KEY, DECODO_PROXY_USER, DECODO_PROXY_PASS, ...)"""
from __future__ import annotations

import os
import sys
from typing import Callable, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from processes import tool_python  # noqa: E402
from seams.tool_files import Files  # noqa: E402

FILL = os.path.join(ROOT, ".github/scripts/convergence-fill.sh")
BOUNDED = os.path.join(ROOT, "scripts/lib/processes/tool_bounded.py")
CPU_SAMPLER = os.path.join(HERE, "cpu-sampler.sh")
STEP_SECONDS = 280


def fill(argv: Sequence[str], env: Mapping[str, str], files: Files, capture: Callable[[Sequence[str]], Tuple[int, str]],
         stream: Callable[[Sequence[str]], int], background: Callable[[Sequence[str]], Callable[[], None]],
         clock: Callable[[], float], say: Callable[[str], None]) -> int:
    code, heap = argv
    started = int(clock())
    until = started + int(env.get("FILL_SECONDS") or 90)
    listing = files.path(env["RUNNER_TEMP"], "fill-refetch.tsv")
    status, count = capture([FILL, "gaps", code, env["KINOWO_CONVERGENCE_PIN_CORPUS_RUN"], listing])
    if status != 0:
        return 1
    if int(count.strip() or 0) == 0:
        say("[fill] the last leg listed no fetchable gap of this pair — nothing to fetch")
        return 0
    fixtures, out = files.path(env["GITHUB_WORKSPACE"], "test/resources/fixtures"), files.path(env["RUNNER_TEMP"], "fill-out")
    # As every sbt run of a leg: the runner's whole CPU beside it, on the caller's heap ceiling.
    stop_sampling = background([CPU_SAMPLER, "15"])
    try:
        files.make_directories("fill-upload-source")
        status = stream([*tool_python.isolated(BOUNDED, str(started + STEP_SECONDS - int(clock()))), "sbt", f"-J-Xmx{heap}",
                         *env.get("JVM_OPTIONS", "").split(), "-J-Djdk.http.auth.tunneling.disabledSchemes=",
                         f"worker/Fixtures/runMain scripts.FillMissingFixtures {code} {listing} {fixtures} "
                         f"{out}/test/resources/fixtures {until} fill-upload-source/refused.tsv"])
        return status if status != 0 else stream([FILL, "pack", out, "fill-upload-source/fill.tar.zst"])
    finally:
        stop_sampling()


def capture(argv: Sequence[str]) -> Tuple[int, str]:
    done = ci_machine.run(argv, stdout=ci_machine.PIPE)
    return done.returncode, done.stdout or ""


def main() -> int:
    """The composition root: the environment, the disk, the processes and the clock."""
    return fill(sys.argv[1:], ci_machine.environment(), Files.here(), capture,
                lambda argv: ci_machine.run(argv).returncode, ci_machine.background, ci_machine.wall, print)


if __name__ == "__main__":
    sys.exit(main())
