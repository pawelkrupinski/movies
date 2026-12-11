#!/usr/bin/env python3
"""A TAKES-DRIFT ROW'S STEP: CHECK THAT THE INCREMENTAL STATE ENDS WHERE A WHOLE RESOLVE DOES (.github/workflows/
country-convergence-leg.yml, "Check that the incremental state ends where a whole resolve does"; a `run:` block until
2026-11-28, after its `. scripts/ci/bounded-step.sh`). The row's seeds are drift_seeds.py's (the fixed set of drift-gate-seeds.tsv,
one group of it, `DRIFT_GROUP`, or every group; or its pins) or, for an exploring dispatch, drift_explorer.py's picks; no seed is an error (exit 2), nothing was judged.
identity-drift-check.sh replays them against the row's base and its exit code is the row's:

  0 green; 1 a divergence or a flip the change adds over its base; anything else, the check could not run.

A red writes $RUNNER_TEMP/leg-verdict-why (the leg's commit status says it) and the ::error annotation, both naming the seed
and its one-line reproducer. THE A/A PASSES (`takes-drift-aa-pass*`, harness_aa.py): the head against ITSELF, nothing replayed at a
base and nothing stored, each pass one replay of the group-1 seeds; harness_aa.py judges it and the step is red only when the
harness itself is at fault. A profiled dispatch records a JFR profile of every JVM the replay starts (jfr-every-jvm.sh).

  run_drift_row.py CODE PROFILE        env: DRIFT_ROW, DRIFT_GROUP, DRIFT_PINS, DRIFT_EXPLORE, GITHUB_RUN_ID, GITHUB_RUN_ATTEMPT,
                                       GITHUB_SHA, RUNNER_TEMP (+ the check's: DRIFT_STORE, DRIFT_EXPLORE_REF, DRIFT_FRESH, GH_TOKEN)"""
from __future__ import annotations

import dataclasses
import os
import sys
from typing import Callable, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

DRIFT_CHECK = os.path.join(HERE, "identity-drift-check.sh")
JFR = os.path.join(HERE, "jfr-every-jvm.sh")
Capture = Callable[[Sequence[str], Mapping[str, str]], Tuple[int, str]]  # argv, extra environment -> (status, stdout)
Stream = Callable[[Sequence[str], Mapping[str, str]], int]  # the same, its output left in the log: the status


def seed_command(env: Mapping[str, str], code: str) -> Sequence[str]:
    if env.get("DRIFT_EXPLORE"):
        return ["python3", os.path.join(HERE, "drift_explorer.py"), "pick", "--cc", code, "--count", env["DRIFT_EXPLORE"],
                "--salt", f"{env['GITHUB_RUN_ID']}-{env['GITHUB_RUN_ATTEMPT']}-{env['DRIFT_ROW']}"]
    aa_pass = env["DRIFT_ROW"].startswith("takes-drift-aa-pass")
    return ["python3", os.path.join(HERE, "drift_seeds.py"), "seeds", "--cc", code, "--group",
            "1" if aa_pass else env.get("DRIFT_GROUP", ""), "--pins", env.get("DRIFT_PINS", "")]


def text_or(files: Files, path: str, default: str) -> str:
    """What a file says, its trailing newlines off (`$(cat ... || echo default)`); the default when there is none."""
    return files.read_text(path).rstrip("\n") if files.exists(path) else default


def reasons(env: Mapping[str, str], files: Files, code: str, seed: str, status: int) -> Tuple[str, str]:
    """(the leg's verdict line, the ::error annotation) of a red drift check."""
    folder = files.path(env["RUNNER_TEMP"], "identity-drift")
    title = f"::error title=identity drift ({code}, seed {seed})::"
    if status == 1:
        repro = text_or(files, files.path(folder, "reproduce.txt"), f"IdentityDrift {code} --seed {seed}")
        verdict = text_or(files, files.path(folder, "verdict.txt"), "divergences, or flips the change adds over its base")
        return (f"seed {seed}: {verdict} -- reproduce: {repro}",
                f"{title}{verdict} -- each named in the step log; reproduce: {repro}")
    why = text_or(files, files.path(folder, "verdict.txt"), "the drift replay could not run, so nothing was judged")
    return f"seed {seed}: {why}", f"{title}{why} -- see the step log"


@dataclasses.dataclass(frozen=True)
class Leg:
    """What one drift row replays: its seeds, the line saying so, the check's argv and the environment it runs in; or
    why there is nothing to judge (`refusal`)."""
    seeds: str
    seed: str
    announcement: str
    check: Sequence[str]
    extra: Mapping[str, str]
    refusal: str


def leg_plan(env: Mapping[str, str], code: str, profile: str, folder: str, listing: str) -> Leg:
    """The leg of a drift row from the seeds its picker listed (`folder`: where the check writes)."""
    row, pins = env["DRIFT_ROW"], env.get("DRIFT_PINS", "")
    seeds = listing.rstrip("\n")
    seed = seeds.replace(" ", ",")
    refusal = (f"::error title=identity drift ({code})::no seed for {row} from pins '{pins}' or drift-gate-seeds.tsv -- "
               "nothing was judged") if not seeds else ""
    aa_pass = row.startswith("takes-drift-aa-pass")
    extra = {"DRIFT_BASE": env["GITHUB_SHA"], "DRIFT_STORE": ""} if aa_pass else {}
    check = [DRIFT_CHECK, code, folder]
    # A profiled dispatch: a JFR profile of every JVM the replay starts, the profile script sourced into its shell.
    argv = ["bash", "-c", '. "$0"; exec "$@"', JFR, *check] if profile == "true" else check
    return Leg(seeds, seed, f"{row} ({code}) replays its fixed seed(s) {seeds} (group '{env.get('DRIFT_GROUP') or 'all'}', "
               f"pins '{pins}'; drift-gate-seeds.tsv), judged against its base", argv,
               {**extra, "DRIFT_SEED_LIST": seeds, "DRIFT_SEED": seed}, refusal)


def drift_row(argv: Sequence[str], env: Mapping[str, str], files: Files, capture: Capture, stream: Stream,
              say: Callable[[str], None]) -> int:
    code, profile = argv
    aa_pass = env["DRIFT_ROW"].startswith("takes-drift-aa-pass")
    status, listing = capture(seed_command(env, code), {})
    if status != 0:
        return status
    folder = files.path(env["RUNNER_TEMP"], "identity-drift")
    leg = leg_plan(env, code, profile, folder, listing)
    if leg.refusal:
        say(leg.refusal)
        return 2
    say(leg.announcement)
    result = stream(leg.check, leg.extra)
    why_file = files.path(env["RUNNER_TEMP"], "leg-verdict-why")
    if aa_pass:
        verdict_file = files.path(folder, "verdict.txt")
        judged = stream(["python3", os.path.join(HERE, "harness_aa.py"), "judge", "--cc", code, "--code", str(result),
                         "--verdict", verdict_file], leg.extra)
        if judged != 0:
            files.write_text(why_file, f"harness A/A, seed {leg.seed}: "
                             f"{text_or(files, verdict_file, 'could not run')}\n")
        return judged
    if result != 0:
        why, annotation = reasons(env, files, code, leg.seed, result)
        files.write_text(why_file, why + "\n")
        say(annotation)
    return result


def capture(argv: Sequence[str], extra: Mapping[str, str]) -> Tuple[int, str]:
    done = ci_machine.run(argv, stdout=ci_machine.PIPE, extra_env=extra)
    return done.returncode, done.stdout or ""


def main() -> int:
    """The composition root: the environment, the disk and the processes."""
    return drift_row(sys.argv[1:], ci_machine.environment(), Files.here(), capture,
                     lambda argv, extra: ci_machine.run(argv, extra_env=extra).returncode, print)


if __name__ == "__main__":
    sys.exit(main())
