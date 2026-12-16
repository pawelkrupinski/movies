#!/usr/bin/env python3
"""JUDGE A RECORDING'S PER-ORIGIN HEALTH (.github/actions/convergence-publish, "Judge this recording's per-origin health"; a
`run:` block until 2026-11-28). Runs scripts/ci/recording_health.py over the enrichment tree against the last healthy
recording's manifest and writes the step's outputs to $GITHUB_OUTPUT:

  healthy  true only on verdict 0; false on everything else, a recording this step could not judge included (an unjudged
           recording is not a healthy one, so the leg fails after the publishes rather than let a refusing night through)
  unknown  on verdict 3 (flagged origins refused with the residential proxy unreachable, or an origin down for everyone):
           `proxy-unreachable` when the manifest says so, else `origin-down`
  down     the origins down for everyone, space-separated: their previous recording is kept either way

What this recording asked is what it got since THE LEG started fetching the tree it extends (RESTORE_MARKER's mtime), never since
the run was created: a leg waits in the queue for hours, and an earlier recording still running then publishes its own
refusals into the tree this one restores (Record scrape fixtures #267, created 16:56Z, its germany leg at 23:20Z, was failed
for the 40 refusals #265 had met at 21Z; it had been refused nothing itself).

  judge_recording_health.py        env: CODE, FIXTURE_RELEASE_TAG, RUNNER_TEMP, GITHUB_OUTPUT, GITHUB_STEP_SUMMARY
                                   (+ GH_TOKEN)"""
from __future__ import annotations

import json
import os
import sys
from dataclasses import dataclass
from typing import Callable, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

# Written by scripts/ci/in-background.sh when .github/actions/convergence-setup starts fetching the enrichment tree.
RESTORE_MARKER = "tree-restore.started"


@dataclass(frozen=True)
class Seams:
    """What the step touches: a command's (status, stdout) with its stderr shown, a command streaming to the log (its
    status), the manifest's text (None when unreadable), the step's outputs and the log."""
    capture: Callable[[Sequence[str]], Tuple[int, str]]
    stream: Callable[[Sequence[str]], int]
    read_manifest: Callable[[str], "str | None"]
    output: Callable[[str], None]
    say: Callable[[str], None]


def flags(manifest_text: "str | None") -> "dict[str, str] | None":
    """The manifest's origin -> flag map; None when the manifest is unreadable or has no `flags`."""
    try:
        return dict(json.loads(manifest_text or "")["flags"])
    except (ValueError, KeyError, TypeError):
        return None


def leg_start(files: Files, runner_temp: str) -> "float | None":
    """When this leg started fetching the tree it records into (epoch seconds); None when setup left no marker."""
    try:
        return files.mtime(os.path.join(runner_temp, RESTORE_MARKER))
    except FileNotFoundError:
        return None


def judge(env: Mapping[str, str], since: "float | None", seams: Seams) -> None:
    code, manifest = env["CODE"], f"recording-health-{env['CODE']}.json"

    def unjudged(why: str) -> None:
        seams.say(f"::error::{why} — recording health not judged, failing the recording unjudged")
        seams.output("healthy=false")

    if since is None:
        return unjudged(f"no {RESTORE_MARKER} says when this leg started")
    previous = os.path.join(env["RUNNER_TEMP"], f"previous-{manifest}")
    status, present = seams.capture([os.path.join(HERE, "gh-optional.sh"), "release", "download", env["FIXTURE_RELEASE_TAG"],
                                     "--pattern", manifest, "--output", previous, "--clobber"])
    if status != 0:
        return unjudged(f"cannot read {manifest}")
    if present.strip() != "present":
        seams.say(f"no {manifest} on {env['FIXTURE_RELEASE_TAG']} yet — judged against the absolute floor alone")
    verdict = seams.stream(["python3", os.path.join(HERE, "recording_health.py"),
                            f"test/resources/fixtures/enrichment-{code}", "--since", str(since), "--previous", previous,
                            "--write", manifest, "--summary", env["GITHUB_STEP_SUMMARY"], "--title", code])
    verdict_outputs(verdict, code, flags(seams.read_manifest(manifest)), seams)


def verdict_outputs(verdict: int, code: str, found: "dict[str, str] | None", seams: Seams) -> None:
    """3 is UNKNOWN for one of two reasons, read off the manifest's flags: the proxy unreachable (a red still, the proxy to
    fix), or an origin down for everyone -- a 5xx direct AND through the proxy (no red: the previous recording is kept)."""
    if verdict == 3:
        seams.output("unknown=" + ("proxy-unreachable" if found and "proxy-unreachable" in found.values() else "origin-down"))
    elif verdict not in (0, 1):
        seams.say(f"::error::recording_health.py could not judge {code}'s recording ({verdict}) — failing it unjudged")
    seams.output("down=" + " ".join(origin for origin, reason in (found or {}).items() if reason == "origin-down"))
    seams.output(f"healthy={'true' if verdict == 0 else 'false'}")


def capture(argv: Sequence[str]) -> Tuple[int, str]:
    done = ci_machine.run(argv, capture_output=True)
    sys.stderr.write(done.stderr)
    return done.returncode, done.stdout


def main() -> int:
    """The composition root: the environment, gh, recording_health.py and the files."""
    env, files = ci_machine.environment(), Files.here()
    seams = Seams(capture, lambda argv: ci_machine.run(argv).returncode, lambda path: files.read_text_or(path, "") or None,
                  lambda line: files.append_text(env["GITHUB_OUTPUT"], line + "\n"), print)
    judge(env, leg_start(files, env["RUNNER_TEMP"]), seams)
    return 0


if __name__ == "__main__":
    sys.exit(main())
