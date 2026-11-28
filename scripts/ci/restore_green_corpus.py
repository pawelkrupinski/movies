#!/usr/bin/env python3
"""RESTORE THE LAST GREEN LEG'S CORPUS for the convergence provenance diff (.github/actions/convergence-setup, "Restore the
last green leg's corpus for the provenance diff"; a `run:` block until 2026-11-28). The release's `corpus-green-<code>.txt`
marker names the recording run the last green leg replayed; unless that is today's run, its corpus archive is downloaded
and unpacked, and the step exports where it lies to the next ones through $GITHUB_ENV. A marker or archive that does not
exist is no diff; a failed read (scripts/ci/gh-optional.sh) fails the step.

  env: CODE, FIXTURE_RELEASE_TAG, KINOWO_CONVERGENCE_CORPUS_RUN, GITHUB_ENV, GITHUB_WORKSPACE, GH_TOKEN"""
from __future__ import annotations

import os
import sys
from typing import Callable, List, Mapping, Optional

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import ci_machine  # noqa: E402

GH_OPTIONAL = os.path.join(HERE, "gh-optional.sh")


class Seams:
    """What the step touches: the optional download (True when present; raises when the read failed), the marker's
    text, the archive's unpacking, the exported variables and the log."""

    def __init__(self, download: Callable[[List[str]], bool], read_marker: Callable[[str], str],
                 unpack: Callable[[str, str], None], export: Callable[[str], None], say: Callable[[str], None]) -> None:
        self.download, self.read_marker, self.unpack, self.export, self.say = download, read_marker, unpack, export, say


def restore(env: Mapping[str, str], cwd: str, seams: Seams) -> None:
    code, tag = env["CODE"], env["FIXTURE_RELEASE_TAG"]
    marker = f"corpus-green-{code}.txt"
    if not seams.download(["release", "download", tag, "--pattern", marker, "--dir", "green-marker", "--clobber"]):
        seams.say(f"no {marker} yet — no last-green corpus to compare against")
        return
    fields = seams.read_marker(f"green-marker/{marker}").split("\n", 1)[0].split(None, 1)
    green, recorded = fields[0], fields[1] if len(fields) > 1 else ""
    seams.say(f"last green {code} leg replayed recording run {green} ({recorded})")
    seams.export(f"KINOWO_CONVERGENCE_GREEN_CORPUS_RUN={green}")
    seams.export(f"KINOWO_CONVERGENCE_GREEN_CORPUS_RECORDED_AT={recorded}")
    if green == env.get("KINOWO_CONVERGENCE_CORPUS_RUN", ""):
        seams.say("same corpus as today")
    elif seams.download(["run", "download", green, "--name", f"scrape-fixtures-{code}", "--dir", "green-archive"]):
        seams.unpack(f"green-archive/scrapes-{code}.tar.gz", "green-corpus")
        seams.export(f"KINOWO_CONVERGENCE_GREEN_CORPUS_DIR={cwd}/green-corpus/test/resources/fixtures/corpus")
    else:
        seams.say(f"recording run {green}'s corpus is no longer downloadable — no diff")


def optional_download(args: List[str]) -> bool:
    done = ci_machine.run([GH_OPTIONAL, *args], capture_output=True)
    if done.returncode != 0:
        sys.stderr.write(done.stderr)
        raise SystemExit(1)
    return done.stdout.strip() == "present"


def read_marker(path: str) -> str:
    with open(path) as handle:
        return handle.read()


def unpack(archive: str, into: str) -> None:
    os.makedirs(into, exist_ok=True)
    ci_machine.run(["tar", "-xzf", archive, "-C", into], check=True)


def exporter(github_env: str) -> Callable[[str], None]:
    def export(line: str) -> None:
        with open(github_env, "a") as handle:
            handle.write(line + "\n")
    return export


def main() -> int:
    """The composition root: the environment, gh-optional.sh, tar and the files."""
    env = ci_machine.environment()
    restore(env, os.getcwd(), Seams(optional_download, read_marker, unpack, exporter(env["GITHUB_ENV"]), print))
    return 0


if __name__ == "__main__":
    sys.exit(main())
