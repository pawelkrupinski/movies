#!/usr/bin/env python3
"""The rolling-release writes a recording convergence leg makes (.github/actions/convergence-publish), and the pin its
verify makes (verify-scrape-recording.yml). convergence-publish.sh, beside it, is the name its callers run.

  convergence-publish.sh tree <code> <complete> <log>
      Upload enrichment-upload/enrichment-<code>.tar.zst over the country's working asset -- and, when the leg's boot
      completed (`[<code>] boot complete` in <log>, <complete> = true, a corpus run in KINOWO_CONVERGENCE_CORPUS_RUN),
      its PINNED copy enrichment-<code>-<corpus run>.tar.zst in the same call, named to the next step in $GITHUB_ENV as
      KINOWO_PINNED_TREE. Retires the gzip working asset.
  convergence-publish.sh verified-pin <recording run> <codes> <verdict> <diagnostics dir>
      THE PIN GUARD (Verify scrape recording's `pin` job; convergence_publish_pin.py): make the recording each country's
      hermetic pair ONLY when its hermetic verify on main's code came out <verdict> = success AND that country's verify
      diagnostics hold no served-corpus finding at all. Archives the pair's corpus for good to the permanent
      RECORDING_ARCHIVE_TAG release first -- a corpus it cannot archive is no pin -- then writes hermetic-<code>.txt
      naming the pair, LAST, then prunes all but the newest five pairs and the fills / refetch / refused lists of the
      pairs it pruned. Refused per country (exit 1, naming why): that country's pair stays as it was.
  convergence-publish.sh latest <code>
      Write prod-latest-<code>.txt naming this complete recording's pinned copy (the hermetic marker's format) WITHOUT
      making it the hermetic pair, then prune as `verified-pin` does. What `--recording prod-latest` and
      scripts/identity-repro replay.
  convergence-publish.sh green <code>
      Write and upload corpus-green-<code>.txt (the corpus this green leg replayed). BOOKKEEPING: a failed upload warns
      (::warning:: and the job summary) and exits 0 -- the reader treats an absent marker as no diff. `tree` stays fatal.
  convergence-publish.sh dead <code>
      Delete the country's assets nothing reads any more: an identity overlay (`identity-overlay-<code>-<run>`, no
      longer published) whose recording's tree is not on the release, and the takes check's results
      (`takes-<kind>-<code>-`), stored on a release of their own since (TAKES_RELEASE_TAG). Run before a leg's uploads:
      run 41351315090 found the release at GitHub's 1000-asset cap, and a release at the cap refuses every upload.

Pruning never removes a KEPT recording: the hermetic pair, prod-latest, and the identity measure's landing recordings
($KINOWO_KEPT_RECORDINGS, default "528 573"). Every write goes through scripts/ci/gh-release.sh, which retries GitHub's
transient answers. Reads FIXTURE_RELEASE_TAG from the environment. Run from the repository root.
(convergence_publish_test.py, against a fake `gh`)"""
from __future__ import annotations

import os
import re
import sys
from typing import List, Optional, Set

# (its own directory is sys.path's first, run as a script; convergence_release puts scripts/lib after it)
import convergence_publish_pin  # noqa: E402
import convergence_release  # noqa: E402
import tool_process  # noqa: E402

TOOL = "convergence-publish.sh"
NOTES = """Recorded enrichment responses and remembered answers per country.
Replaced in place by every convergence leg — one copy each, no history.
Not a version of anything; do not treat as a release."""


class Publish(convergence_release.Step):
    def tag(self) -> str:
        return self.env.get("FIXTURE_RELEASE_TAG", "")

    def ensure_release(self) -> None:
        """The country legs race to create the release on its very first run and exactly one wins; the others find it
        there, the outcome they wanted anyway."""
        if self.release_quietly("view", self.tag()) != 0:
            self.release("create", self.tag(), "--prerelease", "--title", "Convergence fixture trees (rolling)",
                         "--notes", NOTES)

    def boot_completed(self, code: str, log: str) -> bool:
        try:
            return any(line.startswith(f"[{code}] boot complete") for line in self.files.lines(log))
        except OSError:
            return False

    def tree(self, code: str, complete: str, log: str) -> int:
        """Replaces the country's asset IN PLACE: one copy per country, never a history."""
        tag = self.tag()
        archive = f"enrichment-upload/enrichment-{code}.tar.zst"
        if not self.files.is_file(archive):
            self.say(f"nothing to publish — no {archive}")
            return 0
        self.ensure_release()
        pin = self.pinned_copy(code, complete, log, archive)
        if self.release("upload", tag, archive, *pin, "--clobber") != 0:
            return 1
        self.say(f"published {archive} {' '.join(pin)} to release {tag}")
        # The gzip working tree this zstd one replaces: left beside it, readers' glob would download both.
        self.delete_assets(gzip_tree_to_retire(code, self.asset_names()))
        return 0

    def pinned_copy(self, code: str, complete: str, log: str, archive: str) -> List[str]:
        """The PINNED copy rides the same upload: `gh release upload` sends its files side by side, and a second,
        sequential upload of the same bytes was 18 s of the UK recording's critical path (run 37071880312). Made only
        for a leg whose boot completed."""
        pinned = pinned_tree_name(code, complete, self.env.get("KINOWO_CONVERGENCE_CORPUS_RUN", ""))
        if pinned is None or not self.boot_completed(code, log):
            return []
        self.files.link_file(archive, f"enrichment-upload/{pinned}")
        self.actions.export("KINOWO_PINNED_TREE", pinned)
        return [f"enrichment-upload/{pinned}"]

    def latest(self, code: str) -> int:
        """prod-latest: the marker only, LAST (a reader sees the old recording or the new one), then the pruning."""
        pinned = self.env.get("KINOWO_PINNED_TREE", "")
        if not pinned:
            self.say("the boot did not finish, or nothing was packed — prod-latest stays as it was")
            return 0
        marker = f"prod-latest-{code}.txt"
        self.write_marker(marker, f" {pinned}")
        if not self.upload_marker(marker, "the pointer stays at the previous recording; the pinned tree is published"):
            return 0
        self.say(f"marked {pinned} as {code}'s prod-latest recording")
        self.prune_pairs(code)
        return 0

    def green(self, code: str) -> int:
        """`corpus-green-<code>.txt`: the corpus this green leg replayed, for the next leg's provenance diff."""
        marker = f"corpus-green-{code}.txt"
        self.write_marker(marker, "")
        self.upload_marker(marker, "the next leg finds no last-green corpus (convergence-setup reads an absent marker as "
                                   "no diff) or diffs against an older one")
        return 0

    def write_marker(self, marker: str, suffix: str) -> None:
        """`<corpus run> <recorded at>[ <tree>]`, the format of every marker this tool writes."""
        self.files.write_text(marker, f"{self.env.get('KINOWO_CONVERGENCE_CORPUS_RUN', '')} "
                                      f"{self.env.get('KINOWO_CONVERGENCE_CORPUS_RECORDED_AT', '')}{suffix}\n")

    def upload_marker(self, marker: str, consequence: str) -> bool:
        """BOOKKEEPING, never data: a marker that fails to upload (after gh-release.sh's retries) warns and leaves the leg
        green, because the recording it describes is healthy and already published. Real data (`tree`) still fails."""
        if self.release("upload", self.tag(), marker, "--clobber") == 0:
            return True
        self.say(f"::warning::could not publish {marker} -- {consequence}")
        self.actions.summary(f"Could not publish `{marker}`: {consequence}.")
        return False

    def verified_pin(self, run: str, countries: str, verdict: str, directory: str) -> int:
        return convergence_publish_pin.Pin(self, run, verdict, directory).countries(countries)

    # ── what the writes share ─────────────────────────────────────────────────────────────────

    def release(self, *args: str) -> int:
        """scripts/ci/gh-release.sh, its messages where they came."""
        return self.runner.run(tool_process.Command([convergence_release.GH_RELEASE, *args], self.env))

    def release_quietly(self, *args: str) -> int:
        return self.runner.capture(tool_process.Command([convergence_release.GH_RELEASE, *args], self.env)).code

    def asset_names(self, quiet: bool = False) -> Optional[List[str]]:
        """The release's asset names, None when the listing failed (or hung past 120 s)."""
        return self.github.asset_names(self.tag(), 120, quiet)

    def kept_runs(self, code: str) -> Optional[List[str]]:
        """The runs pruning must keep: the hermetic pair's (and the one its last move replaced: the marker's second
        line, convergence_publish_pin.py), prod-latest's and the kept landing recordings. None when a
        marker could not be READ: a keep-list missing the hermetic pair would delete the tree every hermetic leg replays."""
        kept: List[str] = []
        with self.files.scratch("markers-") as directory:
            for marker in (f"hermetic-{code}.txt", f"prod-latest-{code}.txt"):
                try:
                    if self.github.optional("release", "download", self.tag(), "--pattern", marker, "--dir", directory,
                                            "--clobber", timeout="120"):
                        kept += [line.split(" ")[0] for line in self.files.read_text(os.path.join(directory, marker)).splitlines()]
                except convergence_release.ReadFailed:
                    return None
        return kept + self.env.get("KINOWO_KEPT_RECORDINGS", "528 573").split(" ")

    def prune_pairs(self, code: str) -> None:
        """Keep the newest FIVE pairs of either compressor (keeping two evicted a pair before an identity measure
        dispatched on it could restore it, measure 37114004953), and only their fills, refetch and refused lists."""
        protected = self.kept_runs(code)
        if protected is None:
            self.say(f"::warning::could not read {code}'s hermetic or prod-latest marker -- pruning nothing this time"
                     " (the next pin prunes)")
            return
        self.delete_assets(pair_assets_to_prune(code, self.stale_pairs(code), protected, self.asset_names()))

    def stale_pairs(self, code: str) -> List[str]:
        done = self.github.captured(["gh", "release", "view", self.tag(), "--json", "assets", "--jq",
                                     ".assets[] | [.createdAt, .name] | @tsv"])
        rows = [line.split("\t") for line in done.stdout.splitlines() if "\t" in line]
        pairs = sorted((r for r in rows if re.match(rf"^enrichment-{code}-[0-9]+\.tar\.(gz|zst)$", r[1])), reverse=True)
        return [r[1] for r in pairs[5:]]

    def delete_assets(self, assets: List[str]) -> None:
        for asset in assets:
            self.release("delete-asset", self.tag(), asset, "-y")

    def dead(self, code: str) -> int:
        names = self.asset_names(quiet=True)
        if names is not None:  # pruning is housekeeping: a listing that fails prunes nothing now, the next leg's does
            self.delete_assets(dead_assets(code, names, self.tag() == self.env.get("TAKES_RELEASE_TAG", "")))
        return 0


def pinned_tree_name(code: str, complete: str, corpus_run: str) -> Optional[str]:
    """The pinned copy's name when the leg finished (`complete` = "true") over a known corpus run, else None."""
    return f"enrichment-{code}-{corpus_run}.tar.zst" if complete == "true" and corpus_run else None


def gzip_tree_to_retire(code: str, names: Optional[List[str]]) -> List[str]:
    """The country's gzip working tree when the release (`names`, None when not listed) still holds it."""
    legacy = f"enrichment-{code}.tar.gz"
    return [legacy] if legacy in (names or []) else []


def pair_assets_to_prune(code: str, stale: List[str], protected: List[str], names: Optional[List[str]]) -> List[str]:
    """The assets a prune deletes: the stale pairs (past the newest five, as `| sort -r | tail -n +6 | cut -f2` took them)
    of runs not `protected`, then every fill, refetch and refused list of a run with no pinned tree left once those pairs
    are gone (`names`: the release's assets, None when not listed)."""
    pairs = [s for s in stale if s.split("-")[2].split(".")[0] not in protected]
    left = [n for n in names or [] if n not in pairs]
    kept = tree_runs(code, left)
    listed = rf"^(fill|refetch|refused)-{code}-[0-9]+-[0-9]+(-[0-9]+)?(-[a-z][a-z-]*)?\.(tar\.zst|tsv)$"
    return pairs + [a for a in left if re.match(listed, a) and a.split("-")[2] not in kept]


def dead_assets(code: str, names: List[str], takes_release: bool) -> List[str]:
    """The assets of `code` nothing restores: identity overlays of a run with no pinned tree and, unless this is the takes
    release itself (`takes_release`), the takes assets."""
    trees = tree_runs(code, names)
    overlays = [o for o in names if re.match(rf"^identity-overlay-{code}-[0-9]+\.tar\.(gz|zst)$", o)
                and re.findall("[0-9]+", o)[0] not in trees]
    return overlays if takes_release else overlays + [t for t in names if re.match(rf"^takes-[a-z]+-{code}[-.]", t)]


def tree_runs(code: str, names: List[str]) -> Set[str]:
    """The runs of the country's pinned trees on the release (`grep -oE '[0-9]+'` of each enrichment-<code>-<run>)."""
    return {d for n in names if re.match(rf"^enrichment-{code}-[0-9]+\.tar\.(gz|zst)$", n) for d in re.findall("[0-9]+", n)}


USAGE = {"dead": convergence_release.Usage(1, 1, "dead <code>"),
         "tree": convergence_release.Usage(3, 3, "tree <code> <complete> <log>"),
         "latest": convergence_release.Usage(1, 1, "latest <code>"),
         "green": convergence_release.Usage(1, 1, "green <code>"),
         "verified-pin": convergence_release.Usage(4, 4, "verified-pin <run> <codes> <verdict> <diagnostics dir>")}


def main(argv: List[str]) -> int:
    return convergence_release.main(Publish, TOOL, USAGE, "<tree <code> <complete> <log> | latest <code> | green <code> | verified-pin"
                                    " <run> <codes> <verdict> <dir>>", argv)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
