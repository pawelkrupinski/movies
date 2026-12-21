#!/usr/bin/env python3
"""Copy "Record scrape fixtures" recordings into the permanent archive release (.github/workflows/archive-recording.yml).

  scripts/ci/archive-recording.sh <run> [<run> ...]

Per run and country (tool_countries.CODES): enrichment-<cc>-<run>.tar.* from $FIXTURE_RELEASE_TAG (default
convergence-fixtures) and the run's scrape-fixtures-<cc> artifact's scrapes-<cc>.tar.* as scrapes-<cc>-<run>.tar.*, both
uploaded (scripts/ci/gh-release.sh, its retries) to $RECORDING_ARCHIVE_TAG (default identity-recordings). An asset the
archive holds at the source's size is skipped (a partial upload, at another size, is replaced); a country the recording
lacks is said and skipped. Exit 1 when any copy failed or a run left nothing archived, 64 for no run. Needs `gh` with
release write. The workflow runs it by the name scripts/ci/archive-recording.sh; tested by archive_recording_test.py."""
from __future__ import annotations

import fnmatch
import os
import re
import sys
from typing import Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence, Tuple, TypeVar

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
from processes import machine  # noqa: E402
from cli import tool_countries  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402


Copied = TypeVar("Copied")


class Failed(Exception):
    """A copy that failed: said, and the run goes on."""


class TreePlan(NamedTuple):
    """What to say, the tree asset to copy ("" when none) and whether the country's tree is held."""
    said: str
    tree: str
    held: bool


class CountryResult(NamedTuple):
    """One country of a recording: whether its tree is archived (or already there), and whether every copy held."""
    archived: bool
    ok: bool

    @staticmethod
    def with_corpus(tree_held: bool, corpus_held: bool) -> "CountryResult":
        """A country whose tree is present: archived when the tree held, ok when its corpus did too."""
        return CountryResult(archived=tree_held, ok=tree_held and corpus_held)


def require(held: bool, why: str) -> None:
    """Raise Failed(why) unless `held`: a copy step's outcome, turned into the run's failure."""
    if not held:
        raise Failed(why)


class Verdict(NamedTuple):
    """Whether every copy of a recording held and something was archived, and whether nothing was archived at all."""
    ok: bool
    nothing: bool


def recording_verdict(results: Sequence[CountryResult]) -> Verdict:
    nothing = not any(r.archived for r in results)
    return Verdict(all(r.ok for r in results) and not nothing, nothing)


def unreadable_release(releases: Sequence[str], sizes: Sequence[Optional[Dict[str, str]]]) -> str:
    """The first release whose assets could not be read ("" when all were)."""
    return next((release for release, listed in zip(releases, sizes) if listed is None), "")


def held_assets(listed: Optional[Dict[str, str]]) -> Dict[str, str]:
    """A release's assets as read ({} for a release that could not be)."""
    return listed or {}


def exit_code(settled: Sequence[bool]) -> int:
    """0 when every run was archived, else 1."""
    return 0 if all(settled) else 1


def tree_plan(cc: str, run: str, releases: Tuple[str, str], source_assets: Mapping[str, str],
              archived: Mapping[str, str]) -> TreePlan:
    """What to do with a run's tree, from the (source, archive) releases' assets (name -> size)."""
    source, archive = releases
    pattern = re.compile(rf"enrichment-{cc}-{run}\.tar\.(zst|gz)$")
    tree = next((n for n in source_assets if pattern.match(n)), "")
    if not tree and any(pattern.match(n) for n in archived):
        return TreePlan(f"  enrichment-{cc}-{run}: only in {archive} already", "", True)
    if not tree:
        return TreePlan(f"  {cc}: {source} holds no enrichment-{cc}-{run} -- not a recording of {cc} (or already "
                        "pruned): skipped", "", False)
    if archived.get(tree) == source_assets[tree]:
        return TreePlan(f"  {tree}: archived already", "", True)
    return TreePlan("", tree, True)


def corpus_archived(archived: Mapping[str, str], cc: str, run: str) -> bool:
    """Whether the archive holds the country's scrapes of the run."""
    return any(re.match(rf"scrapes-{cc}-{run}\.tar\.(zst|gz)$", n) for n in archived)


def scrape_archives(paths: Sequence[str], cc: str) -> List[str]:
    """The `scrapes-<cc>.tar.*` files among a downloaded artifact's paths, in path order."""
    return sorted(path for path in paths if fnmatch.fnmatchcase(os.path.basename(path), f"scrapes-{cc}.tar.*"))


class Archiver:
    def __init__(self, gh: tool_github.GitHub, runner: tool_process.Runner, env: Mapping[str, str], work: str,
                 files: Files) -> None:
        self.gh = gh
        self.files = files
        self.runner = runner
        self.env = env
        self.work = work
        self.source = env.get("FIXTURE_RELEASE_TAG") or "convergence-fixtures"
        self.archive = env.get("RECORDING_ARCHIVE_TAG") or "identity-recordings"
        self.source_assets: Dict[str, str] = {}
        self.archived: Dict[str, str] = {}

    def sizes(self, release: str) -> Optional[Dict[str, str]]:
        """name -> size of every asset of a release; None when it cannot be read."""
        listed = self.gh.read(["release", "view", release, "--json", "assets", "--jq",
                               '.assets[] | "\\(.name)\\t\\(.size)"'], timeout=120)
        if listed is None:
            return None
        return dict(line.split("\t", 1) for line in listed.split("\n") if "\t" in line)

    def upload(self, path: str, name: str) -> None:
        """Into the archive unless it holds `name` at this size already."""
        want = str(self.files.size(path))
        held = self.archived.get(name) == want
        if held:
            print(f"  {name}: archived already ({want} bytes)", flush=True)
            return
        named = os.path.join(self.work, name)
        self.files.copy_file(path, named)
        uploaded = self.runner.run(tool_process.Command(
            [os.path.join(HERE, "gh-release.sh"), "upload", self.archive, named, "--clobber"], self.env))
        self.files.remove(named, missing_ok=False)
        require(uploaded == 0, f"could not upload {name} to {self.archive}")
        print(f"  {name}: archived ({want} bytes)", flush=True)

    def tree(self, cc: str, run: str) -> bool:
        """The country's tree archived (or already there): True; the recording holds none: False."""
        plan = tree_plan(cc, run, (self.source, self.archive), self.source_assets, self.archived)
        if plan.said:
            print(plan.said, flush=True)
        if plan.tree:
            self.copy(plan.tree)
        return plan.held

    def copy(self, tree: str) -> None:
        downloads = self.files.new_directory(self.work, "download-")
        require(self.gh.succeeds(["release", "download", self.source, "--pattern", tree, "--dir", downloads,
                                  "--clobber"], timeout=1800, quiet=False),
                f"could not download {tree} from {self.source}")
        self.upload(os.path.join(downloads, tree), tree)
        self.files.remove_tree(downloads)

    def corpus(self, cc: str, run: str) -> None:
        held = corpus_archived(self.archived, cc, run)
        if held:
            print(f"  scrapes-{cc}-{run}: archived already", flush=True)
            return
        artifact = self.files.new_directory(self.work, "artifact-")
        require(self.gh.succeeds(["run", "download", run, "--name", f"scrape-fixtures-{cc}", "--dir", artifact],
                                 timeout=1800, quiet=False),
                f"recording {run} holds a {cc} tree but its scrape-fixtures-{cc} artifact could not be read")
        paths = self.files.under(artifact)
        found = scrape_archives(paths, cc)
        if not found:
            raise Failed(f"{run}'s scrape-fixtures-{cc} holds no scrapes-{cc}.tar.*")
        suffix = os.path.basename(found[0])[len(f"scrapes-{cc}."):]
        self.upload(found[0], f"scrapes-{cc}-{run}.{suffix}")
        self.files.remove_tree(artifact)

    @staticmethod
    def attempt(copy: Callable[[], Copied], when_failed: Copied) -> Tuple[Copied, bool]:
        """(what the copy answered, whether it held): a failed copy is said, never fatal, and answers `when_failed`."""
        try:
            return copy(), True
        except Failed as why:
            print(f"::error::{why}", flush=True)
            return when_failed, False

    def country(self, cc: str, run: str) -> CountryResult:
        """One country's tree, then its corpus when the recording holds the tree."""
        present, held = self.attempt(lambda: self.tree(cc, run), True)
        if not present:
            return CountryResult(archived=False, ok=held)
        corpus_held = self.attempt(lambda: self.corpus(cc, run), None)[1]
        return CountryResult.with_corpus(held, corpus_held)

    def recording(self, run: str) -> bool:
        """Whether every copy of the run held and something was archived."""
        print(f"recording {run}", flush=True)
        results = [self.country(cc, run) for cc in tool_countries.CODES]
        verdict = recording_verdict(results)
        if verdict.nothing:
            print(f"::error::recording {run}: nothing archived (no tree in {self.source} or {self.archive})", flush=True)
        return verdict.ok

    def settle(self, run: str) -> bool:
        """Whether the run id is one and its recording was archived."""
        if not re.fullmatch(r"[0-9]+", run):
            print(f"::error::not a run id: {run}", flush=True)
            return False
        return self.recording(run)

    def run(self, runs: Sequence[str]) -> int:
        source, archive = self.sizes(self.source), self.sizes(self.archive)
        unreadable = unreadable_release((self.source, self.archive), (source, archive))
        if unreadable:
            print(f"::error::could not read release {unreadable}")
            return 1
        self.source_assets, self.archived = held_assets(source), held_assets(archive)
        return exit_code([self.settle(run) for run in runs])


def main(argv: Sequence[str], env: Mapping[str, str]) -> int:
    if not argv:
        print("usage: archive-recording.sh <run> [<run> ...]", file=sys.stderr)
        return 64
    runner = tool_process.SubprocessRunner()
    files = Files.here()
    with files.scratch("archive-") as work:
        return Archiver(tool_github.GitHub(runner, env, files), runner, env, work, files).run(argv)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment())))
