#!/usr/bin/env python3
"""The shared cache's identity recordings ($KINOWO_IDENTITY_CACHE/recordings, default ~/.cache/kinowo-identity) pruned to
what is still wanted, the rules in scripts/lib/identity_tooling/cache/recording_prune.py: the convergence pins and the
pins they replaced, prod-latest, the newest three complete recordings and anything used within 14 days stay; fills go
after 7 days unused or with their recording; a recording the repository cites by run id goes only once the permanent
archive release (identity-recordings, which scripts/identity-fetch-recording.sh falls back to) holds every piece it
lays out -- the pieces it lacks uploaded first from the tarballs the download kept, then verified by GitHub's own size
and sha256 of each asset.

  scripts/identity-recordings prune [--dry-run] [--budget SECONDS]

  --dry-run  the plan alone (a line a directory on stderr: action, key, size, why), nothing uploaded or removed
  --budget   stop starting uploads and removals after this many seconds (default 3600); the rest is the next pass's

Self-contained for any scheduler: no agentctl, one pass at a time (a second one says so and exits 0), and safe beside the
identity tools: a directory a download lock holds (recording-<key>-<cc>) or used within a day is skipped, and one
removed is moved aside first under all its download locks. Fail closed: a pin, a prod-latest, pin-moves.tsv, the
archive's listing or the citation search unread removes nothing (exit 1). The last line on stdout says what it freed.
Needs `gh` (release write for an upload), git, du, shasum, zstd and gzip.
Exit: 0 the pass ran (or another holds the cache), 1 inputs unread or a step failed, 2 usage."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass
from typing import Dict, FrozenSet, List, Mapping, Optional, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from processes import machine  # noqa: E402
from cli import tool_cli  # noqa: E402
import tool_process  # noqa: E402
from identity_tooling.cache import recording_prune as rp  # noqa: E402
from identity_tooling.cache.identity_recordings import LAST_USED  # noqa: E402
from seams.tool_clock import Clock, SystemClock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from seams.tool_locks import KernelLockFiles, Locks  # noqa: E402
from vcs import tool_github  # noqa: E402

RELEASE = "convergence-fixtures"
ARCHIVE = "identity-recordings"
READ_SECONDS = 120
UPLOAD_SECONDS = 1800
BUDGET_SECONDS = 3600
PRUNE_LOCK = "recordings-prune"
FIXTURES = os.path.join("pair", "test", "resources", "fixtures")


@dataclass(frozen=True)
class Options:
    dry_run: bool
    budget: int


def options(argv: Sequence[str]) -> Optional[Options]:
    """The options of `prune`, or None when asked wrongly."""
    if argv[:1] != ["prune"]:
        return None
    rest, dry_run, budget = list(argv[1:]), False, BUDGET_SECONDS
    while rest:
        flag = rest.pop(0)
        if flag == "--dry-run":
            dry_run = True
        elif flag == "--budget" and rest and rest[0].isdigit():
            budget = int(rest.pop(0))
        else:
            return None
    return Options(dry_run, budget)


def gigabytes(kilobytes: int) -> str:
    return f"{kilobytes / 1024 / 1024:.1f} GB"


def summary(dry_run: bool, steps: Sequence[rp.Step], freed: Mapping[str, int], failed: Sequence[str]) -> str:
    """The one line on stdout: what was (or would be) freed, and how many directories each way."""
    count = {action: sum(1 for s in steps if s.action == action) for action in rp.Action}
    verb = "would free" if dry_run else "freed"
    return (f"identity-recordings prune: {verb} {gigabytes(sum(freed.values()))} in {len(freed)} directories "
            f"({count[rp.Action.ARCHIVE]} archived first); kept {count[rp.Action.KEEP]}, in use {count[rp.Action.SKIP]}, "
            f"failed {len(failed)}")


def grep_argv(repo: str, runs: Sequence[str]) -> List[str]:
    """git grep for the runs as whole words outside vendor/, each match printed alone."""
    patterns = [arg for run in runs for arg in ("-e", run)]
    return ["git", "-C", repo, "grep", "-h", "-o", "-w", "-F", *patterns, "--", ".", ":!vendor"]


def plan_line(step: rp.Step, kilobytes: Optional[int]) -> str:
    size = gigabytes(kilobytes) if kilobytes is not None else "-"
    return f"{step.action.value}\t{step.key}\t{size}\t{step.why}"


class Cache:
    """The recordings directory: each entry read; one removed under all its download locks, moved aside first."""

    def __init__(self, files: Files, locks: Locks, root: str) -> None:
        self.files, self.locks, self.root = files, locks, root
        self.recordings = os.path.join(root, "recordings")

    def keys(self) -> List[str]:
        names = self.files.list(self.recordings) if self.files.is_dir(self.recordings) else []
        return [n for n in names if self.files.is_dir(os.path.join(self.recordings, n))]

    def sweep(self) -> None:
        """What a pass cut short left: directories moved aside, tarball links staged for an upload."""
        self.files.remove_tree(os.path.join(self.root, "recordings-pruning"))
        self.files.remove_tree(os.path.join(self.root, "tmp-archive"))

    def held(self) -> List[rp.Held]:
        return [self.entry(key) for key in self.keys()]

    def entry(self, key: str) -> rp.Held:
        directory = os.path.join(self.recordings, key)
        fixtures = os.path.join(directory, FIXTURES)
        trees = frozenset(cc for cc in rp.COUNTRIES if self.files.is_dir(os.path.join(fixtures, f"enrichment-{cc}")))
        corpora = frozenset(cc for cc in rp.COUNTRIES
                            if self.files.is_file(os.path.join(fixtures, "corpus", f"cinema-scrapes-{cc}.json.gz")))
        return rp.Held(key, trees, corpora, self.last_used(directory), self.busy(key), self.tarballs(key, directory))

    def present(self, paths: Sequence[str]) -> List[str]:
        return [path for path in paths if self.files.exists(path)]

    def last_used(self, directory: str) -> float:
        """The newest of its stamp, itself and its two halves' mtimes: a directory read before the stamp, or by a tool
        that does not stamp, counts from its last write."""
        marks = [directory, os.path.join(directory, LAST_USED), os.path.join(directory, "archive"), os.path.join(directory, "pair")]
        return max(self.files.mtime(path) for path in self.present(marks))

    def tarballs(self, key: str, directory: str) -> Dict[str, str]:
        archive = os.path.join(directory, "archive")
        top = self.files.list(archive) if self.files.is_dir(archive) else []
        scrapes = {cc: self.files.list(os.path.join(archive, f"scrape-{cc}")) for cc in rp.COUNTRIES
                   if f"scrape-{cc}" in top and self.files.is_dir(os.path.join(archive, f"scrape-{cc}"))}
        return {name: os.path.join(archive, path) for name, path in rp.tarballs(key.split(rp.FILLS)[0], top, scrapes).items()}

    def lock_names(self, key: str) -> List[str]:
        return [f"recording-{key}-{cc}" for cc in rp.COUNTRIES]

    def busy(self, key: str) -> bool:
        return any(self.locks.busy(name) for name in self.lock_names(key))

    def take(self, key: str) -> bool:
        """Every download lock of the directory held, or none (False) when another process holds one."""
        taken = [name for name in self.lock_names(key) if self.locks.take(name)]
        whole = len(taken) == len(rp.COUNTRIES)
        for name in [] if whole else taken:
            self.locks.give(name)
        return whole

    def remove(self, key: str) -> bool:
        """Moved aside (no reader sees half of it) and removed; False when a download holds it or it would not move."""
        if not self.take(key):
            return False
        try:
            return self.moved_out(key)
        finally:
            for name in self.lock_names(key):
                self.locks.give(name)

    def moved_out(self, key: str) -> bool:
        aside = os.path.join(self.root, "recordings-pruning", key)
        self.files.make_directories(os.path.dirname(aside))
        self.files.remove_tree(aside)  # a pass cut short before
        moved = self.files.rename(os.path.join(self.recordings, key), aside)
        self.files.remove_tree(aside)
        return moved


class Shell:
    """The commands the pass reads with: du, the archivers' tests, shasum, git grep."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], repo: str) -> None:
        self.runner, self.env, self.repo = runner, env, repo

    def captured(self, argv: Sequence[str], timeout: float) -> tool_process.Captured:
        return self.runner.capture(tool_process.Command(list(argv), self.env, timeout=timeout))

    def kilobytes(self, path: str) -> int:
        done = self.captured(["du", "-sk", path], 600)
        return int(rp.first_word(done.stdout) or 0) if done.code == 0 else 0

    def intact(self, path: str) -> bool:
        tester = ["zstd", "-t", "-q"] if path.endswith(".zst") else ["gzip", "-t"]
        return self.captured([*tester, path], 900).code == 0

    def sha256(self, path: str) -> str:
        done = self.captured(["shasum", "-a", "256", path], 900)
        return rp.first_word(done.stdout) if done.code == 0 else ""

    def cited(self, runs: Sequence[str]) -> Optional[FrozenSet[str]]:
        """The runs the repository names as a whole word outside vendor/; None when git grep failed."""
        done = self.captured(grep_argv(self.repo, runs), 300) if runs else tool_process.Captured(1, "", "")
        return rp.cited_of(runs, done.code, done.stdout)


class Releases:
    """What the releases say: the pins, prod-latest and the archive's assets; an upload."""

    def __init__(self, gh: tool_github.GitHub, files: Files) -> None:
        self.gh, self.files = gh, files

    def text(self, asset: str) -> Optional[str]:
        with self.files.scratch("recordings-prune-") as directory:
            path = os.path.join(directory, asset)
            got = self.gh.download(RELEASE, asset, path, READ_SECONDS)
            return self.files.read_text(path) if got else None

    def texts(self, prefix: str) -> Dict[str, str]:
        return {cc: self.text(f"{prefix}-{cc}.txt") or "" for cc in rp.COUNTRIES}

    def archived(self) -> Optional[List[tool_github.Asset]]:
        return self.gh.assets(ARCHIVE, READ_SECONDS)

    def upload(self, path: str) -> bool:
        return self.gh.upload(ARCHIVE, path, UPLOAD_SECONDS)


class Prune:
    def __init__(self, cache: Cache, releases: Releases, shell: Shell, clock: Clock) -> None:
        self.cache, self.releases, self.shell, self.clock = cache, releases, shell, clock

    def world(self, held: Sequence[rp.Held]) -> Optional[rp.World]:
        archived = self.releases.archived()
        cited = self.shell.cited(sorted({h.run for h in held}))
        names = None if archived is None else [a.name for a in archived]
        return rp.world_of(self.releases.texts("hermetic"), self.releases.text("pin-moves.tsv"),
                           self.releases.texts("prod-latest"), names, cited)

    def run(self, o: Options) -> int:
        if not self.cache.locks.take(PRUNE_LOCK):
            print("identity-recordings prune: another pass holds the cache; nothing done")
            return 0
        try:
            return self.pass_(o)
        finally:
            self.cache.locks.give(PRUNE_LOCK)

    def pass_(self, o: Options) -> int:
        now, deadline = self.clock.wall(), self.clock.monotonic() + o.budget
        held = self.cache.held()
        world = self.world(held)
        steps = rp.plan(held, world, now)
        sizes = self.sizes(steps)
        print("\n".join(plan_line(s, sizes.get(s.key)) for s in steps), file=sys.stderr)
        failed = [] if o.dry_run else self.applied_all(steps, deadline)
        print(summary(o.dry_run, steps, rp.freed(sizes, failed), failed))
        return rp.exit_status(world, failed)

    def sizes(self, steps: Sequence[rp.Step]) -> Dict[str, int]:
        """Each directory the plan removes, its kilobytes."""
        return {s.key: self.shell.kilobytes(os.path.join(self.cache.recordings, s.key)) for s in rp.removing(steps)}

    def applied_all(self, steps: Sequence[rp.Step], deadline: float) -> List[str]:
        """Every removing step applied, what a pass cut short left swept first: the keys that failed."""
        self.cache.sweep()
        return [s.key for s in rp.removing(steps) if not self.applied(s, deadline)]

    def applied(self, step: rp.Step, deadline: float) -> bool:
        """The step done: its uploads verified first; False when past the budget, an upload failed or a download holds it."""
        if self.clock.monotonic() > deadline:
            print(f"{step.key}: left for the next pass (budget spent)", file=sys.stderr)
            return False
        if not self.archived(step):
            return False
        removed = self.cache.remove(step.key)
        print(f"{step.key}: {'removed' if removed else 'held by a download: kept'} ({step.why})", file=sys.stderr)
        return removed

    def archived(self, step: rp.Step) -> bool:
        """Each upload intact, uploaded under its name (a link to its tarball staged beside the cache) and verified by
        the release's own size and sha256 of it."""
        expected: List[Tuple[str, int, str]] = []
        for name, path in step.uploads:
            if not self.uploaded(name, path):
                return False
            expected.append((name, self.cache.files.size(path), self.shell.sha256(path)))
        listed = self.releases.archived() if expected else []
        wrong = rp.unverified(expected, [(a.name, a.size, a.digest) for a in listed or []])
        for name in wrong:
            print(f"{step.key}: {name} not verified on {ARCHIVE}", file=sys.stderr)
        return listed is not None and not wrong

    def uploaded(self, name: str, path: str) -> bool:
        staged = os.path.join(self.cache.root, "tmp-archive", name)
        files = self.cache.files
        files.make_directories(os.path.dirname(staged))
        files.link_file(path, staged)
        try:
            whole = self.shell.intact(staged) and self.releases.upload(staged)
        finally:
            files.remove(staged)
        print(f"{name}: {'uploaded to ' + ARCHIVE if whole else 'NOT uploaded (damaged tarball or gh failed)'}", file=sys.stderr)
        return whole


def main(argv: List[str]) -> int:
    o, code = tool_cli.doc_or_exit(__doc__, options, argv)
    if o is None:
        return code or 0
    env = dict(machine.environment())
    env["GH_REPO"] = env.get("KINOWO_GH_REPO") or "pawelkrupinski/movies"
    root = env.get("KINOWO_IDENTITY_CACHE") or os.path.join(os.path.expanduser("~"), ".cache", "kinowo-identity")
    files = Files.here()
    runner = tool_process.SubprocessRunner()
    cache = Cache(files, Locks(KernelLockFiles.at(os.path.join(root, "locks"))), root)
    gh = tool_github.GitHub(runner, env, files, env.get("KINOWO_GH") or "gh")
    return Prune(cache, Releases(gh, files), Shell(runner, env, os.path.dirname(HERE)), SystemClock()).run(o)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
