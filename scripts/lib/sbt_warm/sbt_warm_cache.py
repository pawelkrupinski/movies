"""scripts/sbt-warm's SEEDING and THE SHARED BUILD CACHE (its header says what each copies, from where, and when): a
checkout with no compiled output gets the newest local build of a main commit its HEAD contains, as APFS clones; a
passing call in a clean checkout of a main commit publishes its build as that commit's cache entry."""
from __future__ import annotations

import os
import subprocess
from dataclasses import dataclass
from functools import partial
from typing import Callable, Dict, List, Mapping, Optional, Sequence, Tuple

from processes import machine
from seams.tool_files import Files
from tool_git import Git

ZINC_ORPHANS = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "zinc_orphans.py")


def clone(files: Files, source: str, target: str) -> None:
    """`source` copied to `target` as APFS clones (`cp -c`), or plainly where the volume cannot clone."""
    files.make_directories(os.path.dirname(target))
    if machine.status(["cp", "-cR", source, target], out=subprocess.DEVNULL, err=subprocess.DEVNULL) != 0:
        machine.status(["cp", "-R", source, target])


def line(git: Git, *args: str) -> Optional[str]:
    """git's one-line answer, stripped; None when it failed or said nothing."""
    out = git.out(*args, quiet=True)
    return out.strip() or None if out is not None else None


def has(files: Files, directory: str, pattern: str) -> bool:
    return bool(files.matching(directory, pattern))


def directories(files: Files, paths: List[str]) -> List[str]:
    return [p for p in paths if files.is_dir(p)]


def under(files: Files, directory: str, pattern: str) -> List[str]:
    """The paths below `directory` matching the glob `pattern`, sorted."""
    return files.matching(directory, pattern)


def build_paths(files: Files, directory: str) -> List[str]:
    """The paths a seed copies, of `directory`."""
    found = directories(files, [os.path.join(directory, d) for d in ("project/target", "project/project/target")])
    return [os.path.relpath(d, directory) for d in found + directories(files, under(files, directory, "*/target/scala-*"))]


def built_zincs(files: Files, directory: str) -> int:
    """How many configurations `directory` has built (Zinc state directories)."""
    return len(directories(files, under(files, directory, "*/target/scala-*/*zinc")))


def unbuilt_of(project_built: bool, modules: Mapping[str, bool]) -> List[str]:
    """What a seed copies: project/target (and project/project/target) unless built, and each module without Zinc state
    (`modules`: each module's name, whether it has)."""
    project = [] if project_built else ["project/target", "project/project/target"]
    return project + [module for module, built in modules.items() if not built]


def copy_parts(item: str, src: str, found: List[str]) -> List[str]:
    """What of `src` seeds one item: project/target as it is, a module the target/scala-* directories found for it."""
    return [item] if item.startswith("project/") else [os.path.relpath(d, src) for d in found]


def stale_active(root: str, missing: Sequence[str]) -> List[str]:
    """The sbt server's active.json a seeded project/target must not keep."""
    return [os.path.join(root, "project/target/active.json")] if "project/target" in missing else []


def publish_disabled(env: Mapping[str, str]) -> bool:
    """Whether KINOWO_SBT_CACHE_PUBLISH=0 turns publishing off."""
    return env.get("KINOWO_SBT_CACHE_PUBLISH", "1") == "0"


def worth_publishing(zincs: int, have: int) -> bool:
    """A build is published over the cache entry when it has built more configurations than the entry holds."""
    return zincs > 0 and zincs > have


def aged_minutes(name: str) -> Optional[int]:
    """How long a cache directory may stay: a retired entry 10 minutes, an abandoned .part copy an hour, else for ever."""
    return 10 if ".retired-" in name else 60 if ".part-" in name else None


def pruned(ages: Mapping[str, float], keep: int) -> List[str]:
    """The cache directories (name -> seconds since modified) to delete: the aged retired and .part ones, and the
    entries past the newest `keep`."""
    aged = [n for n, age in ages.items() if (aged_minutes(n) or float("inf")) * 60 < age]
    entries = sorted((n for n in ages if "." not in n), key=lambda n: ages[n])
    return aged + entries[keep:]


def worktrees_of(porcelain: str) -> List[str]:
    """The worktrees `git worktree list --porcelain` names."""
    return [line[len("worktree "):] for line in porcelain.splitlines() if line.startswith("worktree ")]


@dataclass(frozen=True)
class Places:
    root: str
    refs: str
    cache: str


def wanted(name: str, cached: bool) -> bool:
    """A seed source's directory name: a cache entry's has no dot (no .part, .retired), a ref tree's is no .part."""
    return "." not in name if cached else not name.endswith(".part")


def built_at_head(head: Optional[str], zinc_times: Sequence[Optional[float]], moved_at: Optional[float]) -> Optional[str]:
    """The commit a worktree's build is of: its HEAD, when it compiled after HEAD last moved; else None, no seed source.
    A cache entry and a ref tree are builds of their commit; a worktree's is of whatever its tree held when it last
    compiled, which its HEAD does not say: the root checkout, fast-forwarded every half hour and compiled six days
    before, won every seed until its commit's cache entry came, and a lane seeded from it compiled every module cold
    (2026-12-12: 336 s for a 15-spec lint run, 30 s seeded from the cache entry of the same commit). A reflog that
    cannot be read keeps the HEAD."""
    built_at = max((t for t in zinc_times if t is not None), default=None)
    if head is None or built_at is None:
        return None
    return head if moved_at is None or built_at >= moved_at else None


def named_build(directory: str, places: Places) -> Optional[Tuple[str, int]]:
    """A ref tree's or a cache entry's commit (its directory's name), and 1 for a cache entry; None for a worktree."""
    if directory.startswith(places.refs + os.sep):
        return os.path.basename(directory), 0
    if directory.startswith(places.cache + os.sep):
        return os.path.basename(directory), 1
    return None


class Builds:
    def __init__(self, places: Places, git: Callable[[str], Git], env: Mapping[str, str],
                 say: Callable[[str], None], pid: int, files: Files,
                 monotonic: Callable[[], float] = machine.monotonic) -> None:
        self.places, self.git, self.env, self.say, self.pid, self.monotonic = places, git, env, say, pid, monotonic
        self.files = files
        self.here = git(places.root)

    def candidates(self) -> List[str]:
        found = worktrees_of(self.git(os.getcwd()).out("worktree", "list", "--porcelain", quiet=True) or "")
        return found + self.sources_in(self.places.refs, False) + self.sources_in(self.places.cache, True)

    def sources_in(self, parent: str, cached: bool) -> List[str]:
        """The seed sources directly under `parent` (none when it is not there)."""
        names = [n for n in listing(self.files, parent) if wanted(n, cached)]
        return directories(self.files, [os.path.join(parent, n) for n in names])

    def commit_of(self, directory: str) -> Tuple[Optional[str], int]:
        """The commit a build stands on, and 1 for a cache entry."""
        return named_build(directory, self.places) or (self.worktree_build(directory), 0)

    def worktree_build(self, directory: str) -> Optional[str]:
        """The commit a worktree's build is of (built_at_head): its HEAD, its newest Zinc state's time, its reflog's."""
        git = self.git(directory)
        return built_at_head(line(git, "rev-parse", "-q", "--verify", "HEAD"),
                             [self.mtime(p) for p in under(self.files, directory, "*/target/scala-*/*zinc/*")],
                             self.mtime(line(git, "rev-parse", "--path-format=absolute", "--git-path", "logs/HEAD")))

    def mtime(self, path: Optional[str]) -> Optional[float]:
        """When `path` was last modified; None when there is no such file. No path (a git that cannot name its reflog,
        which cannot name its HEAD either: no seed source whatever this says) reads the filesystem root's."""
        try:
            return self.files.mtime(path or "")
        except OSError:
            return None

    def source(self) -> Optional[str]:
        """The newest local build of a commit this checkout's HEAD contains (the nearest; a cache entry wins a tie)."""
        head = line(self.here, "rev-parse", "-q", "--verify", "HEAD") or "origin/main"
        ranked = [r for r in (self.rank(d, head) for d in self.candidates()) if r is not None]
        return max(ranked)[2] if ranked else None

    def rank(self, directory: str, head: str) -> Optional[Tuple[int, int, str]]:
        """(commits behind it, 1 for a cache entry, the directory) of a build of an ancestor of `head`; else None."""
        if self.files.physical(directory) == self.places.root or not self.built(directory):
            return None
        sha, cached = self.commit_of(directory)
        if not sha or not self.here.ok("merge-base", "--is-ancestor", sha, head, quiet=True):
            return None
        count = line(self.here, "rev-list", "--count", sha)
        return (int(count), cached, directory) if count and count.isdigit() else None

    def built(self, directory: str) -> bool:
        return all(has(self.files, directory, f"worker/target/scala-*/{name}") for name in ("test-classes", "zinc"))

    def unbuilt(self) -> List[str]:
        """project/target, and each module (a directory with src/) without Zinc state of any configuration."""
        root = self.places.root
        modules = [os.path.basename(os.path.dirname(src)) for src in under(self.files, root, "*/src")]
        return unbuilt_of(self.files.is_dir(os.path.join(root, "project/target")),
                          {m: has(self.files, root, f"{m}/target/scala-*/*zinc") for m in modules})

    def seed(self) -> None:
        missing = self.unbuilt()
        if missing:
            self.seed_missing(missing)

    def seed_source(self) -> Optional[str]:
        """The build to seed from: KINOWO_SBT_WARM_SEED, else the newest local build of main."""
        return self.env.get("KINOWO_SBT_WARM_SEED") or self.source()

    def seed_missing(self, missing: List[str]) -> None:
        src = self.seed_source()
        if src:
            self.seed_from(src, missing)
        else:
            self.say("no local build of main to seed from: the first compile is cold")

    def copy_all(self, src: str, missing: List[str]) -> None:
        for item in missing:
            self.copy(src, item)

    def clear_stale(self, paths: List[str]) -> None:
        for path in paths:
            self.files.remove(path)

    def seed_from(self, src: str, missing: List[str]) -> None:
        started, root = self.monotonic(), self.places.root
        self.say(f"seeding {' '.join(missing)} in {root} from {src}'s build")
        self.copy_all(src, missing)
        self.clear_stale(stale_active(root, missing))
        drop_zinc_orphans(root)
        self.say(f"seeded in {int(self.monotonic() - started)}s")

    def copy(self, src: str, item: str) -> None:
        """One unbuilt item seeded from `src`: project/target as it is, a module its target/scala-* directories."""
        found = under(self.files, src, f"{item}/target/scala-*")
        parts = copy_parts(item, src, found)
        for part in directories(self.files, list(map(partial(os.path.join, src), parts))):
            replace_tree(self.files, part, os.path.join(self.places.root, os.path.relpath(part, src)))

    def publishable(self, sha: str) -> bool:
        """Whether `sha` is on a remote's main, with a clean checkout (no tracked change, no untracked source)."""
        refs = (self.here.out("for-each-ref", "--format=%(refname)", "refs/remotes/*/main", quiet=True) or "").split()
        if not any(self.here.ok("merge-base", "--is-ancestor", sha, ref, quiet=True) for ref in refs):
            return False
        if not self.here.ok("diff", "--quiet", "HEAD", "--", quiet=True):
            return False
        untracked = self.here.out("ls-files", "--others", "--exclude-standard", "--", "build.sbt", ":(glob)project/*.s*",
                                  "project/build.properties", ":(glob)*/src/**", ":(glob)*/conf/**", quiet=True)
        return untracked is not None and untracked.strip() == ""

    def publish(self) -> None:
        """This checkout's build as its HEAD's cache entry (the caller holds $key.busy exclusively)."""
        head = self.publish_head()
        zincs = self.publishable_zincs(head)
        due = self.due_head(head, zincs)
        if due is not None:
            self.publish_entry(due, zincs)
            self.prune()

    def due_head(self, head: Optional[str], zincs: int) -> Optional[str]:
        """HEAD's sha when its entry is worth writing over the cached one, else None."""
        return head if self.due(head, zincs) else None

    def publish_head(self) -> Optional[str]:
        """HEAD's sha, or None when publishing is switched off (or HEAD is unknown)."""
        return None if publish_disabled(self.env) else line(self.here, "rev-parse", "-q", "--verify", "HEAD")

    def publishable_zincs(self, head: Optional[str]) -> int:
        """The Zinc states of this build when HEAD is publishable; 0 otherwise."""
        return built_zincs(self.files, self.places.root) if head and self.publishable(head) else 0

    def due(self, head: Optional[str], zincs: int) -> bool:
        """Whether HEAD's entry is worth writing over the cached one."""
        return bool(head) and worth_publishing(zincs, read_int(self.files, os.path.join(self.places.cache, head or "", ".zincs")))

    def publish_entry(self, head: str, zincs: int) -> None:
        """The build copied aside (`<entry>.part-<pid>`), the old entry retired, and the copy renamed in."""
        entry = os.path.join(self.places.cache, head)
        part = self.copied_aside(f"{entry}.part-{self.pid}", zincs)
        # its publisher's pid too: an entry retired twice in one second (a fast runner) is no rename onto the first
        retire(self.files, entry, f"{int(machine.wall())}-{self.pid}")
        if self.files.rename(part, entry):
            self.say(f"published this build of {head[:10]} ({zincs} configurations) to the shared build cache "
                     f"{self.places.cache}")
        else:
            self.files.remove_tree(part)

    def copied_aside(self, part: str, zincs: int) -> str:
        """The build's paths cloned into `part` (made afresh), with its Zinc orphans dropped and its count written."""
        self.files.make_directories(self.places.cache)
        self.files.remove_tree(part)
        for path in build_paths(self.files, self.places.root):
            clone(self.files, os.path.join(self.places.root, path), os.path.join(part, path))
        self.files.remove(os.path.join(part, "project/target/active.json"))
        drop_zinc_orphans(part, subprocess.DEVNULL)
        self.files.write_text(os.path.join(part, ".zincs"), f"{zincs}\n")
        return part

    def prune(self) -> None:
        """The newest KINOWO_SBT_CACHE_KEEP (8) entries stay; retired ones go after 10 min, abandoned copies after an hour."""
        cache = self.places.cache
        for name in pruned(ages(self.files, cache, machine.wall()), int(self.env.get("KINOWO_SBT_CACHE_KEEP", "8"))):
            self.files.remove_tree(os.path.join(cache, name))


def listing(files: Files, directory: str) -> List[str]:
    """The names in `directory`, sorted; none when it is not there."""
    try:
        return files.list(directory)
    except OSError:
        return []


def subdirectories(files: Files, directory: str) -> List[str]:
    return directories(files, [os.path.join(directory, n) for n in listing(files, directory)])


def ages(files: Files, directory: str, now: float) -> Dict[str, float]:
    """Each directory in `directory`: seconds since it was modified."""
    return {os.path.basename(path): now - files.mtime(path) for path in subdirectories(files, directory)}


def retire(files: Files, entry: str, stamp: str) -> None:
    """A cache entry moved aside as `<entry>.retired-<stamp>` (none there: nothing to do)."""
    if files.is_dir(entry):
        files.rename(entry, f"{entry}.retired-{stamp}")


def drop_zinc_orphans(build: str, out: Optional[int] = None) -> None:
    """The Zinc records of sources a build no longer has dropped (scripts/zinc_orphans.py)."""
    machine.status(["python3", ZINC_ORPHANS, build], out=out)


def replace_tree(files: Files, source: str, target: str) -> None:
    """`target` replaced by a clone of `source`."""
    files.remove_tree(target)
    clone(files, source, target)


def read_int(files: Files, path: str) -> int:
    """The whole number the file holds; 0 when it holds none or cannot be read."""
    try:
        text = files.read_text(path).strip()
    except (OSError, UnicodeDecodeError):
        return 0
    return int(text) if text.isdigit() else 0
