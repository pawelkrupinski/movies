"""A REF'S SOURCES LAID OUT ONCE UNDER THE CACHE (scripts/lib; scripts/identity-tools's identity_tree and the layout it
calls): a compiled-once copy of the ref's sources, each named tool file (a path relative to the repository) dropped in
from this checkout -- the tool's own code, so a ref from before the tool works.

The tree is shared by every checkout, so two checkouts whose tool files differ must not drop theirs into one tree (the
compile would be a mix, and each would run the other's code): the first set of tool files to reach refs/<sha> claims it
(target/identity-tools/tools-hash); a checkout with other tool files gets refs/<sha>-t<hash of its tool files>.

  Trees(ctx, locks, seeds).tree(ref, files) -> the tree holding exactly this checkout's tool files
  (every tree laid out is used, and the cache kept to KINOWO_IDENTITY_TREE_KEEP trees: identity_tree_eviction.py)
  Trees.tree_judgements(sha, tree)          the ref's judgements in <tree> (a tree laid out before they were, too): the
                                            worker's build bundles them as a resource (build.sbt) and fails to compile
                                            without them
  tools_hash(files, repo, names)            the hash of this checkout's files (names and contents), 12 hex"""
from __future__ import annotations

import hashlib
import os
import subprocess
from typing import Callable, Dict, Protocol, Sequence

from identity_tooling.base import identity_older_refs
from processes import machine
from identity_tooling.base.identity_context import JUDGEMENTS, Context, Failed
from identity_tooling.base.identity_lock import Locks
from identity_tooling.base.identity_tree_seeds import Seeds
from identity_tooling.cache.identity_tree_eviction import LAST_USED, TreeEviction
from identity_tooling.cache.identity_trees_values import Drop, build_targets, classpath_kept, drop_of, needs_touch
from seams.tool_files import Files

MARK = ".identity-tree-whole"
TOOLS_DIR = os.path.join("target", "identity-tools")
HASH_MARK = os.path.join(TOOLS_DIR, "tools-hash")
EXCLUDED = (".", ":(exclude)test/resources", ":(exclude)ios", ":(exclude)android")


def tools_hash(files: Files, repo: str, names: Sequence[str]) -> str:
    """Each file's name and contents (nothing for a missing one), 12 hex."""
    digest = hashlib.sha1()
    for name in names:
        digest.update(f"{name}\n".encode())
        try:
            digest.update(files.read_bytes(os.path.join(repo, name)))
        except OSError:
            pass
    return digest.hexdigest()[:12]


class Commands(Protocol):
    """The processes a layout runs (tar, cp, zinc_orphans) and its own pid (the archive's temporary name)."""

    def pid(self) -> int: ...

    def status(self, argv: Sequence[str], quiet_errors: bool = False) -> int: ...


class MachineCommands:
    def pid(self) -> int:
        return machine.own_pid()

    def status(self, argv: Sequence[str], quiet_errors: bool = False) -> int:
        return machine.status(argv, err=subprocess.DEVNULL if quiet_errors else None)


class Trees:
    def __init__(self, ctx: Context, locks: Locks, seeds: Seeds, eviction: TreeEviction, commands: Commands) -> None:
        self.ctx, self.locks, self.seeds, self.eviction, self.commands = ctx, locks, seeds, eviction, commands
        self.drops: Dict[Drop, Callable[[str, str], None]] = {
            Drop.MISSING: self.say_missing, Drop.UNCHANGED: lambda _source, _target: None, Drop.COPY: self.copy_whole}

    def whole(self, directory: str) -> bool:
        return self.ctx.files.is_file(os.path.join(directory, MARK))

    def same_file(self, a: str, b: str) -> bool:
        """Whether `a` is a file with the very bytes of `b`."""
        return self.ctx.files.is_file(a) and self.ctx.files.read_bytes(a) == self.ctx.files.read_bytes(b)

    def tree(self, ref: str, files: Sequence[str]) -> str:
        sha = self.ctx.git().line("rev-parse", "--verify", f"{ref}^{{commit}}")
        if not sha:
            self.ctx.say(f"no ref {ref}")
            raise Failed(2)
        directory = os.path.join(self.ctx.cache, "refs", sha)
        self.laid_out(ref, sha, directory, f"tree-{sha}")
        # one agent a tree drops the files in: a second, comparing while the first copies, would copy over it again and
        # move the time the first's compile reads -- or read (and remove) the seed marker the first still needs
        with self.locks.held(f"tools-{sha}"):
            return self.claimed(ref, sha, directory, files)

    def laid_out(self, ref: str, sha: str, directory: str, lock: str) -> None:
        built = not self.whole(directory)
        if built:
            with self.locks.held(lock):
                self.layout(ref, sha, directory)
        self.eviction.use(os.path.basename(directory))
        if built:  # outside the layout's lock: removing the oldest trees is IO of its own
            self.eviction.evict(os.path.basename(directory))
        self.tree_judgements(sha, directory)

    def claimed(self, ref: str, sha: str, directory: str, files: Sequence[str]) -> str:
        """The tree holding exactly this checkout's tool files: <directory> when unclaimed or claimed by the same tool
        files, else the variant tree for their hash."""
        digest = tools_hash(self.ctx.files, self.ctx.repo, files)
        held = self.ctx.files.read_text_or(os.path.join(directory, HASH_MARK), "").strip()
        if held and held != digest:
            directory = f"{directory}-t{digest}"
            self.laid_out(ref, sha, directory, f"tree-{sha}-t{digest}")
        self.drop_tools(directory, files)
        self.ctx.files.make_directories(os.path.join(directory, TOOLS_DIR))
        self.ctx.files.write_text(os.path.join(directory, HASH_MARK), digest + "\n")
        return directory

    def drop_tools(self, directory: str, files: Sequence[str]) -> None:
        """Each named file dropped into the laid-out tree from this checkout, whole or not at all."""
        identity_older_refs.older_titles(self.ctx.files, directory)
        identity_older_refs.older_models(self.ctx.files, directory)
        for name in files:  # copied only when it changed: an unchanged copy keeps its time, and the ref is not compiled again
            source, target = os.path.join(self.ctx.repo, name), os.path.join(directory, name)
            self.drops[drop_of(self.ctx.files.is_file(source), self.same_file(target, source))](source, target)
        self.touch_recompiled(directory, files)

    def say_missing(self, source: str, _target: str) -> None:
        self.ctx.say(f"cp: {source}: No such file or directory")  # the shell's cp said so, and went on

    def copy_whole(self, source: str, target: str) -> None:
        self.ctx.files.replace_text(target, self.ctx.files.read_text(source))  # whole or not at all, its directories made

    def touch_recompiled(self, directory: str, files: Sequence[str]) -> None:
        """A classpath kept from a seed (layout) holds the classes of the SEED's tool files: one differing from those now
        dropped in is made newer than it, and compiles."""
        marker = os.path.join(directory, TOOLS_DIR, "seed")
        seed = self.ctx.files.read_text_or(marker, "").strip()
        if not self.ctx.files.exists(marker):
            return
        for name in files:
            target = os.path.join(directory, name)
            if needs_touch(self.ctx.files.is_file(target), self.same_file(os.path.join(seed, name), target)):
                self.ctx.files.touch(target)
        self.ctx.files.remove(marker)

    def tree_judgements(self, sha: str, directory: str) -> None:
        if self.ctx.files.is_file(os.path.join(directory, JUDGEMENTS)):
            return
        if not self.ctx.git().ok("cat-file", "-e", f"{sha}:{JUDGEMENTS}", quiet=True):
            return
        self.archive_into(directory, sha, [JUDGEMENTS], ["--"])

    def archive_into(self, directory: str, sha: str, paths: Sequence[str], first: Sequence[str] = ("--",)) -> None:
        """The paths of <sha> extracted into <directory>. Through a file, never a pipe: tar may stop reading at the
        archive's end while git archive still writes its last record's padding, and git's SIGPIPE then failed the layout
        with nothing said (Order independence #90, #97). Each side's failure is its own, and named."""
        tarball = f"{directory}.tar-{self.commands.pid()}"
        try:
            if not self.ctx.git().ok("archive", "-o", tarball, sha, *first, *paths):
                self.ctx.log(f"git archive of {sha} failed")
                raise Failed(1)
            if self.commands.status(["tar", "-x", "-C", directory, "-f", tarball]) != 0:
                self.ctx.log(f"extracting {sha} into {directory} failed")
                raise Failed(1)
        finally:
            self.ctx.files.remove(tarball)

    def layout(self, ref: str, sha: str, directory: str) -> None:
        """The ref's sources in <directory>, laid out beside it and moved in whole (the mark, written last into
        <directory>.part before the move, says whole: build.sbt was the mark until 2026-11-20, and a tree holding none
        was removed and laid out again by every call, under the steps still reading it: Order independence #90)."""
        if self.whole(directory):
            return
        self.ctx.log(f"laying out {ref} ({sha}) in {directory}")
        part = directory + ".part"
        self.ctx.files.remove_tree(part)
        self.ctx.files.remove_tree(directory)
        self.ctx.files.make_directories(part)
        self.archive_into(part, sha, EXCLUDED)
        self.tree_judgements(sha, part)
        self.seeded(part, directory, sha)
        self.ctx.files.write_text(os.path.join(part, LAST_USED), "")  # used now: no eviction before its first user claims it
        self.ctx.files.write_text(os.path.join(part, MARK), "")
        self.renamed(part, directory)

    def renamed(self, part: str, directory: str) -> None:
        if not self.ctx.files.rename(part, directory):
            raise OSError(f"cannot move {part} to {directory}")

    def seeded(self, part: str, directory: str, sha: str) -> None:
        """Seed the compile from the nearest compiled code (APFS clones, no copy): sbt recompiles only what the ref changed.
        A variant tree (other tool files) seeds from its ref's own tree first, 0 files apart: its build definition's
        classes are this ref's, where another tree's (another sbt's project/) made the old ref recompile its build
        definition -- which needs the Scala 2.12 compiler bridge's sources, and main.yml's old-ref compile runs offline
        (Main #3325)."""
        seed = self.borrowed_seed(sha, directory)
        if not seed:
            self.ctx.files.remove_tree(os.path.join(part, TOOLS_DIR))
            return
        apart = self.seeds.distance(seed, sha)
        self.ctx.log(f"seeding its compile from {seed} ({'' if apart is None else apart} source file(s) apart)")
        self.copy_builds(seed, part, self.seeds.modules_losing_sources(seed, sha))
        # Zinc never deletes a class file it did not produce: one another build wrote into the seed's classes/ (IntelliJ's
        # JPS, 2026-10-18) would shadow the real class here for good
        self.commands.status(["python3", os.path.join(self.ctx.repo, "scripts", "zinc_orphans.py"), part])
        self.ctx.files.remove_tree(os.path.join(part, TOOLS_DIR))
        self.keep_classpath(seed, part, directory, apart)

    def borrowed_seed(self, sha: str, directory: str) -> str:
        """The nearest compiled tree, held against eviction for as long as this process runs: a layout reads it for
        minutes, and another process's eviction (a tree unused for the grace, past the budget) removed one mid-copy --
        ENOENT on its classpath, "laying out the head failed" (a what-if, 2026-12-06). One already gone is passed over."""
        while True:
            seed = self.seeds.nearest(sha, directory)
            if not seed or self.eviction.borrow(seed):
                return seed

    def copy_builds(self, seed: str, part: str, unlent: Sequence[str] = ()) -> None:
        """Every module the ref has (each */src), as sbt-warm's seed reads them: a fixed list missed the scrapers and geodata.
        A module in <unlent> (it lost sources since the seed: Seeds.modules_losing_sources) compiles from nothing."""
        for target in build_targets(self.sources(part)):
            if target.split("/")[0] not in unlent and self.ctx.files.is_dir(os.path.join(seed, target)):
                self.ctx.files.make_directories(os.path.join(part, os.path.dirname(target)))
                clone = ["cp", "-cR", os.path.join(seed, target), os.path.join(part, target)]
                if self.commands.status(clone, quiet_errors=True) != 0:
                    self.commands.status(["cp", "-R", *clone[2:]])

    def sources(self, part: str) -> Sequence[str]:
        return [os.path.join(part, name, "src") for name in self.ctx.files.list(part)
                if self.ctx.files.is_dir(os.path.join(part, name, "src"))]

    def keep_classpath(self, seed: str, part: str, directory: str, apart: object) -> None:
        """The very sources of a compiled ref (a commit changing no source: a judgement, a doc): its classes ARE this
        ref's, so its classpath is kept, pointed here -- no sbt start to find nothing to compile (~15 s). The tool files
        dropped in afterwards (tree) are newer than it when they differ, and recompile as ever."""
        text = self.ctx.files.read_text_or(os.path.join(seed, TOOLS_DIR, "classpath"), "")
        if not classpath_kept(apart, seed == self.ctx.repo, text):
            return
        self.ctx.files.make_directories(os.path.join(part, TOOLS_DIR))
        self.ctx.files.write_text(os.path.join(part, TOOLS_DIR, "classpath"), text.replace(f"{seed}/", f"{directory}/"))
        self.ctx.files.write_text(os.path.join(part, TOOLS_DIR, "seed"), seed + "\n")
