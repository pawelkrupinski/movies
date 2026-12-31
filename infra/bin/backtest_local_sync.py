"""THE SYNC of infra/bin/backtest-alerts-local: ci-runner's newest generation of Prometheus blocks copied (read-only,
once each) into ~/.cache/movies-backtest-snapshot, pruned to the two newest generations, and assembled as the snapshot
directory backtest-alerts reads. The decisions are backtest_local_values.py's."""
import json
import os
import re
import shutil
import subprocess
import tempfile
from typing import Any, Dict, Iterable, List, Set, Tuple

from backtest_local_binary import SyncError
from backtest_local_values import (GENERATION, GIB, files_of, generations_in, meta_files, meta_ulids, newest_pulled,
                                   prune_plan, pull_document, read_only_mode, rsync_failure, stale_lists, ulids_in,
                                   unknown_blocks)


def rsync(*args: str, capture: bool = True) -> str:
    out = subprocess.run(["rsync"] + list(args), capture_output=capture, text=True)
    failure = rsync_failure(args, out.returncode, out.stderr)
    if failure:
        raise SyncError(failure)
    return out.stdout


def check_rsync() -> None:
    try:
        version = subprocess.run(["rsync", "--version"], capture_output=True, text=True).stdout
    except OSError:
        raise SyncError("no rsync on PATH: brew install rsync")
    if not re.match(r"rsync\s+version\s+3\.", version):
        raise SyncError("rsync on PATH is not rsync 3 (macOS's openrsync lacks --files-from/--partial): "
                        "brew install rsync, and put it first on PATH")


def listing(text: str) -> List[Tuple[str, int, str]]:
    """[(mode, size, name)] of an `rsync --list-only --no-h` listing."""
    rows = []
    for line in text.splitlines():
        fields = line.split(None, 4)
        if len(fields) == 5 and fields[1].isdigit():
            rows.append((fields[0], int(fields[1]), fields[4]))
    return rows


def remote_generations(remote: str) -> List[str]:
    """ci-runner's kept generations, oldest first."""
    names = [n for mode, _size, n in listing(rsync("--list-only", "--no-h", remote + "generations/"))
             if mode.startswith("d") and GENERATION.match(n)]
    if not names:
        raise SyncError("%sgenerations/ holds no generation: has ci-runner's nightly pull run?" % remote)
    return sorted(names)


def files_from(directory: str, lines: Iterable[str]) -> str:
    path = os.path.join(directory, ".files-%d" % os.getpid())
    with open(path, "w", encoding="utf-8") as handle:
        handle.write("".join(line + "\n" for line in lines))
    return path


class Cache:
    """~/.cache/movies-backtest-snapshot: blocks/<ulid>/ (immutable, read-only files), metas/<ulid>.json,
    generations/<stamp>/ (rules.json, buildinfo.json, pull.json), incoming/ (an interrupted copy), prometheus/."""

    def __init__(self, root: str) -> None:
        self.root = root
        self.blocks = os.path.join(root, "blocks")
        self.metas = os.path.join(root, "metas")
        self.generations = os.path.join(root, "generations")
        self.incoming = os.path.join(root, "incoming")
        for directory in (self.blocks, self.metas, self.generations, self.incoming):
            os.makedirs(directory, exist_ok=True)

    def held(self) -> Set[str]:
        return ulids_in(os.listdir(self.blocks))

    def meta(self, ulid: str) -> Dict[str, Any]:
        with open(os.path.join(self.metas, ulid + ".json"), encoding="utf-8") as handle:
            return json.load(handle)

    def newest_generation(self) -> str:
        names = os.listdir(self.generations)
        pulled = set(filter(lambda n: os.path.exists(os.path.join(self.generations, n, "pull.json")), names))
        return newest_pulled(names, pulled, self.root)

    def read(self, generation: str, name: str) -> Dict[str, Any]:
        with open(os.path.join(self.generations, generation, name), encoding="utf-8") as handle:
            return json.load(handle)


def sync_generation(cache: Cache, remote: str) -> str:
    """Every kept remote generation's three JSON files (an older one says what was loaded when the newest one's blocks end:
    Snapshot.loaded_alerts) and every block's meta.json of the newest not yet known; the newest's name."""
    generations = remote_generations(remote)
    for name in generations:
        if not has_pull(cache, name):
            fetch_generation(cache, remote, name)
    generation = generations[-1]
    pull = cache.read(generation, "pull.json")
    unknown = unknown_metas(cache, pull["blocks"])
    if unknown:
        fetch_metas(cache, remote, generation, unknown)
    return generation


def unknown_metas(cache: Cache, blocks: Iterable[str]) -> List[str]:
    """The listed blocks whose meta.json the cache does not hold yet."""
    return unknown_blocks(blocks, meta_ulids(os.listdir(cache.metas)))


def has_pull(cache: Cache, generation: str) -> bool:
    return os.path.exists(os.path.join(cache.generations, generation, "pull.json"))


def fetch_generation(cache: Cache, remote: str, generation: str) -> None:
    """The generation's rules.json, buildinfo.json and pull.json, put in place whole."""
    target = os.path.join(cache.generations, generation)
    partial = target + ".partial"
    os.makedirs(partial, exist_ok=True)
    base = remote + "generations/" + generation + "/"
    rsync("-a", "--files-from=" + files_from(partial, ["rules.json", "buildinfo.json", "pull.json"]), base, partial + "/")
    os.remove(os.path.join(partial, ".files-%d" % os.getpid()))
    shutil.rmtree(target, ignore_errors=True)
    os.replace(partial, target)


def fetch_metas(cache: Cache, remote: str, generation: str, unknown: List[str]) -> None:
    """The meta.json of each block not yet known, into metas/."""
    scratch = tempfile.mkdtemp(prefix=".metas-", dir=cache.root)
    try:
        rsync("-a", "--files-from=" + files_from(scratch, meta_files(unknown)),
              remote + "generations/" + generation + "/tsdb/", scratch + "/")
        for ulid in unknown:
            os.replace(os.path.join(scratch, ulid, "meta.json"), os.path.join(cache.metas, ulid + ".json"))
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def remote_bytes(remote: str, generation: str, ulids: List[str], incoming: str) -> int:
    """Bytes the copy of the named blocks into `incoming` would move: a dry run of that same rsync."""
    if not ulids:
        return 0
    text = rsync("-a", "-r", "--dry-run", "--stats", "--no-h", "--files-from=" + files_from(incoming, ulids),
                 remote + "generations/" + generation + "/tsdb/", incoming + "/")
    found = re.search(r"^Total transferred file size: ([\d,]+)", text, re.M)
    if not found:
        raise SyncError("rsync --stats printed no transferred size:\n" + text[-400:])
    return int(found.group(1).replace(",", ""))


def check_space(cache_root: str, need: int, keep_free: float) -> int:
    free = shutil.disk_usage(cache_root).free
    if free - need < keep_free:
        raise SyncError("not enough disk for the copy: it needs %.1f GB, %.1f GB is free at %s, and %.1f GB must stay "
                        "free (--keep-free-gb). Free some space, or narrow the run (--alert/--group, fewer --days)."
                        % (need / GIB, free / GIB, cache_root, keep_free / GIB))
    return free


def make_read_only(directory: str) -> None:
    for path in files_of(list(os.walk(directory))):
        os.chmod(path, read_only_mode(os.stat(path).st_mode))


def copy_blocks(cache: Cache, remote: str, generation: str, ulids: List[str]) -> None:
    """Copy the named blocks into blocks/, each accepted only when its meta.json is the listed one."""
    if not ulids:
        return
    rsync("-a", "-r", "--partial", "--files-from=" + files_from(cache.incoming, ulids),
          remote + "generations/" + generation + "/tsdb/", cache.incoming + "/", capture=False)
    for ulid in ulids:
        accept_block(cache, ulid)
    forget_lists(cache.incoming)


def accept_block(cache: Cache, ulid: str) -> None:
    """A copied block into blocks/, read-only, when its meta.json is the listed one."""
    staged = os.path.join(cache.incoming, ulid)
    with open(os.path.join(staged, "meta.json"), encoding="utf-8") as handle:
        if json.load(handle) != cache.meta(ulid):
            shutil.rmtree(staged, ignore_errors=True)
            raise SyncError("block %s changed between its listing and its copy: run again" % ulid)
    make_read_only(staged)
    os.replace(staged, os.path.join(cache.blocks, ulid))


def forget_lists(incoming: str) -> None:
    for name in stale_lists(os.listdir(incoming)):
        os.remove(os.path.join(incoming, name))


def prune(cache: Cache, keep: int = 2) -> None:
    """Drop what the newest `keep` generations no longer list: their blocks (compaction replaces a night's small
    blocks with one bigger one, a new ulid), metas and the generations themselves -- as ci-runner's pull keeps two,
    so a run that resolved the previous generation keeps its blocks."""
    generations = generations_in(os.listdir(cache.generations))
    plan = prune_plan(generations, {g: set(cache.read(g, "pull.json")["blocks"]) for g in generations[-keep:]}, cache.held(),
                      os.listdir(cache.metas), keep)
    remove_trees(cache.blocks, plan.blocks)
    remove_files(cache.metas, plan.metas)
    remove_trees(cache.generations, plan.generations)


def remove_trees(root: str, names: Iterable[str]) -> None:
    for name in names:
        shutil.rmtree(os.path.join(root, name))


def remove_files(root: str, names: Iterable[str]) -> None:
    for name in names:
        os.remove(os.path.join(root, name))


def assemble(cache: Cache, generation: str, ulids: List[str], into: str) -> str:
    """A snapshot directory as backtest-alerts reads one: tsdb/<ulid> links to the cached blocks, the generation's
    rules and build info, and a pull.json whose range is THESE blocks' (the replay's floor must not claim history
    the run did not copy). `into` lies in a `generations` directory, the other cached ones linked beside it."""
    link_blocks(cache, ulids, into)
    for other in generations_in(os.listdir(cache.generations)):
        if other != generation:
            os.symlink(os.path.join(cache.generations, other), os.path.join(os.path.dirname(into), other))
    copy_rules(cache, generation, into)
    write_pull(os.path.join(into, "pull.json"), pull_document(cache.read(generation, "pull.json").get("pulled_at"), generation,
                                                              ulids, [cache.meta(u) for u in ulids]))
    return into


def copy_rules(cache: Cache, generation: str, into: str) -> None:
    for name in ("rules.json", "buildinfo.json"):
        shutil.copyfile(os.path.join(cache.generations, generation, name), os.path.join(into, name))


def link_blocks(cache: Cache, ulids: List[str], into: str) -> None:
    os.makedirs(os.path.join(into, "tsdb"))
    for ulid in ulids:
        os.symlink(os.path.join(cache.blocks, ulid), os.path.join(into, "tsdb", ulid))


def write_pull(path: str, document: Dict[str, Any]) -> None:
    with open(path, "w", encoding="utf-8") as handle:
        json.dump(document, handle, indent=2)
