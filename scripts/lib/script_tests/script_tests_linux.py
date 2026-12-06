"""--linux (scripts/run-script-tests): the selected tests in a container like CI's ubuntu runner. The image is the
runner's recipe (scripts/run-script-tests' LINUX_IMAGE_RECIPE, from mirror.gcr.io, Docker Hub when the mirror lost a
blob), built once and kept, tagged by the recipe's hash. The checkout is mounted READ-ONLY at its own path -- not the
checkout itself but its copy in one of a few fixed slots (Rancher's VM keeps a host descriptor for every file a
container saw: 25 worktrees mounted in a day filled the Mac's file table on 2026-11-20), held by an flock for the run's
life. Its git metadata (config, HEAD, refs, the worktree's own dir) is a snapshot unpacked into a tmpfs at the git dir's
own path, only the objects (and those it borrows, objects/info/alternates) mounted live: a host git rewriting the
shared .git/config read as missing in there for most of the next second. The tests run as this user, not root, and the
user has a passwd entry in there as on CI's runner (`pwd.getpwuid`, `getpass.getuser` raise for a uid the image lacks)."""
from __future__ import annotations

import fcntl
import getpass
import os
import shutil
import subprocess
import sys
from dataclasses import dataclass
from typing import IO, Callable, List, Optional, Sequence, Tuple

from processes import machine
from processes import tool_python
from script_tests import tree_slots

GIT_ENTRIES = ("config", "config.worktree", "HEAD", "ORIG_HEAD", "FETCH_HEAD", "commondir", "gitdir", "index",
               "packed-refs", "refs", "shallow", "info")
# bash stays the container's PID 1 (no exec): the orphans the tests leave are reparented to it, and bash reaps them -- a
# Python runner as PID 1 reaps none, and a zombie answers `kill -0` (cli_harness_test, bounded-step-test: "still running")
# (and not as its last command either, which bash would exec)
CONTAINER_SHELL = '[ -z "$0" ] || tar -xf - -C "$0" || exit 2; "$@" < /dev/null; status=$?; exit "$status"'
MIRROR_LOST = ("could not fetch content descriptor", "unknown blob")
Say = Callable[[str], None]


@dataclass(frozen=True)
class Container:
    """What the container run needs: the checkout, the image's recipe, where failing logs land, the runner's argv."""
    root: str
    recipe: str
    log_dir: str
    inner: Sequence[str]
    home: str
    sync: str  # linux-tree-sync.py
    scratch: str  # the run's own directory: the build's log
    slots: int = 4
    wait: int = 1800
    tree_base: str = ""  # where the slots live (tree_slots.chosen_base)
    retired: Sequence[str] = ()  # bases no longer used, their idle slots removed too
    now: float = 0.0  # the run's one reading of the wall clock


def runnable(path: str) -> bool:
    return os.access(path, os.X_OK)


def docker_binary(home: str) -> Optional[str]:
    """docker on the PATH, else Rancher Desktop's; None when neither is there."""
    return next(filter(runnable, [shutil.which("docker") or "", os.path.join(home, ".rd/bin/docker")]), None)


def read_or_empty(path: str) -> str:
    try:
        with open(path) as f:
            return f.read()
    except OSError:
        return ""


def alternate_targets(alternates: str, objects: str) -> List[str]:
    """The object directories an objects/info/alternates file names (a relative one is relative to `objects`)."""
    lines = [line for line in alternates.splitlines() if line and not line.startswith("#")]
    return [line if line.startswith("/") else os.path.join(objects, line) for line in lines]


def alternate_object_dirs(objects: str, depth: int = 0) -> List[str]:
    """Every object directory `objects` borrows from, transitively (git follows five levels), absolute and resolved."""
    if depth >= 5:
        return []
    named = alternate_targets(read_or_empty(os.path.join(objects, "info/alternates")), objects)
    found = [os.path.realpath(target) for target in filter(os.path.isdir, named)]
    return [d for resolved in found for d in (resolved, *alternate_object_dirs(resolved, depth + 1))]


def metadata_entries(common: str, git_dir: str) -> List[str]:
    """The git metadata a checkout reads, all but the objects, relative to the common dir."""
    prefixes = [""] + ([] if git_dir == common else [os.path.relpath(git_dir, common) + "/"])
    return [p + e for p in prefixes for e in GIT_ENTRIES if os.path.lexists(os.path.join(common, p + e))]


def image_name(recipe: str) -> str:
    code, out = machine.output(["git", "hash-object", "--stdin"], text_in=recipe)
    return "kinowo-script-tests:" + (out.strip()[:12] if code == 0 else "unknown")


def mirror_lost(err: str) -> bool:
    """Whether a build failed on mirror.gcr.io answering "not found" for a blob it served before."""
    return any(m in err for m in MIRROR_LOST)


def from_hub(recipe: str) -> str:
    """The recipe's base image from Docker Hub instead of mirror.gcr.io."""
    return recipe.replace("FROM mirror.gcr.io/library/", "FROM docker.io/library/", 1)


def image_present(docker: str, image: str) -> bool:
    return machine.status([docker, "image", "inspect", image], out=subprocess.DEVNULL, err=subprocess.DEVNULL) == 0


def build(c: Container, docker: str, image: str, say: Say) -> bool:
    """The image built (once): from Docker Hub when the mirror answered "not found" for a blob it served before."""
    if image_present(docker, image):
        return True
    say(f"run-script-tests: building {image} (once)")
    code, err = build_once(c, docker, image, c.recipe)
    if code != 0:
        sys.stderr.write(err)
        code = rebuilt_from_hub(c, docker, image, say) if mirror_lost(err) else code
    if code != 0:
        say(f"run-script-tests: could not build {image}")
    return code == 0


def rebuilt_from_hub(c: Container, docker: str, image: str, say: Say) -> int:
    say(f"run-script-tests: mirror.gcr.io could not fetch a blob: building {image} from Docker Hub")
    return build_once(c, docker, image, from_hub(c.recipe))[0]


def build_once(c: Container, docker: str, image: str, recipe: str) -> Tuple[int, str]:
    """(status, stderr) of one bounded `docker build` of the recipe."""
    log = os.path.join(c.scratch, "build.log")
    with open(log, "w") as err:
        argv = tool_python.isolated(bounded_tool(), "900", docker, "build", "-q", "-t", image, "-",
                                    python=sys.executable)
        code = machine.run(argv,
                           machine.Ran(out=subprocess.DEVNULL, err=err), recipe + "\n")[0]
    with open(log) as f:
        return code, f.read()


def bounded_tool() -> str:
    return os.path.join(os.path.dirname(os.path.dirname(os.path.realpath(__file__))), "processes", "tool_bounded.py")


class Slot:
    """THE TREE SLOT: the first of $RUN_SCRIPT_TESTS_LINUX_SLOTS (4) copies under the tree base (tree_slots: the cache volume, else ~/.cache/movies-linux-tree) no other
    run holds (its flock), synced to the checkout; all held, waited for (said each half minute) up to
    $RUN_SCRIPT_TESTS_LINUX_WAIT seconds (1800). The lock is let go when the run ends, however it ends."""

    def __init__(self, c: Container, say: Say, sleep: Callable[[float], None]) -> None:
        self.c, self.say, self.sleep = c, say, sleep
        self.held: Optional[IO[str]] = None
        self.tree = ""

    def take(self) -> Optional[str]:
        base = self.c.tree_base
        slots, wait = self.c.slots, self.c.wait
        os.makedirs(base, exist_ok=True)
        deadline, said = machine.monotonic() + wait, 0
        while True:
            tree = self.first_free(base, slots)
            if tree is not None:
                self.evict_idle(tree)
                return tree or None
            if machine.monotonic() >= deadline:
                self.say(f"run-script-tests: every Linux tree slot is busy ({slots} under {base}, "
                         "RUN_SCRIPT_TESTS_LINUX_SLOTS) -- another run holds each")
                return None
            if said % 15 == 0:
                self.say(f"run-script-tests: all {slots} Linux tree slots busy, waiting")
            said += 1
            self.sleep(2)

    def evict_idle(self, own: str) -> None:
        """Every other slot tree (of the base and the retired ones) idle for two days removed, each under its own lock."""
        lockfiles = [os.path.join(b, f"slot-{n}.lock") for b in (self.c.tree_base, *self.c.retired)
                     for n in range(self.c.slots)]
        used = {p[:-len(".lock")]: os.stat(p).st_mtime for p in lockfiles if os.path.exists(p)}
        for tree in tree_slots.idle_slots({p: t for p, t in used.items() if p != own and os.path.isdir(p)}, self.c.now):
            lock = locked(tree + ".lock")
            if lock is not None:
                shutil.rmtree(tree, ignore_errors=True)
                self.say(f"run-script-tests: removed the idle Linux tree {tree}")
                lock.close()

    def first_free(self, base: str, slots: int) -> Optional[str]:
        return next((t for t in (self.try_slot(base, n) for n in range(slots)) if t is not None), None)

    def try_slot(self, base: str, n: int) -> Optional[str]:
        """The slot's tree once it is held and synced ("" when the sync failed), None when another run holds it."""
        lock = locked(os.path.join(base, f"slot-{n}.lock"))
        if lock is None:
            return None
        self.held = lock
        os.utime(lock.name)  # the slot's last use, read by evict_idle
        tree = self.tree = os.path.join(base, f"slot-{n}")
        return tree if self.synced(tree) else ""

    def synced(self, tree: str) -> bool:
        """The slot's tree synced to the checkout (linux-tree-sync.py)."""
        return machine.status([sys.executable, self.c.sync, self.c.root, tree], out=sys.stderr) == 0


def locked(path: str) -> Optional[IO[str]]:
    """The lock file `path`, held exclusively; None when another holds it."""
    lock = open(path, "a")
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        lock.close()
        return None
    return lock


def answer(ran: Tuple[int, str]) -> str:
    """A command's stripped output; "" when it failed."""
    return ran[1].strip() if ran[0] == 0 else ""


def git_dirs(root: str) -> Tuple[str, str]:
    """The checkout's common git directory and its own (absolute; "" when git cannot say)."""
    return (answer(machine.output(["git", "rev-parse", "--path-format=absolute", "--git-common-dir"], cwd=root)),
            answer(machine.output(["git", "rev-parse", "--path-format=absolute", "--git-dir"], cwd=root)))


def passwd_mount(c: Container) -> List[str]:
    """/etc/passwd with this user in it, as on CI's runner: the image knows root only, and a uid it lacks makes
    pwd.getpwuid raise (identity_dispatch's branch name, no_network_test)."""
    path = os.path.join(c.tree_base, f"passwd-{os.getuid()}")
    os.makedirs(os.path.dirname(path), exist_ok=True)
    user = getpass.getuser()
    with open(path, "w") as f:
        f.write(f"root:x:0:0:root:/root:/bin/bash\n{user}:x:{os.getuid()}:{os.getgid()}::/tmp:/bin/bash\n")
    return ["-v", f"{path}:/etc/passwd:ro"]


def git_mounts(common: str, alternates: Sequence[str]) -> List[str]:
    """The git metadata's tmpfs at the common dir's own path, and its objects (and those they borrow) read-only."""
    if not common:
        return []
    out = ["--mount", f"type=tmpfs,destination={common},tmpfs-mode=1777", "-v", f"{common}/objects:{common}/objects:ro"]
    return out + [w for alternate in alternates for w in ("-v", f"{alternate}:{alternate}:ro")]


def mounts(c: Container, tree: str, common: str) -> List[str]:
    alternates = alternate_object_dirs(os.path.join(common, "objects")) if common else []
    out = ["-v", f"{tree}:{c.root}:ro", *passwd_mount(c), *git_mounts(common, alternates)]
    os.makedirs(c.log_dir, exist_ok=True)
    return out + ["-v", f"{c.log_dir}:{c.log_dir}"]


def docker_answers(docker: str) -> bool:
    """Whether Docker answers `docker info` within 20 s."""
    info = tool_python.isolated(bounded_tool(), "20", docker, "info", python=sys.executable)
    return machine.status(info, out=subprocess.DEVNULL, err=subprocess.DEVNULL) == 0


def ready(c: Container, say: Say, sleep: Callable[[float], None]) -> Optional[Tuple[str, str, Slot]]:
    """(docker, image, the slot holding the tree) once Docker answers, the image is built and a slot is held."""
    docker = docker_binary(c.home)
    if docker is None or not docker_answers(docker):
        say("run-script-tests: --linux needs a running Docker (docker info failed) -- start Docker / Rancher Desktop")
        return None
    image = image_name(c.recipe)
    if not build(c, docker, image, say):
        return None
    slot = Slot(c, say, sleep)
    return (docker, image, slot) if slot.take() is not None else None


def metadata_tar(common: str, own: str) -> List[str]:
    """What streams the git metadata into the container's tmpfs (nothing without a git dir)."""
    return ["tar", "-C", common, "--no-xattrs", "-cf", "-", *metadata_entries(common, own)] if common else ["true"]


def run(c: Container, tests: Sequence[str], say: Say, sleep: Callable[[float], None]) -> int:
    """The tests in the container: its status, or 2 when no Docker, image or slot."""
    got = ready(c, say, sleep)
    if got is None:
        return 2
    docker, image, slot = got
    common, own = git_dirs(c.root)
    say(f"run-script-tests: {len(tests)} test(s) on Linux ({image})")
    argv = [docker, "run", "--rm", "-i", "--user", f"{os.getuid()}:{os.getgid()}", "-e", "HOME=/tmp", "-e",
            "TERM=dumb", "-e", f"RUN_SCRIPT_TESTS_LOG_DIR={c.log_dir}", *mounts(c, slot.tree, common), "-w", c.root,
            image, "bash", "-c", CONTAINER_SHELL, common, *c.inner,
            *tests]
    tar = metadata_tar(common, own)
    env = {**machine.environment(), "COPYFILE_DISABLE": "1"}
    return machine.piped(tar, argv, machine.Ran(env=env))
