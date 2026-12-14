"""WHERE THE HOOK RUNS (scripts/hooks/pre-push's header; the hook's shell entry hands a push over to the PUSHING
checkout's own copy before it gets here): core.hooksPath kept relative and proved unmoved at exit, the shared root
checkout's state said, and the tree the checks judge -- in place when the checkout is the pushed commit, else a
temporary worktree of it (and the same when a live sbt shares this checkout's target/)."""
from __future__ import annotations

import os
import re
from typing import Callable, List, Optional, Tuple

from processes import machine
from pre_push_hook.plan.pre_push_repo import Repo, Say


def real(path: str) -> str:
    return os.path.realpath(path)


def hooks_path_now(repo: Repo) -> str:
    return repo.git_out("config", "--local", "--get", "core.hooksPath").strip()


def hooks_path_is_own(repo: Repo, path: str) -> bool:
    """An absolute core.hooksPath naming a worktree of THIS clone's scripts/hooks."""
    if not repo.files.is_dir(path):
        return False
    worktrees = re.findall(r"(?m)^worktree (.*)$", repo.git_out("worktree", "list", "--porcelain"))
    return any(real(path) == f"{real(w)}/scripts/hooks" for w in worktrees)


def keep_hooks_path_relative(repo: Repo, say: Say) -> str:
    """Sets an absolute own core.hooksPath back to relative; the value the hook starts with."""
    now = hooks_path_now(repo)
    if now.startswith("/") and hooks_path_is_own(repo, now):
        say.warn(f"core.hooksPath was {now}: set back to the relative scripts/hooks")
        repo.git("config", "--local", "core.hooksPath", "scripts/hooks")
    return hooks_path_now(repo)


def runnable(path: str) -> bool:
    return os.access(path, os.X_OK)


def root_check_said(repo: Repo, check: str) -> str:
    """What scripts/root-checkout-check says of this checkout (nothing when the check is not there)."""
    if not runnable(check):
        return ""
    return machine.captured(["sh", "-c", '"$0" "$1" 2>&1', check, repo.cwd], env=repo.env)[1].rstrip("\n")


def root_warning(repo: Repo, say: Say, hook: str) -> None:
    said = root_check_said(repo, f"{os.path.dirname(hook)}/../root-checkout-check")
    if said:
        say.warn(said)


def in_place(repo: Repo, head: str, changed: List[str]) -> bool:
    """The checkout IS the pushed commit: HEAD is it, and no changed path differs from it or is untracked there."""
    if repo.git_out("rev-parse", "HEAD").strip() != head:
        return False
    for path in changed:
        if repo.git("diff", "--quiet", "HEAD", "--", path)[0] != 0:
            return False
        if repo.git_out("ls-files", "--others", "--exclude-standard", "--", path).strip():
            return False
    return True


def sbt_pids() -> List[str]:
    return machine.output(["pgrep", "-f", r"sbt-launch|xsbt\.boot\.Boot"])[1].split()


def cwd_listed(pid: str) -> str:
    """lsof's `-Fn` record of the process's working directory."""
    return machine.output(["lsof", "-a", "-p", pid, "-d", "cwd", "-Fn"])[1]


def cwd_of(listed: str) -> str:
    """The working directory an lsof `-Fn` record names ("" when none)."""
    return next((line[1:] for line in listed.split("\n") if line.startswith("n")), "")


def works_in(cwd: str, here: str) -> bool:
    return bool(cwd) and real(cwd) == here


def live_sbt(repo: Repo) -> Optional[int]:
    """The first live sbt JVM whose working directory is this checkout (ONE sbt PER target/)."""
    here = real(repo.cwd)
    return next((int(pid) for pid in sbt_pids() if works_in(cwd_of(cwd_listed(pid)), here)), None)


def kept_server(pid: int) -> bool:
    """Whether the sbt JVM `pid` is a kept server (sbt --client's, --detach-stdio)."""
    return "--detach-stdio" in machine.output(["ps", "-o", "args=", "-p", str(pid)])[1]


def isolation_of(head: str, placed: bool, pid: Optional[int], kept: bool) -> Tuple[str, bool]:
    """(why the checks need a temporary checkout or "", whether sbt runs warm through the checkout's kept server):
    a checkout not at the pushed commit needs one, and so does one whose target/ a live sbt shares, unless that sbt is
    the checkout's kept server."""
    if not placed:
        return f"the working tree is not {head[:9]}", False
    if pid is None:
        return "", False
    return ("", True) if kept else (f"a live sbt (pid {pid}) shares this checkout's target/", False)


def isolation(repo: Repo, say: Say, head: str, changed: List[str], sbt_asked: bool) -> Tuple[str, bool]:
    """(why the checks need a temporary checkout or "", whether sbt runs through the checkout's kept server)."""
    placed = in_place(repo, head, changed)
    pid = live_sbt(repo) if placed and sbt_asked else None
    why, warm = isolation_of(head, placed, pid, pid is not None and kept_server(pid))
    if warm:
        say.log(f"the sbt check runs through this checkout's kept sbt server (pid {pid}), warm")
    return why, warm


def link(source: str, target: str) -> None:
    machine.output(["ln", "-s", source, target])


OWNER_FILE = "owner.pid"


def abandoned_trees(porcelain: str, alive: Callable[[str], bool]) -> List[str]:
    """The temporary checkouts (`<tmp.X>/tree`, `git worktree list --porcelain`) whose hook run is gone: one killed
    with SIGKILL runs no cleanup and leaves a detached worktree that reads as an unlanded orphan."""
    trees = [t for t in re.findall(r"(?m)^worktree (.*)$", porcelain) if t.endswith("/tree")]
    return [t for t in trees if os.path.basename(os.path.dirname(t)).startswith("tmp.")
            and not alive(os.path.dirname(t))]


def owner_pid(repo: Repo, tmp: str) -> str:
    """The pid in `tmp`'s owner file ("" when it has none)."""
    file = f"{tmp}/{OWNER_FILE}"
    return repo.files.read_text(file).strip() if repo.files.is_file(file) else ""


def owner_alive(repo: Repo, tmp: str) -> bool:
    """Whether the process named in `tmp`'s owner file lives (none named: it does not)."""
    pid = owner_pid(repo, tmp)
    return pid.isdigit() and machine.output(["kill", "-0", pid])[0] == 0


def sweep_abandoned(repo: Repo) -> None:
    """Removes the temporary checkouts earlier hook runs left behind (and their temporary directories)."""
    for tree in abandoned_trees(repo.git_out("worktree", "list", "--porcelain"), lambda tmp: owner_alive(repo, tmp)):
        repo.git("worktree", "remove", "--force", tree)
        machine.output(["rm", "-rf", os.path.dirname(tree)])
    repo.git("worktree", "prune")


def temporary_tree(repo: Repo, say: Say, tmp: str, head: str, why: str) -> Optional[str]:
    sweep_abandoned(repo)
    tree = f"{tmp}/tree"
    if repo.git("worktree", "add", "-q", "--detach", tree, head)[0] != 0:
        say.warn(f"cannot check out {head[:9]} to check it")
        return None
    if repo.files.is_dir(f"{repo.cwd}/node_modules"):
        link(f"{repo.cwd}/node_modules", f"{tree}/node_modules")
    say.log(f"{why}: checking a temporary checkout of {head[:9]}")
    return tree


def stop_kept_server(repo: Repo, tree: str) -> None:
    """The temporary checkout's kept sbt server stopped (when its sbt-warm is there)."""
    if runnable(f"{tree}/scripts/sbt-warm"):
        machine.output([f"{tree}/scripts/sbt-warm", "--stop"], cwd=tree, env=repo.env)


def remove_temporary(repo: Repo, tree: str, area_tests: bool) -> None:
    if area_tests:
        stop_kept_server(repo, tree)
    repo.git("worktree", "remove", "--force", tree)
    repo.git("worktree", "prune")


def process_table() -> List[str]:
    return machine.output(["ps", "-axo", "pid,ppid,command"])[1].split("\n")


def hooks_path_moved(at_start: str, now: str, table: List[str]) -> str:
    """What the hook says when core.hooksPath moved while it ran: the move, and the processes that may have moved it."""
    candidates = [line for line in table if re.search(r"git( |-)config|install-hooks|hooksPath", line)
                  and "grep" not in line]
    return (f"\033[31m! pre-push\033[0m core.hooksPath moved from \"{at_start}\" to \"{now}\" WHILE this hook ran — "
            "restoring it. Candidates:\n" + "".join(line + "\n" for line in candidates))


def restore_hooks_path(repo: Repo, at_start: str) -> None:
    if at_start:
        repo.git("config", "--local", "core.hooksPath", at_start)
    else:
        repo.git("config", "--local", "--unset", "core.hooksPath")


def on_exit(repo: Repo, say: Say, tree: Optional[str], area_tests: bool, at_start: str) -> None:
    """The temporary checkout removed (its kept sbt server stopped first), and core.hooksPath proved unmoved."""
    if tree:
        remove_temporary(repo, tree, area_tests)
    now = hooks_path_now(repo)
    if now != at_start:
        say.raw(hooks_path_moved(at_start, now, process_table()))
        restore_hooks_path(repo, at_start)
