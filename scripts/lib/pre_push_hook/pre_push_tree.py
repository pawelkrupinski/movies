"""WHERE THE HOOK RUNS (scripts/hooks/pre-push's header; the hook's shell entry hands a push over to the PUSHING
checkout's own copy before it gets here): core.hooksPath kept relative and proved unmoved at exit, the shared root
checkout's state said, and the tree the checks judge -- in place when the checkout is the pushed commit, else a
temporary worktree of it (and the same when a live sbt shares this checkout's target/)."""
from __future__ import annotations

import os
import re
from typing import Iterable, Iterator, List, Optional, Tuple

from processes import machine
from vcs import temp_trees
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


def sbt_cwds() -> Iterator[Tuple[str, str]]:
    """Each live sbt JVM's pid and working directory, asked of lsof one at a time as the caller takes them."""
    return ((pid, cwd_of(cwd_listed(pid))) for pid in sbt_pids())


def first_working_in(here: str, jvms: Iterable[Tuple[str, str]]) -> Optional[int]:
    """The first of the JVMs (pid, working directory) that works in `here`."""
    return next((int(pid) for pid, cwd in jvms if works_in(cwd, here)), None)


def live_sbt(repo: Repo) -> Optional[int]:
    """The first live sbt JVM whose working directory is this checkout (ONE sbt PER target/)."""
    return first_working_in(real(repo.cwd), sbt_cwds())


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


def sbt_to_find(placed: bool, sbt_asked: bool) -> bool:
    """A live sbt sharing target/ is looked for only where the checks run in place and sbt is asked."""
    return placed and sbt_asked


def sbt_sharing(repo: Repo, placed: bool, sbt_asked: bool) -> Optional[int]:
    """The live sbt JVM sharing the checkout's target/, when one is looked for."""
    if sbt_to_find(placed, sbt_asked):
        return live_sbt(repo)
    return None


def kept_pid(pid: Optional[int]) -> bool:
    return pid is not None and kept_server(pid)


def isolation(repo: Repo, say: Say, head: str, changed: List[str], sbt_asked: bool) -> Tuple[str, bool]:
    """(why the checks need a temporary checkout or "", whether sbt runs through the checkout's kept server)."""
    placed = in_place(repo, head, changed)
    pid = sbt_sharing(repo, placed, sbt_asked)
    why, warm = isolation_of(head, placed, pid, kept_pid(pid))
    if warm:
        say.log(f"the sbt check runs through this checkout's kept sbt server (pid {pid}), warm")
    return why, warm


def link(source: str, target: str) -> None:
    machine.output(["ln", "-s", source, target])


OWNER_FILE = temp_trees.OWNER_FILE


def is_hook_tree(tree: str) -> bool:
    """`<tmp.X>/tree`, the checkout a hook run makes."""
    return tree.endswith("/tree") and os.path.basename(os.path.dirname(tree)).startswith("tmp.")


def owner_alive(repo: Repo, tmp: str) -> bool:
    """Whether the process named in `tmp`'s owner file lives (none named: it does not)."""
    file = f"{tmp}/{OWNER_FILE}"
    return repo.files.is_file(file) and temp_trees.pid_alive(repo.files.read_text(file))


def sweep_abandoned(repo: Repo) -> None:
    """Removes the temporary checkouts earlier hook runs left behind (SIGKILL runs no cleanup) and their directories."""
    def discard(tree: str) -> None:
        repo.git("worktree", "remove", "--force", tree)
        machine.output(["rm", "-rf", os.path.dirname(tree)])

    temp_trees.sweep(repo.git_out("worktree", "list", "--porcelain"), is_hook_tree,
                     lambda tmp: owner_alive(repo, tmp), discard, lambda: repo.git("worktree", "prune"))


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
    restore_if_moved(repo, say, at_start)


def restore_if_moved(repo: Repo, say: Say, at_start: str) -> None:
    now = hooks_path_now(repo)
    if now != at_start:
        say.raw(hooks_path_moved(at_start, now, process_table()))
        restore_hooks_path(repo, at_start)
