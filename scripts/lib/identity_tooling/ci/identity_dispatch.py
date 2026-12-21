"""A COMMIT MEASURED ON CI, the steps the identity tools share (scripts/lib; scripts/identity-tools's identity_measure_branch,
identity_main_ci_over and identity_push_measure_branch, and the retired identity_dispatch_measure and
identity_record_dispatch, whose rules these are): the commit pushed to a fresh `measure/<user>/<short sha>[-<tag>]-<random>` branch (the pre-push hook checks
nothing on a measure/ ref, and the run deletes it as its last job), a workflow dispatched on it, its run found by the
pushed commit and recorded as this machine's (agentctl dispatch record: a branch red reaches its owner).

  MeasureCi(runner, env, git, dispatcher, files)
    .branch(commit, tag)                 the branch name
    .main_ci_over(remote, commit, prefix) a child of <commit> whose tree has <remote>/main's .github/ and scripts/ci/
                                         laid over it, for a commit whose workflows predate a dispatch input; None when
                                         git fails
    .main_ci_fetched_over(remote, commit, prefix) the same after fetching <remote>/main; raises DispatchFailed
    .push(remote, commit, branch)        None pushed, else the remote's reason; one measure/ push of this machine at a
                                         time (scripts/identity-tools's lock, which the shell tools share: kept there)
    .dispatch(workflow, branch, push, purpose, args) the run id, or raises DispatchFailed saying why"""
from __future__ import annotations

import pwd
import os
import io
import re
import sys
from functools import partial
from typing import Mapping, Optional, Sequence

from vcs import tool_dispatch
from vcs import tool_github
import tool_git
import tool_process
from processes import tool_shell
from seams.tool_files import Files
from seams.tool_clock import Clock



class DispatchFailed(Exception):
    """Why a dispatch has no run. `run_may_exist`: GitHub took the dispatch but no run was found (yet), so one may still
    start on the branch: the branch is then not the caller's to delete."""

    def __init__(self, message: str, run_may_exist: bool = False) -> None:
        super().__init__(message)
        self.run_may_exist = run_may_exist


def main_ci_steps(remote: str, commit: str) -> Sequence[Sequence[str]]:
    """The git steps that lay `remote`'s main .github/ and scripts/ci/ over `commit`'s tree in an index."""
    return (("read-tree", commit), ("rm", "-rqf", "--cached", "--ignore-unmatch", ".github", "scripts/ci"),
            ("read-tree", "--prefix=.github/", f"{remote}/main:.github"),
            ("read-tree", "--prefix=scripts/ci/", f"{remote}/main:scripts/ci"))


def main_ci_message(prefix: str, remote: str, commit: str) -> str:
    return f"{prefix}: {remote}/main's CI over {commit[:9]}"


class MeasureWiring:
    """The collaborators every tool that dispatches a measure/ run builds the same way, once: gh, the dispatcher over it,
    git in `root` and the MeasureCi over them."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], files: Files, clock: Clock, timeout: float,
                 root: str) -> None:
        self.github = tool_github.GitHub(runner, env, files, env.get("KINOWO_GH") or "gh")
        self.dispatcher = tool_dispatch.Dispatcher(self.github, tool_dispatch.Settings.of(env, timeout), clock)
        self.git = tool_git.Git(runner, env, root)
        self.ci = MeasureCi(runner, env, self.git, self.dispatcher, files)


def require_dispatched(dispatched: bool, workflow: str, branch: str) -> None:
    if not dispatched:
        raise DispatchFailed(f"could not dispatch {workflow} on {branch}")


def required_run(run: Optional[str], push: str, branch: str) -> str:
    """The run found for the push, else DispatchFailed (one may still start, so the branch is kept)."""
    if run is None:
        raise DispatchFailed(f"dispatched, but no run of {push[:9]} on {branch} was found: it may still start, so "
                             f"{branch} is kept (`agentctl cleanup` deletes finished measure/ branches; or "
                             f"git push --delete {branch})", run_may_exist=True)
    return run


def step_ok(git: tool_git.Git, step: Sequence[str]) -> bool:
    return git.ok(*step, quiet=True)


def commit_tree(git: tool_git.Git, tree: Optional[str], commit: str, message: str) -> Optional[str]:
    """The commit of `tree` over `commit` (stripped), None when there is no tree or git made none."""
    out = git.out("commit-tree", tree.strip(), "-p", commit, "-m", message, quiet=True) if tree else None
    return out.strip() if out else None


def laid_over_index(git: tool_git.Git, remote: str, commit: str, prefix: str) -> Optional[str]:
    """Main's CI tree laid over `commit` in git's index, committed; None when a step or the commit failed."""
    laid = all(map(partial(step_ok, git), main_ci_steps(remote, commit)))
    if not laid:
        return None
    return commit_tree(git, git.out("write-tree", quiet=True), commit, main_ci_message(prefix, remote, commit))


class MeasureCi:
    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], git: tool_git.Git,
                 dispatcher: tool_dispatch.Dispatcher, files: Files) -> None:
        self.runner = runner
        self.env = env
        self.git = git
        self.dispatcher = dispatcher
        self.files = files

    @staticmethod
    def branch(commit: str, tag: str = "") -> str:
        user = re.sub(r"[^A-Za-z0-9._-]", "-", pwd.getpwuid(os.getuid()).pw_name)
        return f"measure/{user}/{commit[:9]}{'-' + tag if tag else ''}-{os.urandom(3).hex()}"

    def main_ci_over(self, remote: str, commit: str, prefix: str) -> Optional[str]:
        with self.files.scratch("measure-index-") as scratch:
            index = os.path.join(scratch, "index")
            self.files.write_text(index, "")
            env = {**self.env, "GIT_INDEX_FILE": index}
            git = tool_git.Git(self.runner, env, self.git.root)
            return laid_over_index(git, remote, commit, prefix)

    def main_ci_fetched_over(self, remote: str, commit: str, prefix: str) -> str:
        """main_ci_over after fetching <remote>/main; raises DispatchFailed saying which step failed."""
        if not self.git.ok("fetch", "-q", remote, "main", timeout=120, quiet=True):
            raise DispatchFailed(f"could not fetch {remote} main")
        push = self.main_ci_over(remote, commit, prefix)
        if push is None:
            raise DispatchFailed(f"could not lay main's CI over {commit}")
        return push

    def push(self, remote: str, commit: str, branch: str) -> Optional[str]:
        done = tool_shell.identity_capture(self.runner, self.env, "identity", "push-measure-branch", [remote, commit, branch])
        return None if done.code == 0 else done.stdout.strip()

    def dispatch(self, workflow: str, branch: str, push: str, purpose: str, args: Sequence[str]) -> str:
        since = self.dispatcher.utc_stamp()
        dispatched = self.dispatcher.dispatch(workflow, branch, args)
        require_dispatched(dispatched, workflow, branch)
        found = self.dispatcher.find_run(workflow, since, f'.headSha == "{push}"', ["--branch", branch])
        run = required_run(found, push, branch)
        self.record(workflow, branch, run, purpose)
        return run

    def record(self, workflow: str, branch: str, run: str, purpose: str) -> None:
        """Best effort, said when not. (A run of 2026-10-29 went unrecorded under a 30 s bound and showed as a branch
        red of NOBODY: 90 s, and said.)"""
        agentctl = os.path.join(self.env.get("HOME", ""), "bin", "agentctl")
        if not os.access(agentctl, os.X_OK):
            return
        name = self.workflow_label(workflow)
        done = self.runner.capture(tool_process.Command(
            [agentctl, "dispatch", "record", "--branch", branch, "--run", run, "--workflow", name, "--purpose", purpose],
            self.env, timeout=90))
        self.say_unrecorded(done.code, run)

    def workflow_label(self, workflow: str) -> str:
        """The workflow's `name:`, else its file name."""
        return workflow_name(self.files, os.path.join(tool_shell.ROOT, ".github", "workflows", workflow)) or workflow

    def say_unrecorded(self, code: int, run: str) -> None:
        if code != 0:
            print(f"[{self.env.get('IDENTITY_TOOL') or 'identity'}] could not record run {run}'s owner (agentctl "
                  "dispatch record): its red, if any, reaches nobody", file=sys.stderr)


def workflow_name(files: Files, path: str) -> str:
    try:
        text = files.read_text(path)
    except OSError:
        return ""
    for line in io.StringIO(text, newline=None):
        if line.startswith("name:"):
            return line[len("name:"):].strip()
    return ""
