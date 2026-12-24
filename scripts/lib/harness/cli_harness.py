"""THE BLACK-BOX TEST HARNESS for the repository's command-line tools, in Python: a tool is driven through its command
line in a subprocess -- arguments, environment, stdin, a scratch working tree -- with FAKE binaries (gh, git, sbt,
curl...) first on its PATH, and the test asserts on its stdout, stderr, exit status, the files it wrote and the calls
the fakes logged. Nothing about the tool's language is assumed: ONE test file runs unchanged against a shell tool and
against its Python rewrite at the same command line, which is the shell-to-Python migration's equivalence proof
(/Users/pawel/Documents/shell-to-python-migration.md, section 5). The shell counterpart is scripts/shell-spec.sh.

    class MyToolTest(cli_harness.ToolCase):
        TOOL = cli_harness.tool_path("scripts/ci/my_tool.py", "scripts/ci/my-tool.sh")

        def test_it_says_hello(self):
            self.fakes.script("gh", 'echo "$*" >&2; echo answered')     # a shell body, its argv as "$@"
            self.fakes.program("sbt", "out(' '.join(argv))\\nexit(3)")  # a Python body
            done = self.run_tool("hello", env={"GH_TOKEN": "x"})
            self.assertEqual(0, done.code, done.output)
            self.assertEqual([["api", "user"]], self.fakes.calls("gh"))

What it isolates, as shell-spec.sh and scratch-git.sh do for the shell tests: no GIT_* variable and no user or system
git config reach the tool (a fixed identity is supplied, unsigned commits), the governor and the JVM gate are off, no
GITHUB_* variable of a CI step running the test leaks into the tool, and every path the tool and its fakes write lies
under the case's own scratch directory, removed at its end. A run is bounded (`hang_bound()`, the tool's whole process
group ended past it, exit 124): a tool that hangs fails its case instead of wedging the run."""
from __future__ import annotations

import fnmatch
import json
import os
import shlex
import signal
import subprocess
import sys
import time
import unittest
from dataclasses import dataclass
from typing import Any, Callable, Dict, List, Mapping, Optional, Sequence, Tuple

from harness import sandbox_closure
from processes import tool_python
from seams import tool_files
from seams.tool_files import Files

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.realpath(__file__)))))


def local() -> Files:
    """The real disk, every path absolute: this harness drives real processes, so its own files are real ones."""
    return Files(tool_files.LocalDisk(), os.sep)


def hang_bound() -> float:
    """What a failing case waits (SPEC_HANG_BOUND), read when a case runs, never at import."""
    return float(os.environ.get("SPEC_HANG_BOUND", "600"))


def wait_bound() -> float:
    """What `wait_until` waits (SPEC_WAIT_BOUND), read when it is asked."""
    return float(os.environ.get("SPEC_WAIT_BOUND", "120"))


# What a test's tool never inherits from the run around it (run-script-tests drops the same for its tests)
DROPPED_PREFIXES = ("GIT_", "GITHUB_", "RUNNER_", "KINOWO_GOV_", "PREPUSH_", "AGENTCTL_")
ISOLATED = {
    "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_COUNT": "8",
    "GIT_CONFIG_KEY_0": "user.name", "GIT_CONFIG_VALUE_0": "Spec",
    "GIT_CONFIG_KEY_1": "user.email", "GIT_CONFIG_VALUE_1": "spec@example.test",
    "GIT_CONFIG_KEY_2": "commit.gpgsign", "GIT_CONFIG_VALUE_2": "false",
    "GIT_CONFIG_KEY_3": "tag.gpgsign", "GIT_CONFIG_VALUE_3": "false",
    "GIT_CONFIG_KEY_4": "init.defaultBranch", "GIT_CONFIG_VALUE_4": "main",
    "GIT_CONFIG_KEY_5": "safe.directory", "GIT_CONFIG_VALUE_5": "*",
    # no detached `git maintenance run --auto` after a commit: it takes objects/maintenance.lock after the case ended
    "GIT_CONFIG_KEY_6": "maintenance.auto", "GIT_CONFIG_VALUE_6": "false",
    "GIT_CONFIG_KEY_7": "gc.auto", "GIT_CONFIG_VALUE_7": "0",
    # the JVM gate and the governor are the real Mac's: off in every case (shell-spec.sh)
    "KINOWO_MEMORY_GATE": "0", "KINOWO_JVM_SLOTS": "0", "KINOWO_JVM_CPUS": "0", "KINOWO_GOVERNOR": "0",
    "GH_DOWNLOAD_PUBLIC": "0", "KINOWO_JVM_GATE_FOLLOW_MAIN": "0", "PYTHONDONTWRITEBYTECODE": "1",
}


def tool_path(python: str, shell: Optional[str] = None) -> str:
    """The tool under test, absolute: its Python version once it exists, else its shell one -- so a test written
    before the migration runs unchanged after it. CLI_TOOL_UNDER_TEST names another copy outright (a frozen shell
    copy, a workflow's inline block written out as a script, a mutant)."""
    if os.environ.get("CLI_TOOL_UNDER_TEST"):
        return os.path.abspath(os.environ["CLI_TOOL_UNDER_TEST"])
    for candidate in (python, shell):
        if candidate and local().exists(os.path.join(ROOT, candidate)):
            return os.path.join(ROOT, candidate)
    return os.path.join(ROOT, python)


def isolated_env(base: Mapping[str, str], extra: Optional[Mapping[str, Optional[str]]] = None) -> Dict[str, str]:
    """`base` without what a case must not inherit, plus the isolation above, plus `extra` (a None value unsets)."""
    env = {k: v for k, v in base.items() if not k.startswith(DROPPED_PREFIXES)}
    env.update(ISOLATED)
    for key, value in (extra or {}).items():
        if value is None:
            env.pop(key, None)
        else:
            env[key] = value
    return env


@dataclass(frozen=True)
class Done:
    code: int
    stdout: str
    stderr: str

    @property
    def output(self) -> str:
        """stdout then stderr: what a failing assertion shows."""
        return self.stdout + self.stderr


PRELUDE = """#!{python} -B
import json, os, sys
argv = sys.argv[1:]
env = os.environ
with open({calls!r}, "a") as _log:
    _log.write(json.dumps({{"name": {name!r}, "argv": argv, "cwd": os.getcwd()}}) + "\\n")
def out(text, end="\\n"):
    sys.stdout.write(text + end)
def err(text, end="\\n"):
    sys.stderr.write(text + end)
"""
SHELL_PRELUDE = """#!{shell}
printf '%s\\n' "$(python3 -c 'import json, os, sys; print(json.dumps({{"name": sys.argv[1], "argv": sys.argv[2:], "cwd": os.getcwd()}}))' {name} "$@")" >> {calls}
"""


class Fakes:
    """Fake binaries in a directory put first on the tool's PATH, each logging its call (argv, cwd) to one file."""

    def __init__(self, directory: str) -> None:
        self.bin = os.path.join(directory, "bin")
        self.log = os.path.join(directory, "calls.jsonl")
        self.files = local()
        self.files.make_directories(self.bin)
        self.files.append_text(self.log, "")

    def _write(self, name: str, text: str) -> str:
        path = os.path.join(self.bin, name)
        self.files.replace_text(path, text, 0o755)
        return path

    def program(self, name: str, body: str) -> str:
        """A fake whose behaviour is Python: `argv`, `env`, `out(text)`, `err(text)` and `exit(code)` in scope."""
        return self._write(name, PRELUDE.format(python=sys.executable, calls=self.log, name=name) + body + "\n")

    def script(self, name: str, body: str, shell: str = "/bin/sh") -> str:
        """A fake whose behaviour is a shell body (POSIX sh, or `shell`: "/usr/bin/env bash"), its arguments as "$@"."""
        prelude = SHELL_PRELUDE.format(shell=shell, name=shlex.quote(name), calls=shlex.quote(self.log))
        return self._write(name, prelude + body + "\n")

    def calls(self, name: Optional[str] = None) -> List[List[str]]:
        """The argv of each call (of `name`'s, or every fake's), in call order."""
        entries = [json.loads(line) for line in self.files.lines(self.log) if line.strip()]
        return [e["argv"] for e in entries if name is None or e["name"] == name]

    def clear(self) -> None:
        self.files.write_text(self.log, "")


def run_bounded(argv: Sequence[str], *, env: Mapping[str, str], cwd: str, stdin: Optional[str],
                bound: Optional[float] = None) -> Done:
    """`argv` in a process group of its own; past `bound` seconds the whole group is ended, exit 124 (`bounded`)."""
    limit = hang_bound() if bound is None else bound
    proc = subprocess.Popen(list(argv), env=dict(env), cwd=cwd, text=True, start_new_session=True,
                            stdin=subprocess.PIPE if stdin is not None else subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    try:
        out, err = proc.communicate(stdin, timeout=limit)
        return Done(proc.returncode, out, err)
    except subprocess.TimeoutExpired:
        kill_group(proc)
        out, err = proc.communicate()
        return Done(124, out, err + f"\n(cli_harness: ended past its {limit:g} s bound)\n")


def still_running(pid_file: str, grace: float = 10.0) -> int:
    """How many of the pids `pid_file` lists are alive after up to `grace` seconds each; each is then killed, so a
    failing case strands nothing (shell-spec.sh's spec_still_running)."""
    disk = local()
    if not disk.exists(pid_file):
        return 0
    left = 0
    pids = [int(line) for line in disk.lines(pid_file) if line.strip()]
    for pid in pids:
        if wait_until(lambda: not alive(pid), grace):
            continue
        left += 1
        try:
            os.kill(pid, signal.SIGKILL)
        except OSError:
            pass
    return left


def alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except OSError:
        return False
    return True


def kill_group(proc: "subprocess.Popen[Any]") -> None:
    """KILL the process group `proc` leads (started with start_new_session): one already gone is done -- ESRCH, or
    macOS's EPERM for a group of only zombies, which a leader exiting just before the kill leaves under load."""
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except OSError:
        pass


def wait_until(condition: Callable[[], bool], bound: Optional[float] = None) -> bool:
    """Whether `condition` came to hold within `bound` seconds, polled with a growing pause (never a guessed sleep)."""
    deadline, pause = time.monotonic() + (wait_bound() if bound is None else bound), 0.01
    while not condition():
        if time.monotonic() > deadline:
            return False
        time.sleep(pause)
        pause = min(pause * 2, 0.5)
    return True


# A metered ticket's busy tree, sized so that its reading tells measured CPU from a width however loaded the runner:
# three children, ONE AFTER ANOTHER, each burn BUSY_CPU_SECONDS / 3 of CPU, then the tree idles IDLE_SECONDS. A chain of
# single-threaded children cannot use more CPU than the wall it takes, so the CPU the meter must report is at least
# BUSY_CPU_SECONDS (CPU time does not stretch under load) and at most the ticket's wall minus IDLE_SECONDS -- a margin
# no load or startup cost can eat -- while a width-1 reading IS the wall. (Three children side by side made the wall
# only BUSY_CPU_SECONDS / 3 + IDLE_SECONDS, a hair over the CPU, and startup CPU under load reached it; a cpu / wall
# ratio stretches too: 0.2 on a starved macOS runner, Tool self-tests #634.)
BUSY_CPU_SECONDS = 3
IDLE_SECONDS = 3.0


def burn_then_idle() -> None:
    burn = f"import time; t = time.process_time()\nwhile time.process_time() - t < {BUSY_CPU_SECONDS / 3}: pass"
    for _ in range(3):
        subprocess.run([sys.executable, "-c", burn], check=True)
    time.sleep(IDLE_SECONDS)


def usage_seconds(usage: Sequence[str]) -> Tuple[int, int]:
    """A `gov usage` call's (--cpu, --wall) seconds."""
    return int(usage[usage.index("--cpu") + 1]), int(usage[usage.index("--wall") + 1])


def scratch_git(repo: str, *args: str, extra: Optional[Mapping[str, Optional[str]]] = None) -> str:
    """git in a scratch repository, isolated as a tool's is (scratch-git.sh's scratch_git), its stdout stripped: for
    what a case class shares (a repository made once in setUpClass) as for ToolCase.git. `extra` goes over the
    isolation (a fixed GIT_COMMITTER_DATE)."""
    if (os.path.realpath(repo) + os.sep).startswith(ROOT + os.sep):
        raise AssertionError(f"refusing {repo}: it is inside this checkout, not a scratch repository")
    done = subprocess.run(["git", "-C", repo, *args], env=isolated_env(os.environ, extra), check=True,
                          capture_output=True, text=True)
    return done.stdout.strip()


def scratch_repo(repo: str, *init_args: str) -> str:
    """`repo` made and a scratch repository initialised in it (scratch-git.sh's scratch_repo; extra `git init` flags
    may follow: --bare, -b main); its path."""
    local().make_directories(repo)
    scratch_git(repo, "init", "-q", *init_args)
    return repo


def commit_all(repo: str, message: str) -> str:
    """Every change in the scratch repository committed: the commit's sha."""
    scratch_git(repo, "add", "-A")
    scratch_git(repo, "commit", "-q", "-m", message)
    return scratch_git(repo, "rev-parse", "HEAD")


def commit_files(repo: str, files: Mapping[str, Optional[str]], message: str) -> str:
    """Each `path: text` of `files` written under the scratch repository (parents made; a None text removes the file),
    and every change committed: the commit's sha."""
    tree = Files(tool_files.LocalDisk(), repo)
    for path, text in files.items():
        if text is None:
            tree.remove(path, missing_ok=False)
        else:
            tree.write_text(path, text)
    return commit_all(repo, message)


class ScratchDirectory:
    """A new empty directory (`name`, its real path) that `cleanup()` removes with all below it."""

    def __init__(self, prefix: str = "") -> None:
        self.files = local()
        self.name = self.files.disk.make_scratch(prefix)

    def cleanup(self) -> None:
        self.files.remove_tree(self.name)


class ScratchRepositoryCase(unittest.TestCase):
    """A case over one scratch repository, `self.repo` (under `self.dir`), with no GIT_* variable of the run around it
    in this process's environment while it runs (a module under test imported in-process reads os.environ): a hook's
    GIT_DIR never points its git at the shared clone. `commit(files, message)` is commit_files over it."""

    def setUp(self) -> None:
        saved = {k: os.environ.pop(k) for k in list(os.environ) if k.startswith("GIT_")}
        self.addCleanup(os.environ.update, saved)
        self.dir = ScratchDirectory()
        self.addCleanup(self.dir.cleanup)
        self.repo = scratch_repo(os.path.join(self.dir.name, "repo"))

    def commit(self, files: Mapping[str, Optional[str]], message: str) -> str:
        return commit_files(self.repo, files, message)

    def run_python(self, *argv: str) -> "subprocess.CompletedProcess[str]":
        """`python3 -I -B <argv>` from the scratch repository, no GIT_* variable and no user or system git config
        reaching it; its output captured. (-B beside -I, which ignores PYTHONDONTWRITEBYTECODE: a tool's imports
        wrote their bytecode into the checkout, run 45013308331.)"""
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
        return subprocess.run(tool_python.isolated(*argv, python=sys.executable), cwd=self.repo, env=env,
                              capture_output=True, text=True)


TOOL_FILES = ("*.py", "*.sh", "jvm-gate", "tool-conventions", "identity-tools")


def scripts_to_copy(disk: Files, scripts: str) -> List[str]:
    """The files of `scripts` a tool copied into a scratch repository runs with: TOOL_FILES of scripts/, of scripts/ci
    and of every directory below scripts/lib (a dot-name is skipped, as a glob skips it)."""
    chosen = [os.path.join(d, n) for d in (scripts, os.path.join(scripts, "ci")) for n in disk.list(d)
              if disk.is_file(os.path.join(d, n))]
    chosen += disk.under(os.path.join(scripts, "lib"))
    return [f for f in sorted(set(chosen))
            if any(fnmatch.fnmatchcase(os.path.basename(f), p) for p in TOOL_FILES)
            and not any(part.startswith(".") for part in os.path.relpath(f, scripts).split(os.sep))]


class ToolCase(unittest.TestCase):
    """A case with a scratch directory (`self.work`), fakes first on the PATH (`self.fakes`) and `run_tool`."""
    TOOL = ""

    def setUp(self) -> None:
        self._dir = ScratchDirectory("cli-case-")
        self.work = self._dir.name
        self.fakes = Fakes(os.path.join(self.work, ".fakes"))
        # the FIRST cleanup, so the last to run: unittest runs tearDown before any cleanup, and a subclass's cleanups
        # end the processes that write here (SbtWarmCase's keepers: ENOTEMPTY on state/, Tool self-tests #634)
        self.addCleanup(self._dir.cleanup)

    def path(self, *parts: str) -> str:
        return os.path.join(self.work, *parts)

    def write(self, relative: str, text: str) -> str:
        """`text` into `relative` under the scratch directory (parents made); its absolute path."""
        full = self.path(relative)
        local().write_text(full, text)
        return full

    def read(self, relative: str) -> str:
        return local().read_text(self.path(relative))

    def env(self, extra: Optional[Mapping[str, Optional[str]]] = None) -> Dict[str, str]:
        # TMPDIR is the case's own unless `extra` says otherwise: setdefault left the run's inherited one, and every temp
        # directory a tool made (and a blocked pre-push run keeps) outlived the case in the user's temp area (2026-12-24).
        env = isolated_env(os.environ, {"TMPDIR": self.work, **(extra or {})})
        env["PATH"] = self.fakes.bin + os.pathsep + env.get("PATH", "")
        return env

    def run_tool(self, *args: str, env: Optional[Mapping[str, Optional[str]]] = None, cwd: Optional[str] = None,
                 stdin: Optional[str] = None, tool: Optional[str] = None, bound: Optional[float] = None) -> Done:
        """The tool (TOOL, or `tool`) with `args`, as its callers run it: executed by path, from `cwd` (the scratch
        directory by default), stdin closed unless given."""
        return run_bounded([tool or self.TOOL, *args], env=self.env(env), cwd=cwd or self.work, stdin=stdin,
                           bound=bound)

    def git(self, repo: str, *args: str) -> str:
        """git in a scratch repository, isolated as the tool's is (scratch-git.sh's scratch_git)."""
        return scratch_git(repo, *args)

    def repo(self, relative: str, *init_args: str) -> str:
        return scratch_repo(self.path(relative), *init_args)

    def commit_tree(self, repo: str, message: str) -> str:
        """Every change in the scratch repository committed: the commit's sha."""
        return commit_all(repo, message)

    def copy_scripts(self, relative: str) -> None:
        """This checkout's scripts/*.py and *.sh, and scripts/ci's and scripts/lib's (its packages too), into
        <relative>/scripts/: what a tool copied into a scratch repository runs from there."""
        scripts, disk = os.path.join(ROOT, "scripts"), local()
        # the tools' modules and shell, and jvm-gate and tool-conventions, the commands every tool runs
        for f in scripts_to_copy(disk, scripts):
            disk.copy_script(f, self.path(relative, "scripts", os.path.relpath(f, scripts)))
        # the shared library the tools enter through scripts/ratchets_lib (ratchets_path finds vendor/ two levels above it)
        for source in (*disk.under(os.path.join(scripts, "ratchets_lib")), *disk.under(os.path.join(os.path.dirname(scripts), "vendor", "ratchets"))):
            if not any(part.startswith(".") or part == "__pycache__" for part in os.path.relpath(source, ROOT).split(os.sep)):
                disk.copy_script(source, self.path(relative, os.path.relpath(source, ROOT)))

    def sandbox(self, relative: str, *tools: str) -> List[str]:
        """THE ONE WAY TO BUILD A SANDBOX: `tools` (paths from the repository root) AND every repository module they
        import (the scripts/lib adapters among them), copied into <relative>/ at the same relative paths -- a tool
        run from there finds what it imports. Never copy a tool alone (sandbox_closure.py). The files copied."""
        copied = sandbox_closure.copy(tool_files.Files.here(), ROOT, self.path(relative), tools)
        return copied

    def hold_lock(self, lock: str) -> "subprocess.Popen[bytes]":
        """Another process holding `lock`'s kernel lock, as scripts/jvm-gate's `lock` takes it (shell-spec.sh's
        spec_lock_holder) -- another agent's tool mid-download, as a case sees it -- until the case ends."""
        local().make_directories(os.path.dirname(lock))
        holder = subprocess.Popen([sys.executable, "-B", os.path.join(ROOT, "scripts/jvm_gate_cli.py"), "lock", lock,
                                   "--wait", "0"], env=isolated_env(os.environ),
                                  stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, start_new_session=True)
        self.addCleanup(lambda: (holder.kill(), holder.wait()))

        def held() -> bool:
            return local().read_text_or(lock, "").strip() == str(holder.pid)
        if not wait_until(held):
            raise AssertionError(f"the lock holder never took {lock}")
        return holder

    def origin_and_checkout(self) -> Tuple[str, str]:
        """A bare `origin.git` and a `repo` whose `origin` it is, both on main: the pair a tool pushing to origin
        runs in."""
        origin = self.repo("origin.git", "--bare", "-b", "main")
        checkout = self.repo("repo", "-b", "main")
        self.git(checkout, "remote", "add", "origin", origin)
        return origin, checkout
