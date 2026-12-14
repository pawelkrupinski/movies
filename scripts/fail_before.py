#!/usr/bin/env python3
# Purpose: Proves the commit gate: a test that fails before the change and passes after it
"""Proves the commit gate: a test that FAILS before the change and PASSES after it.

  scripts/fail-before [<commit>] [--files <glob>]... [--ci | --local] -- <test command...>

<commit> (default HEAD) is the change under test. Two throwaway detached worktrees are made:
  BEFORE  <commit>'s parent, with ONLY the commit's test-side files copied over from <commit>
          (so the new test meets the old production code);
  AFTER   <commit> itself.
The command (one argument: a shell line, run through `bash -c`; several: one command, each argument kept whole), run
from the worktree's root, must FAIL in BEFORE and PASS in AFTER.
  FAIL-BEFORE: yes|no     PASS-AFTER: yes|no     (and the tail of each output)
Exit 0 only for yes/yes (the commit's sha is then appended to $KINOWO_FAIL_BEFORE_PROVEN (default ~/.cache/kinowo-fail-before-proven.tsv), which
scripts/lane-handback-check reads); 1 otherwise; 2 for a usage or setup error, or a run that timed out (no verdict).

TEST-SIDE FILES (the only ones copied into BEFORE): the source and resource directories of the build's TEST
configurations, *_test.py, *-test.sh, test/resources/**, .claude/**. Which src/ directories are test-side is read
from <commit>'s build.sbt, not listed here: `Test` and every `config(...)` extending it (src/test, src/it,
src/page, or the directory its `scalaSource`/`resourceDirectory` names), plus the `src/main` of every test-support module
(testkit, itkit: scripts/lib/code_tools/production_scala.py's TEST_SUPPORT_MODULES). A configuration extending `Compile` --
src/fixtures, the replay wirings and fixture-archive code the tests drive -- is code under test and stays at the
parent: copied, a fix living there met its test in BEFORE and proved nothing. --files <glob> (repeatable; a shell
`case` pattern over the repo-relative path, `*` crosses `/`) replaces that default list.

SBT: a command that goes through scripts/sbt-warm runs against each worktree's own kept server (the
worktree's own copy of the script); both servers are stopped afterwards. A cold worktree compiles from
the seed, so expect minutes: the caller's checkout when it is at <commit> and built (KINOWO_SBT_WARM_SEED, unless
set) — AFTER is its very sources and BEFORE differs from them by the commit's production files alone, where the
newest build of an older main commit cost a recompile of every commit since (6-9 min a run, 2026-10-18).

ON CI (the owner, 2026-11-18: heavy local proofs go to ci-runner's measure lane): --ci runs both on ci-runner instead
(scripts/ci-sbt, through identity-run.yml), side by side -- BEFORE as a commit of the parent's tree with the same
test-side files laid over it, AFTER as <commit> -- for a command that is ONE scripts/sbt-warm call (its sbt commands
run there as `sbt -batch "<a>; <b>"`). The proof is as strong as the local one: each side's verdict is that run's
"Run the command" step, the sbt command's own exit (a test or compile failure fails; passing passes), and a run that
gives none -- a setup step failed, cancelled, timed out -- is no verdict (exit 2), never a "fails before". --local
runs here. Neither: KINOWO_FAIL_BEFORE_ROUTE (auto | local | ci), auto by default -- on CI when the command can go
there, the laptop's governor would hold its two runs now and the measure lane is free (scripts/jvm-gate route
jvm_route: `agentctl gov route`), else here. The local runs stay local inside (KINOWO_SBT_WARM_ROUTE=local).
KINOWO_CI_SBT names scripts/ci-sbt (the tests' seam).

SAFETY: the caller's worktree is never touched. The worktrees live in $KINOWO_FAIL_BEFORE_DIR (default
~/.cache/kinowo-fail-before), are removed when the run ends and, after a SIGKILL (no trap runs), by the NEXT run's sweep of every
`run.*` whose `owner.pid` is dead (scripts/lib/vcs/temp_trees.py), and are the only change to the shared .git (its
worktree list). Every GIT_* variable is dropped first, so a hook's exported GIT_DIR cannot redirect git
(see scripts/scratch-git.sh). KINOWO_FAIL_BEFORE_TIMEOUT (seconds, default 3000) bounds each run, its
whole process group (an sbt-forked JVM too): a run past it is ended and gives no verdict."""
from __future__ import annotations

import fnmatch
import glob
import os
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass, field
from typing import List, Mapping, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from cli import tool_cli  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from code_tools import production_scala  # noqa: E402
from vcs import temp_trees  # noqa: E402
from seams import tool_files  # noqa: E402

PURPOSE = "Proves the commit gate: a test that fails before the change and passes after it"
USAGE = "usage: scripts/fail-before [<commit>] [--files <glob>]... [--ci | --local] -- <test command...>"
CONFIG = re.compile(r'lazy val ([A-Za-z0-9_]+) *= *config\("([A-Za-z0-9_-]+)"\) *extend\(? *([A-Za-z0-9_]+)')
OVERRIDE = re.compile(r'([A-Za-z0-9_]+) */ *(scalaSource|javaSource|resourceDirectory) *:= *baseDirectory\.value */ *"src" */ *"([^"]+)"')
DEFAULT_PATTERNS = ("*_test.py", "*-test.sh", "test/resources/*", ".claude/*")


class Died(Exception):
    """`fail-before: <message>` on stderr and the exit status: 2 for a usage slip and for a setup that gives no verdict."""

    def __init__(self, message: str, see_help: bool = False) -> None:
        super().__init__(message)
        self.see_help = see_help


@dataclass
class Options:
    commit: str = "HEAD"
    patterns: List[str] = field(default_factory=lambda: [])
    route: str = "auto"
    command: List[str] = field(default_factory=lambda: [])
    help: bool = False


def read_word(o: Options, argv: Sequence[str], i: int) -> int:
    """`o` with the flag or commit at argv[i] read into it; the index of the last word it took."""
    arg = argv[i]
    if arg == "--files":
        if i + 1 >= len(argv):
            raise Died("--files needs a value", see_help=True)
        o.patterns.append(argv[i + 1])
        return i + 1
    if arg in ("--ci", "--local"):
        o.route = arg[2:]
    elif arg in ("-h", "--help"):
        o.help = True
    elif arg.startswith("-"):
        raise Died(f"unknown option {arg}", see_help=True)
    else:
        o.commit = arg
    return i


def parse(argv: Sequence[str], route: str) -> Options:
    o = Options(route=route)
    i = 0
    while i < len(argv) and not o.help:
        if argv[i] == "--":
            o.command = list(argv[i + 1:])
            break
        i = read_word(o, argv, i) + 1
    if o.help:
        return o
    if not o.command:
        raise Died(USAGE, see_help=True)
    if o.route not in ("auto", "local", "ci"):
        raise Died(f"KINOWO_FAIL_BEFORE_ROUTE is auto, local or ci, not {o.route}", see_help=True)
    return o


def test_configurations(build: str) -> Tuple[Set[str], List[str]]:
    """The configurations extending Test, directly or through another (one may extend a configuration declared after
    it: repeat until none joins), and the src/ directory of each (its sbt default, src/<name>)."""
    values, directories, grew = {"Test"}, ["test"], True
    while grew:
        grew = False
        for m in filter(None, map(CONFIG.search, build.splitlines())):
            if m.group(3) in values and m.group(1) not in values:
                values.add(m.group(1))
                directories.append(m.group(2))
                grew = True
    return values, directories


def test_directories(build: str) -> List[str]:
    """The src/ directories of the build's test configurations: `test`, every `config("x") extend Y` whose Y is Test or
    another such configuration, and any directory such a configuration's `X / scalaSource` / `javaSource` /
    `resourceDirectory` names."""
    values, directories = test_configurations(build)
    overrides = filter(None, map(OVERRIDE.search, build.splitlines()))
    return sorted(set(directories + [m.group(3) for m in overrides if m.group(1) in values]))


def test_paths(repo: tool_git.GitRepo, sha: str, patterns: Sequence[str]) -> List[str]:
    """The commit's own test-side files (added, modified; the selection): those `patterns` match, or -- none given --
    those under its build.sbt's test directories (`*/src/<d>/*`) and DEFAULT_PATTERNS. Died when it changes none."""
    wanted = list(patterns) or [f"*/src/{d}/*" for d in test_directories(repo.show(sha, "build.sbt") or "")] + \
        [f"{m}/src/main/*" for m in production_scala.TEST_SUPPORT_MODULES] + list(DEFAULT_PATTERNS)
    paths = [p for p in repo.changed_in(sha, "AMCR") if any(fnmatch.fnmatchcase(p, pat) for pat in wanted)]
    if not paths:
        raise Died(f"{sha} changes no test-side file (see --files): nothing to prove")
    return paths


def sbt_command_of(command: Sequence[str]) -> str:
    """The sbt command line ("a; b") of a test command that is one scripts/sbt-warm call; "" for anything else (a shell
    line of several commands, a pipe, a redirect, an sbt-warm flag)."""
    args = list(command)
    if len(args) == 1:
        lex = shlex.shlex(args[0], posix=True, punctuation_chars=True)
        lex.whitespace_split = True
        try:
            args = list(lex)
        except ValueError:
            return ""
        if any(t and set(t) <= set("();<>&") | {"|"} for t in args):
            return ""
    if len(args) < 2 or os.path.basename(args[0]) != "sbt-warm" or any(a.startswith("--") for a in args[1:]):
        return ""
    return "; ".join(args[1:])


def proven_path(env: Mapping[str, str]) -> str:
    """The file of commits proven FAIL-BEFORE yes / PASS-AFTER yes (one sha a line): scripts/lane-handback-check reads it."""
    return env.get("KINOWO_FAIL_BEFORE_PROVEN") or os.path.join(os.path.expanduser("~"), ".cache", "kinowo-fail-before-proven.tsv")


def proven_commits(files: tool_files.Disk, path: str) -> Set[str]:
    try:
        return set(files.read(path).decode().split())
    except FileNotFoundError:
        return set()


def record_proven(files: tool_files.Disk, path: str, sha: str) -> None:
    files.make_directories(os.path.dirname(path))
    files.append(path, f"{sha}\n".encode())


def recorded(code: int, files: tool_files.Disk, path: str, sha: str) -> int:
    """`code`, the proof's exit status, after a yes/yes (0) is kept for scripts/lane-handback-check."""
    if code == 0:
        record_proven(files, path, sha)
    return code


def last_lines(path: str, count: int = 15) -> str:
    with open(path, errors="replace") as f:
        return "".join(f.readlines()[-count:])


def verdict(before_rc: int, after_rc: int, before_log: str, after_log: str) -> int:
    text, code = verdict_report(before_rc, after_rc, last_lines(before_log), last_lines(after_log))
    print(text, end="", flush=True)
    return code


def verdict_report(before_rc: int, after_rc: int, before_tail: str, after_tail: str) -> "tuple[str, int]":
    """The verdict said over the two runs' exits and last lines, and the exit code: 0 only when BEFORE failed and AFTER passed."""
    fail_before, pass_after = before_rc != 0, after_rc == 0
    text = (f"\n--- BEFORE (exit {before_rc}), last lines ---\n{before_tail}"
            f"\n--- AFTER (exit {after_rc}), last lines ---\n{after_tail}"
            f"\nFAIL-BEFORE: {'yes' if fail_before else 'no'}\nPASS-AFTER: {'yes' if pass_after else 'no'}\n")
    return text, 0 if fail_before and pass_after else 1


def index_entry(listed: str, path: str) -> str:
    """`git update-index --cacheinfo`'s `<mode>,<object>,<path>` from the path's `git ls-tree` line."""
    mode, _, rest = listed.partition(" ")
    return f"{mode},{rest.split()[1]},{path}"


def committer(name: Optional[str], email: Optional[str]) -> Tuple[str, str]:
    """The BEFORE commit's author: the checkout's own git identity, fail-before's where it has none."""
    return (name or "").strip() or "fail-before", (email or "").strip() or "fail-before@localhost"


def made_commit(code: int, out: str) -> str:
    """The commit `git commit-tree` made (its status and output); Died when it made none."""
    if code != 0 or not out.strip():
        raise Died("cannot make the BEFORE commit")
    return out.strip()


def no_verdict_on_ci(before_rc: int, after_rc: int) -> None:
    """Died when a CI run gave no verdict (status 2: a setup step failed, cancelled or timed out)."""
    if 2 in (before_rc, after_rc):
        raise Died(f"a CI run gave no verdict (BEFORE exit {before_rc}, AFTER exit {after_rc}: a setup step failed, "
                   "cancelled or timed out) -- no verdict, as a local timeout")


def seed_of(asked: str, top: str, at_head: bool, has_build: bool) -> str:
    """The build both trees start from: the one asked for, else the caller's own checkout when it is at the commit and
    has built it, else none."""
    return top if not asked and at_head and has_build else asked


def built(top: str) -> bool:
    return bool(glob.glob(os.path.join(top, "*", "target", "scala-*", "zinc")))


def said_errors(logs: str) -> None:
    """Each CI run's own errors said (its log made, empty, when it wrote none)."""
    for name in ("before", "after"):
        with open(os.path.join(logs, f"{name}.err"), errors="replace") as err:
            sys.stderr.write(err.read())
        open(os.path.join(logs, f"{name}.log"), "a").close()


def shown_into(top: str, spec: str, target: str, env: Mapping[str, str]) -> bool:
    """`git show <spec>` written to `target` (its directory made); whether git could."""
    os.makedirs(os.path.dirname(target), exist_ok=True)
    with open(target, "wb") as f:
        return subprocess.run(["git", "-C", top, "show", spec], stdout=f, env=dict(env)).returncode == 0


def make_executable(path: str) -> None:
    os.chmod(path, os.stat(path).st_mode | 0o111)


def work_directory(base: str) -> str:
    """A new directory for one local proof under `base`; Died when it cannot be made."""
    try:
        os.makedirs(base, exist_ok=True)
        return tempfile.mkdtemp(prefix="run.", dir=base)
    except OSError as e:
        raise Died(f"cannot create {base}") from e


def read_owner(work: str) -> str:
    """The pid in the proof directory's owner file ("" when it has none)."""
    try:
        with open(os.path.join(work, temp_trees.OWNER_FILE)) as owner:
            return owner.read()
    except OSError:
        return ""


def stop_kept_server(worktree: str, env: Mapping[str, str]) -> None:
    stop = os.path.join(worktree, "scripts", "sbt-warm")
    if os.access(stop, os.X_OK):
        subprocess.run([stop, "--stop"], cwd=worktree, env=dict(env), capture_output=True)


def remove_tree(path: str) -> None:
    shutil.rmtree(path, ignore_errors=True)


class Proof:
    """One proof of one commit: its parent, its test-side files, and the two runs."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], top: str, sha: str, parent: str,
                 options: Options) -> None:
        self.runner, self.env, self.top, self.sha, self.parent, self.options = runner, env, top, sha, parent, options
        self.git = tool_git.Git(runner, env, top)
        self.repo = tool_git.SubprocessGitRepo(self.git)
        self.command_line = options.command[0] if len(options.command) == 1 else shlex.join(options.command)
        self.test_paths = test_paths(self.repo, sha, options.patterns)
        self.sbt_command = sbt_command_of(options.command)

    def short(self, rev: str) -> str:
        return (self.git.out("rev-parse", "--short", rev) or "").strip()

    def governor_route(self) -> str:
        """Where the gate would run a whole-module testUnit now: `ci` or `local` (scripts/jvm-gate route)."""
        gate = os.path.join(os.path.dirname(os.path.abspath(__file__)), "jvm-gate")
        return self.runner.capture(tool_process.Command([gate, "route", "testUnit"], self.env)).stdout.strip()

    def route(self) -> str:
        route = self.options.route
        if route == "ci" and not self.sbt_command:
            raise Died("--ci runs a command that is one scripts/sbt-warm call (its sbt commands go to sbt -batch on CI); "
                       f"this is not: {self.command_line}")
        if route != "auto":
            return route
        if self.sbt_command and self.governor_route() == "ci":
            print("fail-before: the governor would hold two local runs now and ci-runner's measure lane is free: both run "
                  "there (--local runs here)", file=sys.stderr)
            return "ci"
        return "local"

    def before_commit(self) -> str:
        """BEFORE as a commit (for CI): the parent's tree with the test-side files of the commit laid over it."""
        return self.commit_tree(self.before_tree())

    def before_tree(self) -> str:
        """The parent's tree with the test-side files laid over it, written through an index of its own."""
        scratch = tempfile.mkdtemp(prefix="fail-before-index.")
        git = tool_git.Git(self.runner, {**self.env, "GIT_INDEX_FILE": os.path.join(scratch, "index")}, self.top)
        try:
            git.text("read-tree", self.parent)
            self.lay_test_files(git)
            return git.text("write-tree").strip()
        except tool_git.Failed as e:
            raise Died("cannot make the BEFORE commit") from e
        finally:
            shutil.rmtree(scratch, ignore_errors=True)

    def lay_test_files(self, git: tool_git.Git) -> None:
        for path in self.test_paths:
            git.text("update-index", "--add", "--cacheinfo", index_entry(git.text("ls-tree", self.sha, "--", path), path))

    def commit_tree(self, tree: str) -> str:
        name, email = committer(self.git.out("config", "user.name", quiet=True),
                                self.git.out("config", "user.email", quiet=True))
        message = f"fail-before: BEFORE of {self.short(self.sha)} (its parent and its test-side files)"
        made = self.runner.capture(tool_process.Command(
            ["git", "-c", f"user.name={name}", "-c", f"user.email={email}", "-C", self.top, "commit-tree", tree, "-p",
             self.parent, "-m", message], self.env))
        return made_commit(made.code, made.stdout)

    def on_ci(self) -> int:
        ci_sbt = self.env.get("KINOWO_CI_SBT") or os.path.join(os.path.dirname(os.path.abspath(__file__)), "ci-sbt")
        logs = tempfile.mkdtemp(prefix="fail-before-logs.")
        try:
            before_rc, after_rc = self.ci_runs(ci_sbt, logs)
            no_verdict_on_ci(before_rc, after_rc)
            return verdict(before_rc, after_rc, os.path.join(logs, "before.log"), os.path.join(logs, "after.log"))
        finally:
            shutil.rmtree(logs, ignore_errors=True)

    def ci_runs(self, ci_sbt: str, logs: str) -> Tuple[int, int]:
        """BEFORE and AFTER run on CI at once, each run's own errors said once both ended: their statuses."""
        before = self.before_commit()
        print(f"fail-before: {self.sha} ({len(self.test_paths)} test-side file(s) laid onto {self.short(self.parent)}) "
              f"on CI: sbt {self.sbt_command}", flush=True)
        runs = [self.start_ci(ci_sbt, commit, name, logs) for commit, name in ((before, "before"), (self.sha, "after"))]
        codes = runs[0].wait(), runs[1].wait()
        said_errors(logs)
        return codes

    def start_ci(self, ci_sbt: str, commit: str, name: str, logs: str) -> "subprocess.Popen[bytes]":
        sys.stdout.flush()
        with open(os.path.join(logs, f"{name}.err"), "wb") as err:
            return subprocess.Popen([ci_sbt, "--commit", commit, "--log", os.path.join(logs, f"{name}.log"), "--",
                                     self.sbt_command], cwd=self.top, env=dict(self.env), stderr=err)

    def seed(self) -> str:
        at_head = (self.git.out("rev-parse", "HEAD") or "").strip() == self.sha
        return seed_of(self.env.get("KINOWO_SBT_WARM_SEED", ""), self.top, at_head, built(self.top))

    def run_in(self, worktree: str, log: str, seed: str) -> int:
        env = {**self.env, "KINOWO_SBT_WARM_ROUTE": "local"}
        if seed:
            env["KINOWO_SBT_WARM_SEED"] = seed
        timeout = float(self.env.get("KINOWO_FAIL_BEFORE_TIMEOUT", "3000"))
        return self.runner.run(tool_process.Command(["bash", "-c", self.command_line], env, log=log, cwd=worktree,
                                                    timeout=timeout))

    def copy_test_files(self, before: str, after: str) -> None:
        for path in self.test_paths:
            self.copy_test_file(path, os.path.join(before, path), os.access(os.path.join(after, path), os.X_OK))

    def copy_test_file(self, path: str, target: str, executable: bool) -> None:
        """The commit's `path` written to `target` (executable when it is at the commit)."""
        if not shown_into(self.top, f"{self.sha}:{path}", target, self.env):
            raise Died(f"cannot copy {path}")
        if executable:
            make_executable(target)

    def locally(self) -> int:
        base = self.env.get("KINOWO_FAIL_BEFORE_DIR") or os.path.join(os.path.expanduser("~"), ".cache", "kinowo-fail-before")
        self.sweep_abandoned(base)
        work = work_directory(base)
        before, after = os.path.join(work, "before"), os.path.join(work, "after")
        with open(os.path.join(work, temp_trees.OWNER_FILE), "w") as owner:
            owner.write(str(os.getpid()))
        try:
            self.add_worktrees(((before, self.parent, "BEFORE"), (after, self.sha, "AFTER")))
            self.copy_test_files(before, after)
            return self.prove(work, before, after)
        finally:
            self.clean_up(work, (before, after))

    def sweep_abandoned(self, base: str) -> None:
        """The worktrees (and directories) of earlier proofs killed without cleanup removed."""
        def belongs(tree: str) -> bool:
            work = os.path.dirname(tree)
            return os.path.basename(work).startswith("run.") and os.path.dirname(work) == os.path.realpath(base)

        def alive(work: str) -> bool:
            return temp_trees.pid_alive(read_owner(work))

        def discard(tree: str) -> None:
            self.git.ok("worktree", "remove", "--force", tree, quiet=True)
            remove_tree(os.path.dirname(tree))

        temp_trees.sweep(self.git.out("worktree", "list", "--porcelain", quiet=True) or "", belongs, alive, discard,
                         lambda: self.git.ok("worktree", "prune", quiet=True) and None)

    def add_worktrees(self, sides: Sequence[Tuple[str, str, str]]) -> None:
        for worktree, rev, side in sides:
            if not self.git.ok("worktree", "add", "-q", "--detach", worktree, rev, quiet=True):
                raise Died(f"cannot make the {side} worktree")

    def prove(self, work: str, before: str, after: str) -> int:
        print(f"fail-before: {self.sha} ({len(self.test_paths)} test-side file(s) copied onto {self.short(self.parent)})",
              flush=True)
        logs = (os.path.join(work, "before.log"), os.path.join(work, "after.log"))
        seed = self.seed()
        before_rc = self.run_in(before, logs[0], seed)
        # a BEFORE run that hung gives no verdict whatever AFTER does: not another timeout's worth of sbt to learn it
        after_rc = before_rc if before_rc == tool_process.TIMED_OUT else self.run_in(after, logs[1], seed)
        if tool_process.TIMED_OUT in (before_rc, after_rc):
            print(f"\n--- BEFORE (exit {before_rc}) ---\n{last_lines(logs[0])}", end="")
            if os.path.exists(logs[1]):  # not run when BEFORE already had no verdict
                print(f"\n--- AFTER (exit {after_rc}) ---\n{last_lines(logs[1])}", end="", flush=True)
            raise Died(f"a run timed out after {self.env.get('KINOWO_FAIL_BEFORE_TIMEOUT', '3000')}s (exit 124): no verdict "
                       "— a hang is not a failure")
        return verdict(before_rc, after_rc, logs[0], logs[1])

    def clean_up(self, work: str, worktrees: Sequence[str]) -> None:
        """The worktrees removed (each one's kept sbt server stopped first, when the command used one), then the work
        directory."""
        warm = "sbt-warm" in self.command_line
        for worktree in worktrees:
            if warm:
                stop_kept_server(worktree, self.env)
            self.git.ok("worktree", "remove", "--force", worktree, quiet=True)
        self.git.ok("worktree", "prune", quiet=True)
        remove_tree(work)

    def run(self) -> int:
        return self.on_ci() if self.route() == "ci" else self.locally()


def prove(argv: Sequence[str], environ: Mapping[str, str]) -> int:
    env = {k: v for k, v in environ.items() if not k.startswith("GIT_")}
    options = parse(argv, env.get("KINOWO_FAIL_BEFORE_ROUTE", "auto"))
    if options.help:
        print(f"Purpose: {PURPOSE}\n\n{__doc__}")
        return 0
    runner = tool_git.shared_runner()
    git = tool_git.Git(runner, env, ".")
    top = git.out("rev-parse", "--show-toplevel", quiet=True)
    if top is None:
        raise Died("not inside a git checkout")
    git = tool_git.Git(runner, env, top.strip())
    sha = git.out("rev-parse", "--verify", "-q", f"{options.commit}^{{commit}}", quiet=True)
    if sha is None:
        raise Died(f"no such commit: {options.commit}")
    parent = git.out("rev-parse", "--verify", "-q", f"{sha.strip()}^", quiet=True)
    if parent is None:
        raise Died(f"{options.commit} has no parent")
    code = Proof(runner, env, top.strip(), sha.strip(), parent.strip(), options).run()
    return recorded(code, tool_files.LocalDisk(), proven_path(env), sha.strip())


def main(argv: Sequence[str], environ: Mapping[str, str]) -> int:
    tool_cli.raise_on_signals()
    try:
        return prove(argv, environ)
    except Died as e:
        print(f"fail-before: {e}", file=sys.stderr)
        if e.see_help:
            print("fail-before: see fail-before --help", file=sys.stderr)
        return 2
    except tool_cli.Interrupted as e:
        return 128 + e.signum


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment()))
