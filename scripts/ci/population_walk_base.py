#!/usr/bin/env python3
"""The population walk's base side, for the pre-push hook's identity check

THE POPULATION WALK'S BASE SIDE (the pre-push hook's identity check; scripts/ci/population_walk_diff.py says what is
judged): the candidate slices PopulationMonotonicitySpec wrote to <candidates dir> walked with <base>'s code, then
judged head against base. Nothing to do (and no sbt) when no slice is a candidate -- the usual case: every slice's
flips are the known rows. The base's rows are kept per base commit and slice under
$KINOWO_IDENTITY_CACHE/population-walk/<sha>/ (a slice's data is the head's, so its key holds the slice's tree hash):
a second push on the same base walks nothing again. The base's tree and classpath are scripts/identity-tools's (laid out
once, compiled seeded from the nearest compiled tree: only what the change touched recompiles), through
scripts/lib/identity_tooling/ci/identity_ref_trees.py.
A slice THE CHANGE BRINGS (its data or its `population` rows differ from the base's: population_walk_diff.py brought)
is not walked at the base -- the base would walk the head's slice, and main's spec judges it on the known rows alone,
so this judges it so too (Main #2515), each missing row printed ready to add.

  scripts/ci/population-walk-diff <candidates dir> <base ref>     exit 1: a new flip or a cured known row (named)"""
from __future__ import annotations

import os
import sys
from typing import Callable, List, Mapping, Optional, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, os.path.join(ROOT, "scripts", "lib"))
import ci_machine  # noqa: E402
from identity_tooling.ci import identity_ref_trees  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from processes import tool_python  # noqa: E402

JUDGE = os.path.join("scripts", "ci", "population_walk_diff.py")
FIXTURES = "test/resources/fixtures"


def say(line: str) -> None:
    print(f"population walk: {line}", file=sys.stderr, flush=True)


def judge(runner: tool_process.Runner, env: Mapping[str, str], files: Files, *args: str, stdout: Optional[str] = None) -> int:
    """population_walk_diff.py with `args`, run from the checkout, its stdout into the file `stdout` (None: ours)."""
    command = tool_process.Command(tool_python.isolated(JUDGE, *args), env, cwd=ROOT, stderr_through=True)
    if stdout is None:
        return runner.run(command)
    done = runner.capture(command)
    files.write_text(stdout, done.stdout)
    return done.code


def lines_of(text: str) -> List[str]:
    return [line for line in text.splitlines() if line]


class BaseWalk:
    def __init__(self, env: Mapping[str, str], files: Files, directory: str, sha: str, brought: List[str]) -> None:
        self.env, self.files, self.dir, self.sha, self.brought = env, files, directory, sha, brought
        cache = env.get("KINOWO_IDENTITY_CACHE") or os.path.join(os.path.expanduser("~"), ".cache", "kinowo-identity")
        self.cache = os.path.join(cache, "population-walk", sha)
        self.rows = os.path.join(directory, "base-rows.txt")
        self.trees = identity_ref_trees.RefTrees(env, tool_process.SubprocessRunner(), "population-walk")

    def key_of(self, name: str) -> str:
        """A slice's cache file: its name and the tree hash of its data at the head; none for an uncommitted slice (a
        laptop run on edits), which is never cached."""
        tree = tool_git.Git.here(ROOT).line("rev-parse", "--verify", f"HEAD:{FIXTURES}/{name}")
        return cache_file(self.cache, name, tree)

    def append_rows(self, text: str) -> None:
        self.files.append_text(self.rows, text)

    def kept_text(self, name: str) -> Optional[str]:
        """The rows kept for a slice, None without a kept file."""
        kept = self.key_of(name)
        return self.files.read_text(kept) if self.files.is_file(kept) else None

    def cached(self, slices: List[str]) -> List[str]:
        """The slices with no kept rows (the kept ones' rows appended, the slices the change brings left out)."""
        todo, rows = split_cached(slices, self.brought, self.kept_text)
        for text in rows:
            self.append_rows(text)
        return todo

    def java_command(self) -> Optional[List[str]]:
        """The base's java and classpath (its tree laid out and compiled), or None, said."""
        tree = self.trees.tree(self.sha, [])
        classpath = self.trees.classpath(tree) if tree is not None else None
        java = self.trees.java() if classpath is not None else None
        if classpath is None or java is None:
            say(f"the base {self.sha[:9]} could not be compiled: judged on the known rows alone")
            return None
        return [*java, "-cp", classpath]

    def run_base(self, java: List[str], todo: List[str]) -> List[str]:
        """The head's slices walked with the base's code, run here where the slices' relative paths resolve: the walk's
        lines, none when it failed (said)."""
        out, err = os.path.join(self.dir, "base-walk.txt"), os.path.join(self.dir, "base-walk.err")
        code = tool_process.SubprocessRunner().run(tool_process.Command(walk_argv(java, todo), self.env, log=out, stderr_log=err, cwd=ROOT))
        if code != 0:
            sys.stderr.write("".join(self.files.read_text(err, errors="replace").splitlines(keepends=True)[-20:]))
            say("the base's walk failed: judged on the known rows alone")
            return []
        return lines_of(self.files.read_text(out, errors="replace"))

    def walked_lines(self, todo: List[str]) -> List[str]:
        java = self.java_command()
        return [] if java is None else self.run_base(java, todo)

    def walk(self, todo: List[str]) -> None:
        for name, text, keepable in kept_rows(self.walked_lines(todo), todo):
            self.store(name, text, keepable)

    def target_of(self, name: str, keepable: bool) -> str:
        """Where a walked slice's rows are kept: its cache file, none when it is not to be kept."""
        return self.key_of(name) if keepable else ""

    def store(self, name: str, text: str, keepable: bool) -> None:
        target = self.target_of(name, keepable)
        self.append_rows(text)
        if target:
            self.files.replace_text(target, text)


def walk_argv(java: List[str], todo: List[str]) -> List[str]:
    return [*java, "services.identity.PopulationMonotonicitySpec", *(f"{FIXTURES}/{name}" for name in todo)]


def cache_file(cache: str, name: str, tree: Optional[str]) -> str:
    """A slice's cache file in `cache` for the tree hash of its data ("" without a tree)."""
    return os.path.join(cache, f"{name.replace('/', '_')}-{tree[:12]}.txt") if tree else ""


def split_cached(slices: List[str], brought: List[str], kept_text: Callable[[str], Optional[str]]) -> Tuple[List[str], List[str]]:
    """(the slices to walk, the kept rows of the others): a slice the change brings is left out, one with a non-empty kept file kept."""
    todo: List[str] = []
    rows: List[str] = []
    for name in slices:
        if name in brought:
            continue
        kept = kept_text(name)
        if kept:
            rows.append(kept)
        else:
            todo.append(name)
    return todo, rows


def kept_rows(walked: List[str], todo: List[str]) -> List[Tuple[str, str, bool]]:
    """Each slice of `todo` that the walk said something of: (its name, its rows as text, whether they are kept for the
    next push -- a failed walk is not kept: the next push tries again)."""
    parts = [(name, part) for name, part in walked_parts(walked, todo) if part]
    return [(name, "\n".join(part) + "\n", not any(ln.startswith(f"# {name}: FAILED") for ln in part)) for name, part in parts]


def walked_parts(walked: List[str], todo: List[str]) -> List[Tuple[str, List[str]]]:
    """Each slice of `todo` with the lines of the walk that are its own: its `# name: ` notes and its rows."""
    return [(name, [ln for ln in walked if ln.startswith(f"# {name}: ") or ln.split("\t")[0] == name]) for name in todo]


def captured_slices(runner: tool_process.Runner, env: Mapping[str, str], directory: str) -> List[str]:
    done = runner.capture(tool_process.Command(tool_python.isolated(JUDGE, "slices", directory), env, cwd=ROOT,
                                               stderr_through=True))
    return lines_of(done.stdout)


def main(argv: List[str], env: Mapping[str, str], files: Files, runner: tool_process.Runner) -> int:
    if len(argv) < 2:
        print(f"population-walk-diff: {len(argv) + 1}: {'candidates dir' if not argv else 'base ref'}", file=sys.stderr)
        return 1
    directory, base_ref = argv[0], argv[1]
    slices = captured_slices(runner, env, directory)
    if not slices:
        return 0
    sha = tool_git.Git.here(ROOT).line("rev-parse", "--verify", f"{base_ref}^{{commit}}")
    if sha is None:
        say(f"no base commit {base_ref}: judged on the known rows alone")
        return judge(runner, env, files, "judge", directory, "/dev/null")
    brought_file = os.path.join(directory, "brought.txt")
    if judge(runner, env, files, "brought", directory, sha, stdout=brought_file) != 0:
        say("the slices the change brings could not be read: judged on the known rows alone")
        return judge(runner, env, files, "judge", directory, "/dev/null")
    brought = lines_of(files.read_text(brought_file))
    walk = BaseWalk(env, files, directory, sha, brought)
    files.make_directories(walk.cache)
    files.write_text(walk.rows, "")
    todo = walk.cached(slices)
    say(f"{len(slices)} candidate slice(s), {len(brought)} the change brings, "
        f"{len(slices) - len(brought) - len(todo)} cached for base {sha[:9]}")
    if todo:
        started = ci_machine.wall()
        walk.walk(todo)
        say(f"base side {len(todo)} slice(s) in {int(ci_machine.wall() - started)} s")
    return judge(runner, env, files, "judge", directory, walk.rows, "--brought", brought_file)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], ci_machine.environment(), Files.here(), tool_process.SubprocessRunner()))
