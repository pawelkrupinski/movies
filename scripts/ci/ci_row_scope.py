#!/usr/bin/env python3
"""CAN THIS PUSH MOVE ci.yml's SLOW ROWS? Reads changed paths on stdin and prints `true` when one of them can change
what the named rows test (or, for `deploy`, what main.yml ships), `false` when every one is inert for them.

  ci-row-scope.sh pages    < paths   the Scala page-test row (`page-tests-chrome (stable)`: ReviewPageSpec renders
                                     identity code)
  ci-row-scope.sh browsers < paths   the Playwright page-test rows and mobile-local-server: the public pages, served by
                                     FixtureServerMain from the checked-in read-model snapshot
  ci-row-scope.sh e2e      < paths   the e2e rows: what `pages` takes, and identity's tests too, because the
                                     `e2e (corpus)` row builds the images main.yml ships and its web tier filter takes
                                     all of identity/**
  ci-row-scope.sh --outputs          ci.yml's `scope` job: diffs this commit against the newest green Main run (and,
                                     for e2e, each tier's deployed marker) and writes e2e=, pages=, browsers= to
                                     $GITHUB_OUTPUT; every row on anything it cannot read
(`[repo root]` after a kind: the tree whose scripts are judged, `.` by default.)

Main runs ~65 pushes a day, and about a third touch only identity, the judgements, docs or scripts: each still ran 9
page/mobile/e2e rows (~44 runner-minutes) that could not have moved (2026-10-22). ci.yml's `scope` job asks this tool
and skips those rows; a skipped row counts as a success for main.yml's `needs: ci` and for the run's conclusion the
pre-push red gate reads.

INERT, for every kind:
  docs/**, .claude/**, a top-level *.md       read by no row's code (lint specs reading docs run in `test`)
  test/resources/fixtures/identity-judgements*  read by the convergence legs and `test`, not by these rows
  scripts/** that no row can run               a script is LIVE when its name appears in ci.yml, the composite actions
                                               these rows use, fixture-server.sh (and its Python), the e2e or page-test sources or the
                                               build, or a live script sources it
and also:
  identity/src/test/**   for pages and browsers (not e2e: main.yml's web tier filter takes all of identity/**)
  identity/src/main/**   for browsers only (the public pages render the snapshot; identity runs in e2e and in the review
                         pages of the Scala page row)
Everything else is LIVE: an unknown path runs every row. (CiRowScopeSpec reads the wiring; ci_row_scope_test.py beside
it the classification and the outputs.) ci.yml runs it by the name scripts/ci/ci-row-scope.sh."""
from __future__ import annotations

import os
import re
import sys
from functools import partial
from itertools import chain
from typing import Callable, Dict, Iterable, List, Mapping, Optional, Sequence, Set

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from processes import machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_git  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_process  # noqa: E402

KINDS = ("pages", "browsers", "e2e")
USAGE = "usage: ci-row-scope.sh pages|browsers|e2e [repo root] < changed paths | --outputs"
# What the rows themselves read: ci.yml (whole: a script any of its rows names counts; over-running is safe), the
# composite actions and helper those rows use, the e2e and page-test sources, and the build.
CONSUMERS = (".github/workflows/ci.yml", ".github/actions/setup-sbt-build", ".github/actions/sbt-target-cache",
             ".github/actions/setup-jdk", ".github/actions/setup-buildx", ".github/actions/run-page-test",
             ".github/scripts/fixture-server.sh", ".github/scripts/fixture_server.py", "e2e/src", "web/src/page",
             "page-tests-playwright", "build.sbt", "project")
SKIPPED_DIRECTORIES = ("node_modules", "target")
# Only what a live script SOURCES: its comments and messages name half the toolbox, and following those made every
# script live. What a live script runs by name is named in ci.yml or the specs too.
SOURCES = re.compile(r"[ \t]*(\.|source)[ \t]")
ZERO = "0" * 40
LISTED = 50


def files_under(files: Files, path: str) -> List[str]:
    """`path` itself when a file, else every file below it, skipping SKIPPED_DIRECTORIES."""
    if files.is_file(path):
        return [path]
    if not files.is_dir(path):
        return []
    found: List[str] = []
    subdirectories: List[str] = []
    for name in files.list(path):
        full = os.path.join(path, name)
        if not files.is_dir(full):
            found.append(full)
        elif name not in SKIPPED_DIRECTORIES and not files.is_link(full):  # as os.walk: a linked directory is not followed
            subdirectories.append(full)
    return found + [below for directory in subdirectories for below in files_under(files, directory)]


def text_of(files: Files, path: str) -> str:
    """A file's text, or "" for a binary one (grep -I) or one that cannot be read."""
    try:
        data = files.read_bytes(path)
    except OSError:
        return ""
    return "" if b"\0" in data else data.decode(errors="replace")


class Scripts:
    """The scripts of a tree some row can run, by file name, computed once and only when a script changed."""

    def __init__(self, root: str, files: Files) -> None:
        self.root = root
        self.files = files
        self._live: Optional[Set[str]] = None

    def by_name(self) -> Dict[str, List[str]]:
        named: Dict[str, List[str]] = {}
        for path in files_under(self.files, os.path.join(self.root, "scripts")):
            named.setdefault(os.path.basename(path), []).append(path)
        return named

    def live(self) -> Set[str]:
        """Breadth first: a script named by the text found so far is live, and the files it sources are searched next."""
        if self._live is None:
            self._live = self.named_from(self.consumers_text())
        return self._live

    def consumers_text(self) -> str:
        present = [os.path.join(self.root, c) for c in CONSUMERS if self.files.exists(os.path.join(self.root, c))]
        return "".join(text_of(self.files, f) for c in present for f in files_under(self.files, c))

    def named_from(self, text: str) -> Set[str]:
        named = self.by_name()
        left: List[str] = sorted(named)
        found: Set[str] = set()
        while text:
            taken: List[str] = [name for name in left if name in text]
            found.update(taken)
            left = [name for name in left if name not in found]
            text = "".join(sourced(self.files, path) for name in taken for path in named[name])
        return found


def sourced(files: Files, path: str) -> str:
    """The lines of a script that source another."""
    return "".join(line + "\n" for line in text_of(files, path).split("\n") if SOURCES.match(line))


def inert(path: str, kind: str, scripts: Scripts) -> bool:
    if path.startswith(("docs/", ".claude/", "test/resources/fixtures/identity-judgements")):
        return True
    if "/" not in path:
        return path.endswith(".md")
    if path.startswith("scripts/"):
        return os.path.basename(path) not in scripts.live()
    if path.startswith("identity/src/test/"):
        return kind != "e2e"
    if path.startswith("identity/src/main/"):
        return kind == "browsers"
    return False


def moves(files: Files, kind: str, paths: Iterable[str], root: str) -> bool:
    scripts = Scripts(root, files)
    return any(not inert(p, kind, scripts) for p in (line.strip() for line in paths) if p)


def not_a_push_reason(pull_request: str, before: str) -> str:
    """Why a run is no push's (a pull request, or a dispatch with no `before` commit); "" for a push."""
    if pull_request:
        return "a pull request"
    return "not a push (a dispatch)" if before in ("", ZERO) else ""


class EveryRow(Exception):
    """Something the scope cannot judge: every row runs, saying why."""


def green_sha(code: int, stdout: str, stderr: str) -> str:
    """The newest green Main run's commit from `gh run list`'s answer; EveryRow when it cannot be read or there is none."""
    if code != 0:
        raise EveryRow(f"could not read Main's runs ({stderr[:200].rstrip(chr(10))})")
    green = stdout.rstrip("\n")
    if not green:
        raise EveryRow("no green Main run to diff from")
    return green


def require_fetched(fetched: bool, green: str) -> None:
    """EveryRow unless the newest green Main run's commit could be fetched."""
    if not fetched:
        raise EveryRow(f"could not fetch the newest green Main run's commit {green}")


def listed_paths(paths: Sequence[str]) -> str:
    """The first LISTED paths, a line each."""
    return "".join(f"  {p}\n" for p in paths[:LISTED])


class Outputs:
    """--outputs: each row's verdict over what moved since the newest green Main run, into $GITHUB_OUTPUT."""

    def __init__(self, git: tool_git.Git, gh: tool_github.GitHub, env: Mapping[str, str], write: Callable[[str], None], files: Files) -> None:
        self.files = files
        self.git = git
        self.gh = gh
        self.env = env
        self.write = write

    def changed(self, *args: str) -> List[str]:
        done = self.git.call("diff", "--name-only", *args, quiet=True)
        if done.code != 0:
            raise EveryRow(f"could not diff {args[0].replace('refs/tags/', '')}..{args[1]}")
        return [p for p in done.stdout.split("\n") if p]

    def newest_green(self) -> str:
        done = self.gh.call(["run", "list", "--workflow", "main.yml", "--branch", "main", "--status", "success",
                             "--limit", "1", "--json", "headSha", "--jq", ".[0].headSha // empty"], 60, quiet=True)
        green = green_sha(done.code, done.stdout, done.stderr)
        self.have_commit(green)
        return green

    def have_commit(self, green: str) -> None:
        """The commit is here, fetched when the checkout lacks it."""
        # GIT_NO_LAZY_FETCH: the checkout is a blob:none partial clone, so a plain `cat-file -e` of a commit it lacks
        # asks the promisor remote for it, one lazy fetch spawning the next: 60-140 s of the job's ~88 s (2026-10-22).
        # The explicit depth-1 fetch brings the same commit in under a second.
        unlazy = tool_git.Git(self.git.runner, {**self.git.env, "GIT_NO_LAZY_FETCH": "1"}, self.git.root)
        if unlazy.ok("cat-file", "-e", f"{green}^{{commit}}", quiet=True):
            return
        fetched = self.git.ok("fetch", "--no-tags", *self.git.depth_flags(), "--filter=blob:none", "origin", green,
                              timeout=120, quiet=True)
        require_fetched(fetched, green)

    def verdicts(self) -> None:
        not_a_push = not_a_push_reason(self.env.get("PULL_REQUEST", ""), self.env.get("BEFORE", ""))
        if not_a_push:
            raise EveryRow(not_a_push)
        head = self.env["GITHUB_SHA"]
        green = self.newest_green()
        since_green = self.changed(green, head)
        e2e = since_green + list(chain.from_iterable(self.moved_since_deployed(tier, head) for tier in ("web", "worker")))
        print(f"since the newest green Main run ({green}): {len(since_green)} paths")
        print(listed_paths(since_green), end="")
        self.decide(since_green, e2e)

    def moved_since_deployed(self, tier: str, head: str) -> List[str]:
        """A tier still to ship: whatever moved since its deployed marker (deployed-base) builds in `e2e (corpus)`."""
        tag = f"refs/tags/deployed-{tier}"
        fetched = self.git.ok("fetch", "--no-tags", *self.git.depth_flags(), "--filter=blob:none", "origin",
                              f"+{tag}:{tag}", timeout=60, quiet=True)
        return self.changed(tag, head) if fetched else []

    def decide(self, since_green: List[str], e2e: List[str]) -> None:
        for row in ("e2e", "pages", "browsers"):
            self.emit(f"{row}={'true' if moves(self.files, row, e2e if row == 'e2e' else since_green, '.') else 'false'}")

    def run(self) -> int:
        try:
            self.verdicts()
        except EveryRow as why:
            print(f"{why}: every row runs", flush=True)
            self.write("e2e=true\npages=true\nbrowsers=true\n")
        return 0

    def emit(self, line: str) -> None:
        """A row's verdict, on stdout and in the outputs (`| tee -a`)."""
        print(line, flush=True)
        self.write(line + "\n")


def main(argv: Sequence[str], env: Mapping[str, str], files: Files) -> int:
    if not argv or not argv[0]:
        print(f"ci-row-scope.sh: 1: {USAGE}", file=sys.stderr)
        return 1
    if argv[0] == "--outputs":
        if not env.get("GITHUB_SHA"):
            print("ci-row-scope.sh: GITHUB_SHA: parameter null or not set", file=sys.stderr)
            return 1
        runner = tool_process.SubprocessRunner()
        output = env.get("GITHUB_OUTPUT") or "/dev/stdout"
        return Outputs(tool_git.Git(runner, env, "."), tool_github.GitHub(runner, env, files), env, partial(files.append_text, output), files).run()
    if argv[0] not in KINDS:
        print(f"unknown kind '{argv[0]}'", file=sys.stderr)
        return 2
    print("true" if moves(files, argv[0], sys.stdin.read().split("\n"), argv[1] if len(argv) > 1 else ".") else "false")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(machine.environment()), Files.here()))
