"""THE CHECKOUT scripts/identity_impact_check.py proves the identity test-impact selection in: a detached worktree of
this clone, reset between steps (its ignored build output kept warm), its own scripts/sbt-warm server running the
selection (`identityImpact`) and the identity set's tests, whose JUnit reports say which classes failed.

  Checkout(runner, env, repo, tree, files)
    .prepare(at)                   the tree detached at `at`, clean but for the ignored build output
    .lay_tooling()                 the selection's tooling, as the clone has it, over an older commit (uncommitted)
    .select(base, head, out)       a Selection of base..head (head None: the working tree)
    .area(every)                   {module: classes} the identity set's lines run, of `every`
    .run_classes(log, classes, countries)   the classes that failed (country-scoped with `countries`)

Classes are {module: set of test classes}; flat / minus / within / restricted are their set algebra."""
from __future__ import annotations

import os
import re
import sys
import xml.etree.ElementTree as ET
from dataclasses import dataclass
from typing import Callable, Dict, List, Mapping, Optional, Set, Tuple

import identity_impact  # (scripts/ci and scripts/lib: on the path identity_impact_check.py sets)
import tool_git
import tool_process
from seams.tool_files import Files

Classes = Dict[str, Set[str]]
# identity_impact.py, untyped (scripts/ci is another lane's): the four names this tool reads, typed here
READ_IMPACT: Callable[[Files, str], Tuple[List[str], Classes]] = getattr(identity_impact, "read_impact")
COUNTRIES_OF: Callable[[str, Optional[str], List[str], str, tool_git.GitRepo, Files], List[str]] = getattr(identity_impact, "countries")
PLAN: Callable[..., List[str]] = getattr(identity_impact, "plan")
COUNTRIES: List[str] = getattr(identity_impact, "COUNTRIES")
TOOLING = ["identity-impact.sbt", "project/TestImpact.scala", "project/SameFileEdges.scala",
           "scripts/ci/identity_impact.py"]
SET_LINE = re.compile(r"^identity\s+sbt\s+(.*)$")


def say(msg: str) -> None:
    print(f"identity-impact-check: {msg}", file=sys.stderr, flush=True)


@dataclass(frozen=True)
class Selection:
    why: List[str]  # the reasons identityImpact selected ALL, or none
    chosen: Classes  # what it selected
    every: Classes  # every test class
    countries: List[str]

    def plan_lines(self, set_lines: List[str]) -> List[str]:
        """The sbt lines the identity set runs for this selection: every test narrowed to `every` when it selected ALL."""
        return PLAN(set_lines, self.why, self.chosen, self.countries, every_test=self.every if self.why else None)

    def selected_of(self, area: Classes) -> Classes:
        """The classes of `area` this selection runs: all of them when it selected ALL, else the ones it chose."""
        return area if self.why else within(self.chosen, area)


def required(done: bool, failure: str) -> None:
    """Nothing when `done`, else the failure said: a step that must have worked."""
    if not done:
        raise RuntimeError(failure)


def run_lines(classes: Classes, countries: Optional[List[str]]) -> List[str]:
    """The sbt lines running every class of `classes`, country-scoped with `countries`."""
    return PLAN([f"{m}/testOnly *" for m in classes], [], classes, countries)


def with_unexplained(code: int, failed: Set[str], log: str) -> Set[str]:
    """`failed` -- plus, when the run failed with no failing report, a note naming its log: a failure never goes unsaid."""
    return failed | {f"(the run failed with no failing report: {log})"} if code != 0 and not failed else failed


class Checkout:
    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], repo: str, tree: str, files: Files) -> None:
        self.files = files
        self.runner = runner
        self.env = env
        self.repo = repo
        self.tree = tree

    def git_in(self, root: str, *args: str) -> str:
        done = tool_git.Git(self.runner, self.env, root).call(*args, quiet=True)
        if done.code != 0:
            raise RuntimeError(f"git {' '.join(args)}: {done.stderr.strip()[-2000:]}")
        return done.stdout

    def git(self, *args: str) -> str:
        return self.git_in(self.tree, *args)

    def head(self) -> str:
        return self.git_in(self.repo, "rev-parse", "HEAD").strip()

    def prepare(self, at: str) -> None:
        if not self.files.is_dir(self.tree):
            self.files.make_directories(os.path.dirname(self.tree))
            self.git_in(self.repo, "worktree", "add", "--detach", self.tree, at)
        self.git("reset", "-q", "--hard")
        self.git("clean", "-qfd")  # untracked only: the ignored build output stays, warm
        self.git("checkout", "-q", "--detach", at)

    def lay_tooling(self) -> None:
        for path in TOOLING:
            self.files.copy_file(os.path.join(self.repo, path), os.path.join(self.tree, path))

    def sbt(self, log: str, *commands: str) -> int:
        return self.runner.run(tool_process.Command([os.path.join(self.tree, "scripts", "sbt-warm"), *commands],
                                                    self.env, log=log, cwd=self.tree))

    def set_lines(self) -> List[str]:
        """The identity set's sbt lines, as the clone's local-tests.txt defines them."""
        return set_lines_in(self.files.read_text(os.path.join(self.repo, "scripts", "hooks", "local-tests.txt")).splitlines())

    def select(self, base: str, head: Optional[str], out: str) -> Selection:
        changed = self.git("diff", "--name-only", "--no-renames", base, *([head] if head else [])).split()
        self.files.write_text(out + ".changed", "\n".join(changed) + "\n")
        required(self.sbt(out + ".impact.log", f"identityImpact {out}.changed {out}.impact") == 0,
                 f"identityImpact failed: {out}.impact.log")
        why, chosen = READ_IMPACT(self.files, out + ".impact")
        _, every = READ_IMPACT(self.files, out + ".impact.tests")
        return Selection(why, chosen, every, self.countries(base, head, changed))

    def countries(self, base: str, head: Optional[str], changed: List[str]) -> List[str]:
        repo = tool_git.SubprocessGitRepo(tool_git.Git(self.runner, self.env, self.tree))
        # identity_impact reads the working tree's files (a head of None) relative to the tree: its Files' base is it
        return COUNTRIES_OF(base, head, changed, self.tree, repo, Files(self.files.disk, self.tree))

    def area(self, every: Classes) -> Classes:
        out: Classes = {}
        for line in PLAN(self.set_lines(), [], every, None):
            words = line.split()
            if words and words[0].endswith("/testOnly"):
                out.setdefault(words[0].split("/")[0], set()).update(test_names(words[1:]))
        return out

    def run_classes(self, log: str, classes: Classes, countries: Optional[List[str]] = None) -> Set[str]:
        """Run `classes` (country-scoped with `countries`), the reports cleared first: the classes that failed."""
        reports = os.path.join(self.tree, "target", "test-reports", "unit")
        self.files.remove_tree(reports)
        lines = run_lines(classes, countries)
        if not lines:
            return set()
        rc = self.sbt(log, *lines)
        return with_unexplained(rc, failed_reports(self.files, reports), log)


def set_lines_in(lines: List[str]) -> List[str]:
    """The sbt lines of local-tests.txt's `identity sbt ...` rows."""
    return [m.group(1) for m in (SET_LINE.match(line) for line in lines) if m]


def failed_reports(files: Files, reports: str) -> Set[str]:
    return {name for name in (failed_class(files.read_bytes(f)) for f in report_files(files, reports)) if name is not None}


def report_files(files: Files, reports: str) -> List[str]:
    return [os.path.join(reports, name) for name in (files.list(reports) if files.is_dir(reports) else [])
            if name.startswith("TEST-") and name.endswith(".xml")]


def failed_class(report: bytes) -> Optional[str]:
    """The test class a JUnit report says failed or errored; None when none did, or it does not parse."""
    try:
        root = ET.fromstring(report)
    except ET.ParseError:
        return None
    failing = int(root.get("failures", "0")) + int(root.get("errors", "0")) > 0
    return root.get("name", "") if failing else None


def plan_classes(lines: List[str]) -> Classes:
    """{module: classes} the sbt lines name (`<module>/testOnly A B -- -D...`); a whole `<module>/test` as `*`."""
    out: Classes = {}
    for line in lines:
        words = line.split()
        if words and "/" in words[0]:
            module, task = words[0].split("/", 1)
            if task == "test":
                out.setdefault(module, set()).add("*")
            elif task.startswith("testOnly"):
                out.setdefault(module, set()).update(test_names(words[1:]))
    return out


def test_names(words: List[str]) -> Set[str]:
    """The classes of a testOnly line's words: its sbt options (`--`, `-D...`) aside."""
    return {w for w in words if w != "--" and not w.startswith("-D")}


def flat(classes: Classes) -> Set[str]:
    return {c for cs in classes.values() for c in cs}


def minus(a: Classes, b: Classes) -> Classes:
    out = {m: cs - b.get(m, set()) for m, cs in a.items()}
    return {m: cs for m, cs in out.items() if cs}


def within(a: Classes, b: Classes) -> Classes:
    return {m: cs & b.get(m, set()) for m, cs in a.items() if cs & b.get(m, set())}


def restricted(a: Classes, names: Set[str]) -> Classes:
    return {m: cs & names for m, cs in a.items() if cs & names}
