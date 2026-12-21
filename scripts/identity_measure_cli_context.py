"""What every part of identity-measure (scripts/identity_measure_cli.py) shares: the options, the measurement's state
(the commit, base and countries it measures, the branch and run it made), gh and git bounded through the injected
runner, the sleeper and the clocks, the shared cache's paths, and the classification by scripts/identity_measure.py."""
from __future__ import annotations

import os
import sys
from dataclasses import dataclass
from typing import List, Mapping, NamedTuple, Optional, Sequence

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from cli import tool_cli  # noqa: E402
from vcs import tool_dispatch  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from processes import tool_python  # noqa: E402
from seams import tool_files  # noqa: E402
from processes import tool_shell  # noqa: E402
from identity_measure_cli_options import Options  # noqa: E402

TOOL = "identity-measure"
JUDGEMENTS = "test/resources/fixtures/identity-judgements.tsv"
# A takes row's job is named `leg (<country>) / takes (<country>)` (the reusable leg's job inside the leg's matrix
# job; `<country> / takes` before it): takes_country is the country of a takes row's name, nothing for any other job.
TAKES_ROW_JQ = 'def takes_country: capture("^(leg \\\\()?(?<country>[a-z-]+)\\\\)? / takes( \\\\([a-z-]+\\\\))?$").country;'


class Die(Exception):
    """The measurement could not be made: said, exit 2."""


class Exit(BaseException):
    """The tool ends here with this status, its clean-up run."""

    def __init__(self, code: int) -> None:
        super().__init__(code)
        self.code = code


def exit_code(e: BaseException) -> int:
    """The status an expected end gives: a Die's 2, an Exit's own, else (INT or TERM) 130."""
    if isinstance(e, Die):
        return 2
    if isinstance(e, Exit):
        return e.code
    return 130


say = tool_cli.say_as(TOOL)


def csv_and(a: str, b: str) -> str:
    """a ∩ b, in a's order."""
    theirs = b.split(",")
    return ",".join(cc for cc in a.split(",") if cc and cc in theirs)


class Knobs(NamedTuple):
    """What the environment sets for one measurement: the gh timeout (seconds), the poll interval (seconds), the gh
    binary, the git remote and the identity cache directory."""
    gh_timeout: float
    poll: int
    gh: str
    remote: str
    cache: str


def knobs_of(env: Mapping[str, str]) -> Knobs:
    return Knobs(float(env.get("IDENTITY_MEASURE_GH_TIMEOUT") or 90), int(env.get("IDENTITY_MEASURE_POLL") or 30),
                 env.get("KINOWO_GH") or "gh", env.get("IDENTITY_MEASURE_REMOTE") or "origin",
                 env.get("KINOWO_IDENTITY_CACHE") or os.path.join(env.get("HOME", ""), ".cache", "kinowo-identity"))


@dataclass
class State:
    commit: str = ""
    base: str = ""
    recording: str = ""
    countries: str = ""
    named: str = ""  # the countries named (or narrowed to), as the workflow's takes-countries; empty: every leg
    branch: str = ""
    push: str = ""
    measured_run: str = ""
    finished: bool = False
    keep: bool = False
    convergence_run: str = ""
    convergence_done: bool = False
    collected_table: str = ""
    collected_judgements: str = ""


class Context:
    def __init__(self, o: Options, env: Mapping[str, str], runner: tool_process.Runner, scratch: str,
                 clock: tool_dispatch.Clock, files: tool_files.Files) -> None:
        self.o, self.env, self.runner, self.scratch, self.clock = o, env, runner, scratch, clock
        self.files = files
        knobs = knobs_of(env)
        self.gh_timeout, self.poll, self.remote, self.cache = knobs.gh_timeout, knobs.poll, knobs.remote, knobs.cache
        self.github = tool_github.GitHub(runner, env, files, knobs.gh)
        self.git = tool_git.Git(runner, env, os.getcwd())
        self.state = State(recording=o.recording)
        self.scratches = 0

    def gh(self, args: Sequence[str], timeout: Optional[float] = None, quiet: bool = False) -> Optional[str]:
        return self.github.read(args, timeout or self.gh_timeout, quiet)

    def sleep(self, seconds: int) -> None:
        """The `sleep` command, as the shell tool slept (a test stands one in on PATH)."""
        self.runner.run(tool_process.Command(["sleep", str(seconds)], self.env))

    def measured(self, run: str, *parts: str) -> str:
        return os.path.join(self.cache, "measure", run, *parts)

    def scratch_dir(self) -> str:
        self.scratches += 1
        path = os.path.join(self.scratch, str(self.scratches))
        self.files.make_directories(path)
        return path

    def oneline(self, commit: str) -> str:
        return (self.git.out("log", "--oneline", "-1", commit) or "").rstrip("\n")

    def say_commit_and_base(self) -> None:
        say(f"commit {self.oneline(self.state.commit)}")
        say(f"base   {self.oneline(self.state.base)}")

    def identity(self, command: str, args: Sequence[str]) -> tool_process.Captured:
        """A command of scripts/identity-tools: its stdout the answer, its stderr passed on."""
        return tool_shell.identity_capture(self.runner, self.env, TOOL, command, args)

    def bash(self, script: str) -> tool_process.Captured:
        """`$(script)` in a bash of its own, scripts/jvm-gate and scripts/identity-tools there as IDENTITY_GATE and IDENTITY_TOOLS."""
        env = {**self.env, "IDENTITY_GATE": os.path.join(tool_shell.ROOT, "scripts/jvm-gate"),
               "IDENTITY_TOOLS": os.path.join(tool_shell.ROOT, tool_shell.IDENTITY_TOOLS)}
        return tool_process.capture_loudly(self.runner, tool_process.Command(["bash", "-c", script], env))

    def conventions(self, command: str, args: Sequence[str]) -> tool_process.Captured:
        """A command of scripts/tool-conventions: its stdout the answer, its stderr passed on."""
        return tool_shell.tool_capture(self.runner, self.env, tool_shell.CONVENTIONS, command, args)

    def judgements_into(self, commit: str, path: str) -> bool:
        """The commit's judgements into `path`, else the remote main's (said)."""
        if self.show_into(f"{commit}:{JUDGEMENTS}", path):
            return True
        say(f"{commit} holds no identity-judgements.tsv: classifying with {self.remote}/main's")
        return self.show_into(f"{self.remote}/main:{JUDGEMENTS}", path)

    def show_into(self, spec: str, path: str) -> bool:
        text = self.git.out("show", spec, quiet=True)
        if text is None:
            return False
        self.files.write_text(path, text)
        return True

    def classify(self, directory: str, judgements: str, rows: str, table: str, more: List[str]) -> int:
        """scripts/identity_measure.py over the takes in `directory`: its table on stdout and in `table`; its verdict."""
        argv = tool_python.isolated(os.path.join(HERE, "identity_measure.py"), directory, "--judgements", judgements,
                                    "--countries", self.state.countries, "--rows", rows, *more,
                                    *(["--json"] if self.o.json else []))
        done = self.runner.capture(tool_process.Command(argv, self.env))
        sys.stdout.write(done.stdout)
        sys.stdout.flush()
        sys.stderr.write(done.stderr)
        self.files.write_text(table, done.stdout)
        return done.code
