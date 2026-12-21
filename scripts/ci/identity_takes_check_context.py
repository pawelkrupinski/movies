"""What every part of the identity takes check reads (identity_takes_check.py): the row's country, out dir, head and
checkout, its environment and settings, its collaborators (runner, gh, git, clock, sleep), and the one way it speaks --
a line to stdout, to stderr, or to stdout and the verdict (and the step summary) at once, as `| tee -a` does."""
from __future__ import annotations

import os
import sys
import time
from dataclasses import dataclass
from typing import Callable, Dict, List, Mapping, Optional

from identity_tooling.ci import identity_jvm
import tool_git
from seams import tool_files
from vcs import tool_github
import tool_process

IDENTITY_SBT = identity_jvm.SBT


class Stop(Exception):
    """The check ends here with `code` (2: no verdict)."""

    def __init__(self, code: int) -> None:
        super().__init__(code)
        self.code = code


@dataclass
class Context:
    cc: str
    out: str                  # absolute
    here: str                 # the checkout the row replays in (the working directory)
    head: str
    env: Mapping[str, str]
    temp: str                 # RUNNER_TEMP, or a directory of this run's own
    runner: tool_process.Runner
    gh: tool_github.GitHub
    git: tool_git.Git
    files: tool_files.Files
    clock: Callable[[], float] = time.time
    sleep: Callable[[float], None] = time.sleep
    mark: float = 0.0         # where the phase being timed began (the shell's SECONDS=0)

    def setting(self, name: str, default: str) -> str:
        """`${NAME:-default}`."""
        return self.env.get(name) or default

    def seconds(self, name: str, default: str) -> float:
        return float(self.setting(name, default))

    @property
    def label(self) -> str:
        return f"identity takes ({self.cc})"

    def say(self, line: str) -> None:
        sys.stdout.write(line + "\n")
        sys.stdout.flush()

    def note(self, stderr: str) -> None:
        """Say what a command printed on stderr, when it printed anything."""
        if stderr:
            self.warn(stderr.rstrip("\n"))

    def warn(self, line: str) -> None:
        sys.stderr.write(line + "\n")
        sys.stderr.flush()

    def tee(self, line: str, *files: str) -> None:
        """The line to stdout and appended to each file (the verdict, the step summary)."""
        self.say(line)
        for path in files:
            self.files.append_text(path, line + "\n")

    def verdict(self, line: str, summary: bool = False) -> None:
        """`| tee -a verdict.txt [$GITHUB_STEP_SUMMARY]`."""
        extra = [self.env["GITHUB_STEP_SUMMARY"]] if summary and self.env.get("GITHUB_STEP_SUMMARY") else []
        self.tee(line, self.path("verdict.txt"), *extra)

    def fail(self, line: str) -> Stop:
        """`echo line | tee verdict.txt; exit 2`: the verdict replaced by why there is none."""
        self.say(line)
        self.files.write_text(self.path("verdict.txt"), line + "\n")
        return Stop(2)

    def path(self, *parts: str) -> str:
        return os.path.join(self.out, *parts)

    def fixtures(self, *parts: str) -> str:
        return os.path.join(self.here, "test/resources/fixtures", *parts)

    def restart(self) -> None:
        self.mark = self.clock()

    def elapsed(self) -> int:
        return int(self.clock() - self.mark)

    def timing(self, phase: str, how: str, seconds: Optional[int] = None) -> None:
        """A row of <out>/timings.tsv: the phase, its seconds (since `restart`, unless given), how it was had."""
        took = self.elapsed() if seconds is None else seconds
        self.files.append_text(self.path("timings.tsv"), f"{phase}\t{took}\t{how}\n")

    def sbt(self, *words: str) -> List[str]:
        return [*IDENTITY_SBT, *words]

    def with_env(self, extra: Dict[str, str]) -> Dict[str, str]:
        return {**self.env, **extra}


def nonempty(files: tool_files.Files, path: str) -> bool:
    return files.is_file(path) and files.size(path) > 0


def temp_directory(env: Mapping[str, str], own_temp: str) -> str:
    """Actions' RUNNER_TEMP, else the run's own."""
    return env.get("RUNNER_TEMP") or own_temp


def head_sha(env: Mapping[str, str], git: tool_git.Git) -> str:
    """The commit under test: Actions' GITHUB_SHA, else the checkout's HEAD."""
    return env.get("GITHUB_SHA") or (git.out("rev-parse", "HEAD") or "").strip()


def live(cc: str, out: str, env: Mapping[str, str], own_temp: str, files: tool_files.Files) -> Context:
    """The check's Context over the real runner, gh and git in the working directory; `own_temp` is the temp directory
    of this run's own, used when Actions gave none."""
    runner = tool_process.SubprocessRunner()
    git = tool_git.Git(runner, env, os.getcwd())
    head = head_sha(env, git)
    return Context(cc=cc, out=out, here=os.getcwd(), head=head, env=env, temp=temp_directory(env, own_temp),
                   runner=runner, gh=tool_github.GitHub(runner, env, files), git=git, files=files)
