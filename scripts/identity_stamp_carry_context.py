"""WHAT THE STAMP CARRY READS AND RUNS (scripts/identity_stamp_carry.py): the seams every part of the family reaches the
machine through -- the files it reads and writes, the git it asks, the gh it uploads and downloads with, the runner of the
children it starts (the stamp maker, pure-move-check), the environment it was started in, and the sleeper a retried
upload waits with -- made ONCE by `main` (the composition root, `Context.here()`) and handed down as one value, so no
function of the family opens a file, spawns a process or reads the environment itself.

The stamp tools' decisions (transfer_refusals, new_carry_rows, stamps_read, country_refusals ...) stay pure; the
functions that read take `ctx` first. Tested over in-memory files and a scripted runner by
scripts/identity_stamp_carry_context_test.py, and black-box by identity_stamp_carry_test.py.

Imported by the family's modules, which identity_stamp_carry.py has put scripts/, scripts/lib and scripts/ci on sys.path for."""
from __future__ import annotations

import io
import os
import sys
from dataclasses import dataclass
from typing import Callable, Mapping, Sequence

from processes import machine, tool_python  # noqa: E402
from pure_move_git import Undecidable  # noqa: E402  (the refusal of a git a proof reads)
from seams import tool_files  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from vcs import tool_github  # noqa: E402


@dataclass(frozen=True)
class Context:
    files: tool_files.Files
    git: tool_git.Git
    github: tool_github.GitHub
    runner: tool_process.Runner
    env: Mapping[str, str]
    sleep: Callable[[float], None]
    python: str  # the interpreter its children run under
    tools: str  # the directory of the sibling tools it starts (identity-stamp-carry, pure_move_check.py)

    @classmethod
    def here(cls) -> "Context":
        """This process's: the real disk, its one subprocess runner, its environment, its clock's sleep."""
        runner, env = tool_git.shared_runner(), machine.environment()
        files = tool_files.Files.here()
        return cls(files, tool_git.Git(runner, env, "."),
                   tool_github.GitHub(runner, env, files, env.get("KINOWO_GH") or "gh"), runner, env, machine.sleep,
                   sys.executable, os.path.dirname(os.path.abspath(__file__)))

    def git_text(self, *args: str, ok: Sequence[int] = (0,)) -> str:
        """git's stdout; Undecidable (a proof cannot be made) when git exits outside `ok`."""
        try:
            return self.git.text(*args, ok=ok)
        except tool_git.Failed as failed:
            raise Undecidable(str(failed)) from failed

    def python_command(self, script: str, *args: str) -> tool_process.Command:
        """`script args` (a tool of `tools`) as an isolated Python child under this interpreter and environment."""
        return tool_process.Command(tool_python.isolated(os.path.join(self.tools, script), *args, python=self.python), self.env)

    def read_text(self, path: str) -> str:
        """The text of the file `path`, as open() reads it (newlines universal); FileNotFoundError when there is none."""
        return io.StringIO(self.files.read_text(path), newline=None).read()

    def text_of(self, path: str) -> str:
        """`read_text`, or "" for no path or no such file."""
        return self.read_text(path) if path and self.files.is_file(path) else ""
