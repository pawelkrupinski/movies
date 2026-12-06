"""THE CHECK'S TOOLKIT: what every Python check of the pre-push hook runs over -- `Check` (the checked tree, the hook's
lines, the run's state: `scripts/pre_push.py <hook> --check <name> <state>`, pre_push_checks.Processes), its command and
tool helpers, the output slicers, `worst`, the `Light` check type and the state's JSON. The checks themselves: pre_push_light,
pre_push_scripttests, pre_push_sbt, pre_push_area, pre_push_heavy; their names: pre_push_registry."""
from __future__ import annotations

import json
import re
from dataclasses import dataclass
from typing import Dict, Iterable, List, Mapping, MutableMapping, Optional, Protocol, Sequence, Union

from processes import machine
from pre_push_hook.plan import pre_push_modes as modes
from processes import tool_python
from pre_push_hook.plan.pre_push_repo import Repo, Say, into

Value = Union[str, List[str]]
PYTHON_FIX = "install Python 3 (brew install python)"
NODE_FIX = "install Node.js (brew install node)"
STDERR = 2


@dataclass
class Check:
    """One check's run: the checked tree (`repo`, its cwd), the hook's lines, the run's state, where the hook is."""
    repo: Repo
    say: Say
    state: Mapping[str, Value]
    hook: str

    # ── the run's state ──
    def text(self, name: str) -> str:
        value = self.state.get(name, "")
        return value if isinstance(value, str) else " ".join(value)

    def changed(self) -> List[str]:
        return [p for p in self.text("changed").split("\n") if p]

    def ranges(self) -> List[str]:
        value = self.state.get("ranges", [])
        return list(value) if isinstance(value, list) else value.split()

    def range_args(self) -> List[str]:
        return [w for r in self.ranges() for w in ("--range", r)]

    def tmp(self, name: str) -> str:
        return f"{self.text('tmp')}/{name}"

    def scripts(self) -> str:
        """The hook's own scripts/ (`$(dirname "${BASH_SOURCE[0]}")/..`)."""
        return f"{self.hook.rsplit('/', 1)[0]}/.."

    # ── tools ──
    def found(self, tool: str) -> bool:
        return machine.output(["sh", "-c", 'command -v "$1"', "sh", tool], env=self.repo.env)[0] == 0

    def missing(self, check: str, tool: str, fix: str) -> int:
        """A MISSING LOCAL TOOL: the check fails, saying how to fix it."""
        self.say.warn(f"{tool} not found: the {check} check cannot run, so the push is BLOCKED (never skipped). Fix: "
                      f"{fix} -- then push again (or PREPUSH_SKIP={check}, named in your report).")
        return 1

    def need(self, check: str, tool: str, fix: str) -> bool:
        return self.found(tool) or self.missing(check, tool, fix) == 0

    # ── commands ──
    def run(self, argv: Sequence[str], out: machine.Sink = None, env: Optional[Mapping[str, str]] = None) -> int:
        """A command's status, its stdout ours (or `out`: STDERR, `>&2`), its stderr ours."""
        self.say.flush()
        return machine.status(argv, self.repo.cwd, self.env_with(env), out=out)

    def logged(self, argv: Sequence[str], log: str, env: Optional[Mapping[str, str]] = None) -> int:
        """A command's status, its stdout and stderr into `log` (`> log 2>&1`)."""
        return machine.status(into(log, argv), self.repo.cwd, self.env_with(env))

    def env_with(self, extra: Optional[Mapping[str, str]]) -> MutableMapping[str, str]:
        return dict(self.repo.env, **(extra or {}))

    def log_text(self, log: str) -> List[str]:
        text = self.repo.files.read_text_or(log, "")
        return text[:-1].split("\n") if text.endswith("\n") else text.split("\n") if text else []

    def shown(self, lines: Sequence[str]) -> None:
        self.say.raw("".join(line + "\n" for line in lines))

    def printed(self, lines: Sequence[str]) -> None:
        """Lines on stdout (`shown`'s go to stderr)."""
        self.say.raw("".join(line + "\n" for line in lines), to_err=False)

    def both(self, argv: Sequence[str]) -> "tuple[int, str, str]":
        return machine.both(argv, self.repo.cwd, self.repo.env)

    def answer(self, argv: Sequence[str]) -> "tuple[int, str]":
        """(status, stdout) of a command, its stderr ours."""
        return machine.captured(argv, cwd=self.repo.cwd, env=self.repo.env)

    def holds(self, test: str, path: str) -> bool:
        """`test <test> <path>` at the tree (-x: executable, -f: a file)."""
        return machine.output(["test", test, path], cwd=self.repo.cwd)[0] == 0

    def quietly(self, argv: Sequence[str]) -> int:
        return machine.status(argv, out=machine.QUIET, err=machine.QUIET)

    def temporary_directory(self, template: str) -> str:
        """A new directory `mktemp -d` makes of `template`, "" when it cannot."""
        made, out = machine.output(["mktemp", "-d", template], env=self.repo.env)
        return out.strip() if made == 0 else ""

    def shell_paths(self) -> List[str]:
        checkout = modes.Checkout(self.repo.files, self.hook.rsplit("/", 1)[0], self.repo.env, self.selection_run)
        return modes.answer(checkout, "--shell-paths", [], self.text("changed") + "\n")[1].split("\n")

    def selection_run(self, argv: Sequence[str], text: str) -> "tuple[int, str]":
        return machine.output(argv, text, cwd=self.repo.cwd, env=self.repo.env)

    def warnings(self, path: str, cwd: str) -> int:
        out = machine.output(["shellcheck", "-S", "warning", "-f", "gcc", path], cwd=cwd, env=self.repo.env)[1]
        return out.count("\n")

    def bounded(self, seconds: str, argv: Sequence[str], out: machine.Sink = None) -> "tuple[int, str]":
        lib = f"{self.scripts()}/lib/processes/tool_bounded.py"
        return machine.run(tool_python.isolated(lib, seconds, *argv),
                           machine.Ran(self.repo.cwd, self.repo.env, out, machine.QUIET))

    def common_dir(self) -> str:
        return self.repo.git_out("rev-parse", "--path-format=absolute", "--git-common-dir").strip()


def tail(lines: Sequence[str], n: int) -> List[str]:
    return list(lines[-n:]) if n else []


def from_to_end(lines: Sequence[str], start: "re.Pattern[str]") -> List[str]:
    """sed -n '/start/,$p'."""
    for i, line in enumerate(lines):
        if start.search(line):
            return list(lines[i:])
    return []


def with_following(lines: Sequence[str], start: "re.Pattern[str]", following: int) -> List[str]:
    """sed -n '/start/,+N p': each matching line and the N after it."""
    shown: List[str] = []
    left = -1
    for line in lines:
        if left >= 0:
            shown.append(line)
            left -= 1
        elif start.search(line):
            shown.append(line)
            left = following - 1
    return shown


def worst(codes: Iterable[int]) -> int:
    """1 when any of `codes` is nonzero, every one of them run: a check's sub-steps all report, never the first failure
    alone (2026-12-03: pyright failed first and the design-ratchet rise behind it surfaced only on ci-runner)."""
    return 1 if any([code != 0 for code in codes]) else 0



class Light(Protocol):
    """A light check: its status over the run's `Check` (0 passes), its lines said as it goes."""

    def __call__(self, c: Check, /) -> int: ...



def state_of(text: str) -> Dict[str, Value]:
    """The run's state, as pre_push_checks.Processes wrote it: a JSON object of strings and lists of strings."""
    loaded: Dict[str, Value] = json.loads(text)
    return loaded
