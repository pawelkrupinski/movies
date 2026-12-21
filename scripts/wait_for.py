#!/usr/bin/env python3
"""Wait for a line in a file -- the one way an agent waits on its own long run (a slice batch, a local measure, an sbt
suite, a capture). Run it with run_in_background and act on its notification; never a hand-written
`until grep -q ...; do sleep; done` loop in the foreground, which held 2026-10-18's agents in 10-minute polls they
could not leave (the agent-time buckets "poll: slice" / "poll: measure").

  scripts/wait-for <file> --contains <text> [--timeout DURATION]   the file has a line containing <text>
  scripts/wait-for <file> <pattern> [--timeout DURATION]           ... a line matching <pattern> (grep -E)
  scripts/wait-for <file> [--timeout DURATION]                     ... any content at all (`until [ -s f ]`)
    [--poll SECONDS] [--pid PID]

  --contains  a literal text (grep -F) a line must contain; instead of <pattern>
  <pattern>   an extended regex (grep -E) a line of <file> must match; the file may not exist yet
  --timeout   give up after this long: whole seconds, or with a unit, 90s / 30m / 2h (default 2h). Every form is
              bounded, so it is the fix unbounded-poll-guard prints for a background `until grep ...; sleep` loop.
  --poll      seconds between looks (default 5)
  --pid       the process writing the file: once it is gone and nothing matched, stop waiting (it never will)

Prints the first matching line (with no pattern, the file's first line) and exits 0; exits 1 when --pid's process
ended with no match (the file's last 20 lines printed), 2 on a timeout or a usage error.
Tests: scripts/wait_for_test.py."""
from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from typing import Callable, List, Optional, Sequence

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from cli import tool_cli  # noqa: E402
from processes import machine  # noqa: E402
from seams import tool_files  # noqa: E402

TOOL = "wait-for"
UNITS = {"": 1, "s": 1, "m": 60, "h": 3600}
LAST_LINES = 20


def usage() -> str:
    return (__doc__ or "").split("\nTests:")[0] + "\n"


@dataclass
class Wait:
    file: str
    pattern: str = ""
    fixed: str = ""
    timeout: int = 7200
    poll: float = 5.0
    pid: Optional[int] = None

    @property
    def matches_text(self) -> bool:
        """Whether a line is looked for (--contains or a pattern), not just any content."""
        return bool(self.fixed or self.pattern)

    @property
    def what(self) -> str:
        if self.fixed:
            return f"line containing '{self.fixed}'"
        return f"line matching /{self.pattern}/" if self.pattern else "content"


def value(argv: Sequence[str], i: int) -> str:
    if i + 1 >= len(argv):
        raise tool_cli.UsageError(f"{argv[i]} needs a value")
    return argv[i + 1]


def read_flags(wait: Wait, rest: Sequence[str]) -> None:
    raw = {"--timeout": "7200", "--poll": "5", "--pid": ""}
    for i in range(0, len(rest), 2):
        flag = rest[i]
        if flag != "--contains" and flag not in raw:
            raise tool_cli.UsageError(f"unknown argument: {flag}")
        if flag == "--contains":
            wait.fixed = value(rest, i)
        else:
            raw[flag] = value(rest, i)
    if wait.pattern and wait.fixed:
        raise tool_cli.UsageError("give a <pattern> or --contains, not both")
    wait.timeout = seconds(raw["--timeout"])
    wait.poll = number(raw["--poll"])
    wait.pid = process_id(raw["--pid"])


def number(text: str) -> float:
    if not re.fullmatch(r"[0-9]+(\.[0-9]+)?", text):
        raise tool_cli.UsageError(f"--poll needs seconds, not '{text}'")
    return float(text)


def process_id(text: str) -> Optional[int]:
    if text and not text.isdigit():
        raise tool_cli.UsageError(f"--pid needs a process id, not '{text}'")
    return int(text) if text else None


def seconds(text: str) -> int:
    found = re.fullmatch(r"([0-9]+)([smh]?)", text)
    if not found:
        raise tool_cli.UsageError(f"--timeout needs whole seconds or 90s / 30m / 2h, not '{text}'")
    return int(found.group(1)) * UNITS[found.group(2)]


def parse(argv: Sequence[str]) -> Wait:
    if not argv:
        raise tool_cli.UsageError("a file is required")
    wait, rest = Wait(argv[0]), list(argv[1:])
    if rest and rest[0] and not rest[0].startswith("--"):
        wait.pattern = rest.pop(0)
    read_flags(wait, rest)
    return wait


def any_line(files: tool_files.Files, path: str) -> Optional[str]:
    """The file's first line (`until [ -s f ]`), None while it has no content."""
    lines = files.read_text_or(path, "").splitlines()
    return lines[0] if lines else None


def grep_argv(wait: Wait) -> List[str]:
    return ["grep", "-m1", "-F" if wait.fixed else "-E", "--", wait.fixed or wait.pattern, wait.file]


def first_of(code: int, out: str) -> Optional[str]:
    return out.splitlines()[0] if code == 0 and out else None


def grep_line(wait: Wait) -> Optional[str]:
    """The first line grep -F (--contains) or grep -E (the pattern) finds; None while there is none or no file."""
    return first_of(*machine.output(grep_argv(wait)))


def first_match(wait: Wait, files: tool_files.Files) -> Optional[str]:
    """The first line that answers, None when none does yet."""
    return grep_line(wait) if wait.matches_text else any_line(files, wait.file)


def run(wait: Wait, look: Callable[[], Optional[str]], alive: Callable[[int], bool],
        pause: Callable[[float], None], clock: Callable[[], float], tail: Callable[[], str]) -> int:
    started = clock()
    while True:
        line = look()
        if line is not None:
            print(line)
            return 0
        if wait.pid is not None and not alive(wait.pid):
            return ended(wait, look, tail)
        if clock() - started >= wait.timeout:
            print(f"wait-for: no {wait.what} in {wait.file} after {wait.timeout}s", file=sys.stderr)
            return 2
        pause(wait.poll)


def ended(wait: Wait, look: Callable[[], Optional[str]], tail: Callable[[], str]) -> int:
    """The writer is gone: one last look (it may have finished between the two checks), else exit 1 with its tail."""
    line = look()
    if line is not None:
        print(line)
        return 0
    print(f"wait-for: process {wait.pid} ended with no {wait.what} in {wait.file}; its last lines:", file=sys.stderr)
    print(tail(), end="", file=sys.stderr)
    return 1


def last_lines(files: tool_files.Files, path: str) -> str:
    return "".join(f"{row}\n" for row in files.read_text_or(path, "").splitlines()[-LAST_LINES:])


def main(argv: Sequence[str], files: tool_files.Files) -> int:
    if argv and argv[0] in ("-h", "--help"):
        print(usage(), end="")
        return 0
    try:
        wait = parse(argv)
    except tool_cli.UsageError as error:
        print(f"{TOOL}: {error}\n{TOOL}: see {TOOL} --help", file=sys.stderr)
        return 2
    return run(wait, lambda: first_match(wait, files), machine.alive, machine.sleep, machine.monotonic,
               lambda: last_lines(files, wait.file))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], tool_files.Files.here()))
