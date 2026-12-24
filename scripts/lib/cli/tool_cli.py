"""THE COMMAND LINE CONVENTIONS the Python tools share (scripts/lib; tool-conventions.sh's `die` and usage exits): a
usage error exits 64 (EX_USAGE) with its line on stderr, and a tool's `main` is one call of `run_main`. A tool ported
from the shell keeps the shell's usage exit, 2 (tool-conventions.sh's usage_error): `usage_failed`. A tool that
cleans up on the way out (a shell tool's EXIT trap) raises `Interrupted` on INT and TERM (`raise_on_signals`) and ends
with 128 + the signal, as a shell does.

  read_options(o, argv, usage, word)  `o` with each word read into it by `word(o, argv, i)` (the index of the last
                                 word it took); None when -h/--help asked for the usage, printed
  value_at(argv, i)              the value of the flag at argv[i], a UsageError when it has none
  minutes(flag, value)           a whole number of minutes, a UsageError otherwise
  Refused(line, with_usage)      a command line refused as a shell tool refused it (`echo line >&2; usage >&2; exit 2`):
                                 `refused(r, usage)` prints it and gives the exit, 2
  say_as(tool)                   the tool's `say(line)`: `tool: line` on stderr, flushed
  help_asked(argv, tool_file)    whether argv is -h / --help, the tool's header printed as the usage
  read_or_help(tool, doc, read, argv, refused)  the hand-written usage protocol: `read(argv)` is the options, None for
                                 --help (the doc's body printed, exit 0) or raises `refused` (`tool: error`, exit 2)
  doc_or_exit(doc, read, argv)   (the options, None) to go on; (None, exit) for -h/--help (the doc printed, 0) or
                                 a command line `read` refuses with None (the doc on stderr, 2)
  header_usage(path)             a tool's header comment as its usage, as tool-conventions.sh's usage_from_header
                                 prints a shell tool's: from line 2 to the first line that is no comment"""
from __future__ import annotations

import os
import signal
import sys
from types import FrameType
from typing import Callable, List, Optional, Sequence, Tuple, Type, TypeVar

from seams.tool_files import Files

EX_USAGE = 64
T = TypeVar("T")


def header_usage(files: Files, path: str) -> str:
    return usage_of(files.read_text(path))


def usage_of(source: str) -> str:
    """The tool's header comment (the `#` lines after its shebang) as its usage text, the comment marker dropped."""
    lines = source.splitlines()[1:]
    header = lines[: next((i for i, line in enumerate(lines) if not line.startswith("#")), len(lines))]
    text = [line[2:] if line.startswith("# ") else line[1:] for line in header]
    return "\n".join(text[1:] if text and text[0] == "" else text) + "\n"


def help_asked(argv: Sequence[str], tool_file: str, files: Files) -> bool:
    """Whether the command line is -h or --help as its first word: the tool's header comment printed as its usage."""
    asked = argv[:1] in (["-h"], ["--help"])
    if asked:
        sys.stdout.write(header_usage(files, os.path.abspath(tool_file)))
    return asked


def read_or_help(
    tool: str, doc: Optional[str], read: Callable[[Sequence[str]], Optional[T]], argv: Sequence[str],
    refused: Tuple[Type[Exception], ...],
) -> Tuple[Optional[T], Optional[int]]:
    """(the options, None) to go on; (None, exit) when the command line was refused (2, its error on stderr) or asked for
    --help (0, the docstring's body after its first paragraph printed)."""
    try:
        options = read(argv)
    except refused as e:
        print(f"{tool}: {e}", file=sys.stderr)
        return None, 2
    if options is None:
        print((doc or "").split("\n\n", 1)[1])
        return None, 0
    return options, None


def doc_or_exit(doc: Optional[str], read: Callable[[List[str]], Optional[T]],
                argv: List[str]) -> Tuple[Optional[T], Optional[int]]:
    """(the options, None) to go on; (None, 0) for -h/--help, the whole docstring printed; (None, 2) for a command line
    `read` gives None for, the docstring on stderr."""
    if argv[:1] in (["-h"], ["--help"]):
        print(doc)
        return None, 0
    options = read(argv)
    if options is None:
        print(doc, file=sys.stderr)
        return None, 2
    return options, None


def say_as(tool: str) -> Callable[[str], None]:
    """`say(line)` for `tool`: `<tool>: <line>` on stderr, flushed at once (a progress line, never the tool's output)."""
    def say(line: str) -> None:
        print(f"{tool}: {line}", file=sys.stderr, flush=True)
    return say


class UsageError(Exception):
    """A command line the tool does not take: its message is the usage line (or why), and the exit is 64."""


def run_main(tool: Callable[[], int]) -> int:
    try:
        return tool()
    except UsageError as e:
        print(e, file=sys.stderr)
        return EX_USAGE


def usage_failed(tool: str, error: UsageError) -> int:
    print(f"{tool}: {error}\n{tool}: see {tool} --help", file=sys.stderr)
    return 2


def parse_call(tool: str, usage: str, parse: Callable[[], Optional[T]]) -> Tuple[Optional[int], Optional[T]]:
    """(the exit, None) for a command line that ends here -- usage asked for (`parse` gives None), refused or wrong --
    else (None, what `parse` read)."""
    try:
        parsed = parse()
    except UsageError as error:
        return usage_failed(tool, error), None
    except Refused as refusal:
        return refused(refusal, usage), None
    return (0, None) if parsed is None else (None, parsed)


def read_options(o: T, argv: List[str], usage: str, word: Callable[[T, List[str], int], int]) -> Optional[T]:
    i = 0
    while i < len(argv):
        if argv[i] in ("-h", "--help"):
            print(usage, end="")
            return None
        i = word(o, argv, i) + 1
    return o


def value_at(argv: List[str], i: int) -> str:
    if i + 1 >= len(argv):
        raise UsageError(f"{argv[i]} needs a value")
    return argv[i + 1]


def minutes(flag: str, value: str) -> int:
    if not value.isdigit():
        raise UsageError(f"{flag} takes minutes, not {value}")
    return int(value)


class Refused(Exception):
    """A command line refused: its line (none: "") on stderr, then the usage when `with_usage`; the exit 2."""

    def __init__(self, line: str, with_usage: bool = False) -> None:
        super().__init__(line)
        self.line, self.with_usage = line, with_usage


def refused(refusal: Refused, usage: str) -> int:
    sys.stderr.write((refusal.line + "\n" if refusal.line else "") + (usage if refusal.with_usage else ""))
    return 2


class Interrupted(BaseException):
    """INT or TERM: the clean-up run on the way out, as a shell tool's EXIT trap did; the exit 128 + `signum`."""

    def __init__(self, signum: int) -> None:
        super().__init__(signum)
        self.signum = signum


def interrupted(signum: int, _frame: Optional[FrameType]) -> None:
    raise Interrupted(signum)


def raise_on_signals() -> None:
    """INT and TERM raise Interrupted from here on."""
    for sig in (signal.SIGINT, signal.SIGTERM):
        signal.signal(sig, interrupted)
