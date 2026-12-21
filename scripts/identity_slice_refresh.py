#!/usr/bin/env python3
"""Re-pin identity slice cases on this checkout's code, in place, keeping each case's expected.tsv.

  scripts/identity-slice-refresh [--recording RUN] <case dir>...

A pinned case (test/resources/fixtures/identity-slices/<dir>, IdentitySliceCasesSpec) holds every answer its listings
read when it was emitted. A resolver change that makes them ask more -- a listing it leaves unmatched asks the
agreement's lookups, a new banner a new search -- fails the case with "lacks answers" though nothing it pins moved.
This re-emits each case (scripts/identity-slice --emit-case) with every listing its expected.tsv names, on the
recording given (default identity-slice's), into a scratch root, then puts the new slice files into the case's own
directory and keeps its expected.tsv as it was: a hand expectation ("not:<film>", "pending:…") survives, the case keeps
its name, and no other case is touched.

The country is the directory name's prefix (de-…, uk-…). A case is left as it was when its re-emit fails, is refused
(the judgements judge none of its listings) or pins its listings as more than one slice (they fall in several
clusters: re-emit them by hand, or with --widen). Exit 1 when
any case was not re-pinned, 2 on a usage error."""
from __future__ import annotations

import io
import os
import re
import sys
from typing import Callable, List, Mapping, Optional, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from processes import machine  # noqa: E402
from cli import tool_cli  # noqa: E402
from seams.tool_files import Files  # noqa: E402
import tool_process  # noqa: E402

TOOL = "identity-slice-refresh"
HERE = os.path.dirname(os.path.abspath(__file__))
PURPOSE = "Re-pin identity slice cases on this checkout's code, in place, keeping each case's expected.tsv"
SLICE_FILES = ("slice.json.gz", "rows.json.gz", "http.jsonl.gz", "filed.json.gz", "filed.source")
# identity-slice names each directory it pinned: "--emit-case: N listing(s) pinned in <path> (…"
PINNED = re.compile(r"^--emit-case: .* pinned in (.*) \(IdentitySliceCasesSpec.*$", re.M)


class LeftAsItWas(Exception):
    """A case not re-pinned: why, said after its directory."""


def usage() -> str:
    """The header as the shell tool's usage_from_header printed it: its Purpose line first."""
    return f"Purpose: {PURPOSE}\n{__doc__}\n"


def say(line: str) -> None:
    print(f"{TOOL}: {line}", file=sys.stderr, flush=True)


def left_unless(done: bool, why: str) -> None:
    """Nothing when `done`, else the case is left as it was, for `why`."""
    if not done:
        raise LeftAsItWas(why)


def key_arguments(keys: List[str]) -> List[str]:
    """`--key K` for each listing key, in order."""
    return [a for key in keys for a in ("--key", key)]


def tail(text: str, lines: int) -> str:
    return "".join(text.splitlines(keepends=True)[-lines:])


def listing_keys(expected: str) -> List[str]:
    """`venue|raw title` of every listing expected.tsv names, once each (a `not:` case names one listing per film it
    must not take); a last line without its newline too. Its fields split as the shell's `read` split them: empty
    ones dropped."""
    keys: List[str] = []
    for line in expected.splitlines()[1:]:
        fields = [f for f in line.split("\t") if f] + ["", ""]
        key = f"{fields[0]}|{fields[1]}"
        if key != "|" and key not in keys:
            keys.append(key)
    return keys


class Refresh:
    def __init__(self, env: Mapping[str, str], runner: tool_process.Runner, files: Files, recording: List[str],
                 scratch: str) -> None:
        self.env, self.runner, self.files, self.recording, self.scratch = env, runner, files, recording, scratch
        self.slice = env.get("IDENTITY_SLICE") or os.path.join(HERE, "identity-slice")

    def case(self, case: str) -> bool:
        """The case re-pinned (True), or said why it was left as it was."""
        try:
            listings = self.repin(case)
        except LeftAsItWas as e:
            say(f"{case}: {e}")
            return False
        say(f"{case}: re-pinned ({listings} listing(s))")
        return True

    def repin(self, case: str) -> int:
        expected = os.path.join(case, "expected.tsv")
        left_unless(self.files.is_file(expected), "no expected.tsv -- not a slice case")
        keys = listing_keys(read(self.files, expected))
        if not keys:
            raise LeftAsItWas("its expected.tsv names no listing")
        name = os.path.basename(case)
        pinned = pinned_directory(self.files, self.emit(name, name.split("-", 1)[0], keys))
        for f in SLICE_FILES:
            self.replace_file(case, pinned, f)
        return len(keys)

    def replace_file(self, case: str, pinned: str, name: str) -> None:
        """The case's `name` replaced by the re-emitted one; dropped when the re-emit has none."""
        self.files.remove(os.path.join(case, name))
        if self.files.is_file(os.path.join(pinned, name)):
            self.files.copy_file(os.path.join(pinned, name), os.path.join(case, name))

    def emit(self, name: str, cc: str, keys: List[str]) -> str:
        """identity-slice's output (stdout and stderr as they came) re-emitting the case's listings into its own
        scratch root; LeftAsItWas when it failed."""
        root = os.path.join(self.scratch, name)
        self.files.make_directories(root)
        log = os.path.join(self.scratch, f"{name}.log")
        argv = [self.slice, cc, *self.recording, *key_arguments(keys), "--emit-case"]
        env = {**self.env, "KINOWO_IDENTITY_SLICE_EMIT_ROOT": root}
        code = self.runner.run(tool_process.Command(argv, env, log=log))
        out = read(self.files, log)
        if code != 0:
            sys.stderr.write(tail(out, 5))
            raise LeftAsItWas("re-emit failed, left as it was")
        return out


def pinned_directory(files: Files, out: str) -> str:
    """The one directory identity-slice says it pinned; LeftAsItWas when it refused, pinned none or several."""
    pinned, refusal, note = reading_of_pins(out, files.is_dir)
    sys.stderr.write(note)
    if refusal:
        raise LeftAsItWas(refusal)
    return pinned


def reading_of_pins(out: str, is_dir: Callable[[str], bool]) -> Tuple[str, str, str]:
    """(the pinned directory, why it is none, what to say on stderr) from identity-slice's output: the first when
    exactly one directory was pinned and exists, else the second; `is_dir` is asked only of that one."""
    pinned = [p for p in PINNED.findall(out) if p]
    # emitCase refuses a slice none of whose listings the judgements judge, and pins nothing
    if not pinned and "--emit-case REFUSED" in out:
        refused = tail("".join(line for line in out.splitlines(keepends=True) if "--emit-case" in line), 5)
        return "", ("identity-slice refused to pin it (the judgements judge none of its listings), left as it was"), refused
    if not pinned:
        return "", "identity-slice pinned nothing, left as it was", ""
    if len(pinned) != 1:
        return "", (f"its listings were pinned as {len(pinned)} slices (they fall in several clusters), "
                    "left as it was"), ""
    if not is_dir(pinned[0]):
        return "", "identity-slice named no pinned directory, left as it was", ""
    return pinned[0], "", ""


def read(files: Files, path: str) -> str:
    """The file's text as open() read it: undecodable bytes replaced, line ends universal."""
    return io.StringIO(files.read_text(path, errors="replace"), newline=None).read()


def parsed(argv: List[str]) -> Optional[Tuple[List[str], List[str]]]:
    """(the --recording words, the case directories); None for --help (printed). tool_cli.Refused on a usage error."""
    recording: List[str] = []
    cases: List[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--recording":
            recording = ["--recording", tool_cli.value_at(argv, i)]
            i += 1
        elif arg in ("-h", "--help"):
            sys.stdout.write(usage())
            return None
        elif arg.startswith("-"):
            raise tool_cli.Refused(f"{TOOL}: unknown option {arg}")
        else:
            cases.append(arg[:-1] if arg.endswith("/") else arg)
        i += 1
    if not cases:
        raise tool_cli.Refused("", with_usage=True)
    return recording, cases


def main(argv: List[str], env: Mapping[str, str], files: Files) -> int:
    code, call = tool_cli.parse_call(TOOL, usage(), lambda: parsed(argv))
    if call is None:
        return code or 0
    recording, cases = call
    with files.scratch(f"{TOOL}.") as scratch:
        refresh = Refresh(env, tool_process.SubprocessRunner(), files, recording, scratch)
        results = [refresh.case(case) for case in cases]
        return 0 if all(results) else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], machine.environment(), Files.here()))
