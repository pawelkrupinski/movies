#!/usr/bin/env python3
# Purpose: The fan-out lint: a parallel runner in movies' scripts starts only through the governed fan-out (gov-parallel, tool_pool), or its allow row says why
"""THE FAN-OUT LINT (the owner, 2026-11-25: "fix structurally"; a guard so it stays fixed). Load 103 on 18 cores while
`agentctl gov status` said 0 admitted: the mutation tests' `xargs -P 4`, run beside eight others, held no ticket. Every
parallel runner sizes itself through THE GOVERNED FAN-OUT (scripts/jvm-gate width): `scripts/gov-parallel` for
`xargs -P`, `scripts/lib/governor/tool_pool.py` governed_workers for a Python pool, run-script-tests' own pool. This refuses,
in every tool under the roots below:

- an `xargs ... -P N` (or --max-procs) anywhere but scripts/gov-parallel (scripts/gov_parallel.py);
- a ThreadPoolExecutor, ProcessPoolExecutor, multiprocessing pool or pytest `-n auto` that is not sized by
  governed_workers( in its own statement (the same `with`, or the `with governed_workers(...) as width:` just above
  it) -- unless the file has a row in scripts/design-rules/fanout-allow.tsv (`allow<TAB><path><TAB><added YYYY-MM-DD><TAB><why>`, the why a specific `<role>: <why>` (coupling_reasons.py): a network-bound
  pool, a race under test, workers each holding a ticket of their own);
- a shell loop that starts a background job per iteration (`... &` between `do` and `done`) in a file that also
  `wait`s: a hand-rolled pool, to run through scripts/gov-parallel instead;
- an allow row whose file no longer fans out, or names no file (stale: the exception model's presence rule).

  python3 scripts/design-rules/fanout_lint.py [--root DIR]
Exit 0 clean, 1 findings (each `<path>:<line>: <why>`), 2 a malformed allow table."""
from __future__ import annotations

import argparse
import os
import re
import sys
from typing import Dict, List, Optional, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(os.path.dirname(HERE)), "scripts", "ci"), os.path.join(os.path.dirname(HERE), "lib")]
import exemptions  # noqa: E402
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402

ROOTS = ("scripts/", ".github/scripts/", ".github/actions/", "infra/bin/", "infra/nix/files/", "android/scripts/",
         "ios/scripts/")
HELPERS = {"scripts/gov-parallel", "scripts/gov_parallel.py", "scripts/lib/governor/tool_pool.py", "scripts/design-rules/fanout_lint.py",
           "scripts/design-rules/fanout_lint_test.py"}
ALLOW = "scripts/design-rules/fanout-allow.tsv"
XARGS = re.compile(r"\bxargs\b[^|;&]*?(\s-P\s*\S|\s--max-procs)")
POOL = re.compile(r"\b(ThreadPoolExecutor|ProcessPoolExecutor)\(|\bmultiprocessing\b|\s-n\s+auto\b")
GOVERNED = re.compile(r"\bgoverned_workers\(")
BACKGROUND = re.compile(r"(?<![&|>0-9])&\s*(#.*)?$")
WAIT = re.compile(r"(^|[;&(\s])wait(\s|;|$)")
QUOTED = re.compile(r"\'[^\']*\'|\"[^\"]*\"")
DO = re.compile(r"(?:^|[;\s])do(?=$|[;\s])")
DONE = re.compile(r"(?:^|[;\s])done(?=$|[;\s])")
ALLOW_KIND = "allow"
ALLOW_TABLE = exemptions.Table(ALLOW, only_kinds=(ALLOW_KIND,), limited=False)


def tool_files(git: tool_git.Git, files: Files) -> List[str]:
    return [p for p in git.text("ls-files", "--", *ROOTS).splitlines() if files.is_file(os.path.join(git.root, p))]


def read_allow(files: Files, root: str) -> Dict[str, str]:
    """The allow rows' files and whys; a malformed row (date, why, kind) raises ValueError."""
    text = files.read_text_or(os.path.join(root, ALLOW), "")
    if not text:
        return {}
    bad = exemptions.refusals(ALLOW_TABLE, text, {(ALLOW_KIND, key): 1.0 for _, key in exemptions.parse(text)})
    if bad:
        raise ValueError("; ".join(bad))
    return {key: why for (_, key), (_, why) in exemptions.parse(text).items()}


def is_comment(line: str) -> bool:
    return line.lstrip().startswith(("#", "//"))


def logical_lines(text: str) -> List[Tuple[int, str]]:
    """The lines, a shell line continued with a trailing backslash joined to its continuation (`xargs -n1 \\` with `-P 4`
    on the next line is one command), numbered by its first physical line."""
    out: List[Tuple[int, str]] = []
    start = 0
    parts: List[str] = []
    for n, line in enumerate(text.splitlines(), 1):
        start = start if parts else n
        if line.endswith("\\") and (parts or not is_comment(line)):
            parts.append(line[:-1].rstrip())
            continue
        out.append((start, " ".join([*parts, line])))
        parts = []
    if parts:
        out.append((start, " ".join(parts)))
    return out


def code_lines(text: str) -> List[Tuple[int, str]]:
    return [(n, line) for n, line in logical_lines(text) if not is_comment(line)]


XARGS_WHY = "an `xargs -P` fan-out: run it through scripts/gov-parallel --job J -P N"
POOL_WHY = f"a worker pool not sized by governed_workers (scripts/lib/governor/tool_pool.py), nor allowed in {ALLOW}"
BACKGROUND_WHY = (f"a background job per loop iteration, then `wait`: a hand-rolled pool -- run it through "
                  f"scripts/gov-parallel --job J -P N, or say why in {ALLOW}")


def line_fanout(line: str, governed: bool) -> Optional[str]:
    """None when the line starts no fan-out; else "" for a governed one, or why it is not."""
    if XARGS.search(line):
        return XARGS_WHY
    if POOL.search(line):
        return "" if governed else POOL_WHY
    return None


def background_in_loops(lines: List[Tuple[int, str]]) -> List[Tuple[int, str]]:
    """The lines starting a background job inside a loop body (`do` .. `done`), when the file waits for them."""
    if not any(WAIT.search(line) for _, line in lines):
        return []
    found: List[Tuple[int, str]] = []
    depth = 0
    for n, line in lines:
        bare = QUOTED.sub("''", line)  # a `do` inside a quoted `bash -c '...'` opens no loop of this file's
        depth += len(DO.findall(bare)) - len(DONE.findall(bare))
        if depth > 0 and BACKGROUND.search(line):
            found.append((n, BACKGROUND_WHY))
    return found


def governed_in_statement(lines: List[Tuple[int, str]], index: int) -> bool:
    """Whether governed_workers( is in the line's own statement: the same logical line, or the `with ...:` just above."""
    above = lines[index - 1][1] if index else ""
    return bool(GOVERNED.search(lines[index][1])) or (bool(GOVERNED.search(above)) and above.rstrip().endswith(":"))


def file_findings(rel: str, text: str, allowed: bool) -> Tuple[bool, List[str]]:
    """(whether the file fans out, its findings)."""
    lines = code_lines(text)
    seen: List[Tuple[int, Optional[str]]] = [
        (n, line_fanout(line, governed_in_statement(lines, i))) for i, (n, line) in enumerate(lines)]
    seen += background_in_loops(lines) if not rel.endswith((".py", ".js", ".ts")) else []
    fans = sorted((n, why) for n, why in seen if why is not None)
    return bool(fans), [] if allowed else [f"{rel}:{n}: {why}" for n, why in fans if why]


def read_text(files: Files, path: str) -> str:
    try:
        return files.read_text(path)
    except (OSError, UnicodeDecodeError):
        return ""


def findings(files: Files, root: str, paths: List[str], allow: Dict[str, str]) -> List[str]:
    return findings_over({rel: read_text(files, os.path.join(root, rel)) for rel in paths if rel not in HELPERS}, allow)


def findings_over(texts: Dict[str, str], allow: Dict[str, str]) -> List[str]:
    """The lint's findings over each file's text, and a stale allow row for a file that no longer fans out."""
    out: List[str] = []
    fanning: Set[str] = set()
    for rel, text in texts.items():
        fans, found = file_findings(rel, text, rel in allow)
        if fans:
            fanning.add(rel)
        out += found
    out += [f"{ALLOW}: {p}" for p in exemptions.presence_problems(
        {(ALLOW_KIND, rel) for rel in allow}, {(ALLOW_KIND, rel): 1.0 for rel in fanning}, lambda _: True)]
    return out


def main(argv: List[str], files: Files) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--root", default=os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))
    a = ap.parse_args(argv)
    try:
        allow = read_allow(files, a.root)
    except ValueError as e:
        print(f"fanout lint: {e}", file=sys.stderr)
        return 2
    found = findings(files, a.root, tool_files(tool_git.Git.here(a.root), files), allow)
    for line in found:
        print(line)
    if found:
        print(f"fanout lint: {len(found)} ungoverned fan-out(s) (THE GOVERNED FAN-OUT, scripts/design-rules/fanout_lint.py)",
              file=sys.stderr)
        return 1
    print("fanout lint: every fan-out governed")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
