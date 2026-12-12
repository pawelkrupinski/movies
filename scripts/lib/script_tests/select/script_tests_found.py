"""THE SELF-TESTS scripts/run-script-tests finds, and what each says of itself in its first 40 lines: a `# script-test:
<tag> <why>` keeping it out of the default run, the globs `# script-test-reads:` declares it reads, the width
`# script-test-width: N` it fans out to, and `# script-test-stress:` marking it concurrency-heavy, and the python package `# script-test-requires: <requirements.txt>
<module>` it needs. Files only: no
process, clock or environment."""
from __future__ import annotations

import fnmatch
import os
import re
from dataclasses import dataclass
from typing import Collection, Dict, Iterable, List, Optional, Sequence

HEADER_LINES = 40
PRUNED = ("node_modules", "build", ".build", "target")
TAG = re.compile(r"^#\s*script-test:\s*(.*)$")
READS = re.compile(r"^#\s*script-test-reads:\s*(.*)$")
WIDTH = re.compile(r"^# script-test-width: *([0-9]+)")
SELECTED_WITH = re.compile(r"^#\s*script-test-selected-with:\s*(.*)$")
STRESS = re.compile(r"^#\s*script-test-stress:")
REQUIRES = re.compile(r"^#\s*script-test-requires:\s*(\S+)\s+(\S+)\s*$")


@dataclass(frozen=True)
class Found:
    """A self-test: its path from the root, its tag ("-" for none) and the tag's reason."""
    path: str
    tag: str = "-"
    reason: str = ""

    def row(self) -> str:
        return f"{self.path}\t{self.tag}\t{self.reason}"


def header(path: str, lines: int = HEADER_LINES) -> List[str]:
    """A file's first `lines` lines, without their line ends (none for a file that cannot be read)."""
    out: List[str] = []
    try:
        with open(path, encoding="utf-8", errors="replace") as f:
            for line in f:
                out.append(line.rstrip("\n"))
                if len(out) >= lines:
                    break
    except OSError:
        pass
    return out


def is_self_test(name: str) -> bool:
    return name.endswith("-test.sh") or name.endswith("_test.py")


def stem(name: str) -> str:
    """A name without its extension, `_` read as `-`."""
    return os.path.splitext(name)[0].replace("_", "-")


def tool_beside(name: str, beside: Collection[str]) -> bool:
    """Whether a tool the self-test `name` is named for lies among the names `beside` it: its name less `-test` /
    `_test` (`x-test.sh`: `x`, `x.sh`, `x_y.py` for `x-y-test.sh` alike), or a part of that ending at a `-` / `_`
    (mirror-sync-test.sh: mirror.sh)."""
    words = stem(name)[: -len("-test")].split("-")
    tools = {"-".join(words[:n]) for n in range(1, len(words) + 1)}
    return any(stem(other) in tools for other in beside if other != name)


def really_a_test(name: str, tag: str, beside: Collection[str]) -> bool:
    """Whether a file named as a self-test IS one: its tool lies beside it, or it is not `manual` -- the default run or
    a workflow runs it, where a tool in disguise would show. One that is neither is a TOOL: run-script-tests never runs
    it, and the shell gate holds it (android/scripts/firebase-test.sh, a Test Lab submission tagged `manual not a
    self-test`, was held by neither)."""
    return is_self_test(name) and (tag != "manual" or tool_beside(name, beside))


def under(root: str, top: str) -> Dict[str, List[str]]:
    """Every self-test under `top` (a root, relative to `root`), its directories named in PRUNED passed over: each
    with the names beside it."""
    found: Dict[str, List[str]] = {}
    for directory, dirs, files in os.walk(os.path.join(root, top)):
        dirs[:] = [d for d in dirs if d not in PRUNED]
        relative = os.path.relpath(directory, root)
        for name in files:
            if is_self_test(name) and not os.path.islink(os.path.join(directory, name)):
                found[os.path.join(relative, name)] = files
    return found


def tag_of(lines: Iterable[str]) -> Optional[Found]:
    """The `# script-test: <tag> <why>` a test's first lines declare, as a Found with no path; None for none."""
    for line in lines:
        marker = TAG.match(line)
        if marker:
            text = marker.group(1)
            tag = text.split()[0] if text.split() else ""
            return Found("", tag, text[len(tag):].lstrip()) if tag else Found("")
    return None


def tagged(root: str, path: str) -> Found:
    declared = tag_of(header(os.path.join(root, path)))
    return Found(path, declared.tag, declared.reason) if declared else Found(path)


def discover(root: str, roots: Sequence[str]) -> List[Found]:
    """Every self-test under the roots, sorted as bytes, each with its tag: a tool named as one aside (really_a_test)."""
    paths = {p: beside for top in roots if os.path.isdir(os.path.join(root, top)) for p, beside in under(root, top).items()}
    return tests_only([tagged(root, p) for p in sorted(paths, key=lambda p: p.encode())], paths)


def tests_only(found: Sequence[Found], beside: Dict[str, List[str]]) -> List[Found]:
    """`found` less the tools only named as tests (really_a_test), each read with the names `beside` it."""
    return [f for f in found if really_a_test(os.path.basename(f.path), f.tag, beside[f.path])]


def declared_reads(root: str, paths: Iterable[str], line_shape: "re.Pattern[str]" = READS) -> Dict[str, List[str]]:
    """Each test's declared globs (READS; or the words of another `line_shape` header line), in its first 40 lines; a test
    declaring none has no entry."""
    out: Dict[str, List[str]] = {}
    for path in paths:
        for line in header(os.path.join(root, path)):
            declared = line_shape.match(line)
            if declared:
                out.setdefault(path, []).extend(declared.group(1).split())
    return out


def declared_siblings(root: str, paths: Iterable[str]) -> Dict[str, List[str]]:
    """Each test's `# script-test-selected-with: <test>...` siblings, in its first 40 lines: the halves of one spec split to
    run side by side, selected together so a change selecting either half runs the whole spec, as before the split."""
    return declared_reads(root, paths, SELECTED_WITH)


def declared_width(path: str) -> int:
    """The width a test's `# script-test-width: N` declares, 1 without one."""
    for line in header(path):
        width = WIDTH.match(line)
        if width:
            return max(1, int(width.group(1)))
    return 1


@dataclass(frozen=True)
class Requirement:
    requirements: str  # the pinned requirements file, relative to the root
    module: str


def declared_requirement(path: str) -> Optional[Requirement]:
    """What a test's `# script-test-requires:` line (first 40 lines) names; None for a test without one."""
    for line in header(path):
        declared = REQUIRES.match(line)
        if declared:
            return Requirement(declared.group(1), declared.group(2))
    return None


def concurrency_heavy(path: str) -> bool:
    return any(STRESS.match(line) for line in header(path))


def matches_filter(path: str, filters: Sequence[str]) -> bool:
    """No filters, or one names a directory above `path`, a substring of it, or a glob matching it."""
    if not filters:
        return True
    for given in filters:
        f = given[:-1] if given.endswith("/") else given
        if path == f or path.startswith(f + "/") or f in path or fnmatch.fnmatchcase(path, f):
            return True
    return False


def glob_matches(path: str, glob: str) -> bool:
    """A declared glob matching a path as a shell `case` pattern does: `*` crosses `/`."""
    return fnmatch.fnmatchcase(path, glob)
