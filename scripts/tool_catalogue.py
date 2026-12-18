#!/usr/bin/env python3
"""The tool catalogue: docs/tools.md, generated from every tool's own one-line purpose.

A tool is a script under the tool roots (scripts/, .github/scripts/, .github/actions/, infra/bin/, infra/nix/,
infra/test/, data/*/scripts/, the mobile scripts/, tools/), a top-level *.sh, a composite action or a workflow; a
self-test, a test library or a package __init__ is none. Its PURPOSE is one line it carries itself:
  - a `# Purpose: <one line>` comment in its first 40 lines (shell, workflows, and Python without a docstring);
  - a Python module's docstring's first line;
  - a composite action's top-level `description:`;
  - for a NixOS host's file (infra/nix/files/), the first sentence of its leading comment, as it stands.

    python3 scripts/tool_catalogue.py                     # rewrite docs/tools.md
    python3 scripts/tool_catalogue.py --check             # exit 1: a tool without a purpose, or docs/tools.md stale
    python3 scripts/tool_catalogue.py --refresh-agentctl [~/bin]   # rewrite the agentctl callers list from agentctl

The catalogue reads only the repository, so CI and every clone render the same page: agentctl (~/bin, the laptop's)
is read into scripts/tool-catalogue/agentctl-callers.txt by --refresh-agentctl, and each shell tool's migration class
(MIGRATE / KEEP, the 2026-11-22 shell-to-Python analysis) is scripts/tool-catalogue/migration-classes.tsv. Held by
scripts/tool_catalogue_test.py, which runs --check over this repository.
"""

from __future__ import annotations

import argparse
import ast
import os
import re
import sys
from dataclasses import dataclass
from typing import Callable, Dict, Iterable, List, Mapping, Optional, Sequence, Set, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
import tool_catalogue_inputs as inputs  # noqa: E402
from tool_catalogue_inputs import CATALOGUE, DATA_DIR, caller_kind, is_test  # noqa: E402

AGENTCTL_CALLERS = DATA_DIR + "/agentctl-callers.txt"
MIGRATION_CLASSES = DATA_DIR + "/migration-classes.tsv"
ACRONYMS = frozenset({"CI", "OS", "UK", "US", "ID", "IO", "JVM", "API", "URL", "SSH", "DNS", "TLS", "GC"})
HOST_FILES = "infra/nix/files/"  # deployed into the hosts' closures: read, never edited (header_sentence)
PURPOSE_LINE = re.compile(r"^\s*#\s*Purpose:\s*(\S.*?)\s*$")
TOKEN = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.-]*")

# (area, path pattern) -- the first match wins
AREAS: Tuple[Tuple[str, str], ...] = (
    ("Mobile", r"^(android|ios)/|store-screenshots|store-graphics|mobile-|ios-release|android-release|xcuitest"),
    ("Infra and deploy", r"^infra/|^\.github/actions/(mark-grafana|flux)|deploy|gitops|k8s|nix"),
    ("Identity", r"identity|drift|takes|title-trace|venue-replay|recording|label-lookup|judge|slice|convergence"
                 r"|hard-clusters|family|ablation|calibrat|flip|listing.history|stamp-carry|corpus"),
    ("Mirror and data", r"^data/|local-mirror|mongo|prod-|fleet-db|reset-corpus|enrichment|poster|roster|cinema"),
    ("Landing and CI", r"^scripts/(hooks|ci|claude-hooks)/|^\.github/|land|sbt|jvm-gate|gov|fail-before|ratchet"
                       r"|quality|coupling|run-script-tests|floor|stall|ci-|wait-for|agent"),
)
AREA_ORDER = ("Landing and CI", "Identity", "Mirror and data", "Infra and deploy", "Mobile", "Dev")


@dataclass(frozen=True)
class Tool:
    path: str
    purpose: Optional[str]
    area: str
    run_as: str
    callers: str
    self_test: str
    migration: str


def git_files(root: Files, git: tool_git.Git) -> List[str]:
    """The tracked files that exist on disk: read once per run and handed down (`tracked`)."""
    return [p for p in git.text("ls-files").split("\n") if p and root.is_file(p)]


def first_line(root: Files, path: str) -> str:
    try:
        return next(iter(root.lines(path, "replace")), "")
    except OSError:
        return ""


def is_tool(root: Files, path: str) -> bool:
    return inputs.is_tool(path, lambda p: first_line(root, p))


def discover(root: Files, tracked: Sequence[str]) -> List[str]:
    return sorted(p for p in tracked if is_tool(root, p))


def read_text(root: Files, path: str) -> str:
    return root.read_text(path, "replace")


def is_python(root: Files, path: str) -> bool:
    return path.endswith(".py") or ("." not in os.path.basename(path) and "python" in first_line(root, path))


def docstring_line(text: str) -> Optional[str]:
    try:
        doc = ast.get_docstring(ast.parse(text))
    except SyntaxError:
        return None
    line = doc.strip().split("\n")[0].strip() if doc else ""
    return line or None


def first_sentence(text: str, limit: int = 160) -> str:
    sentence = re.split(r"(?<=[a-z0-9)`'\"])\.(?:\s|$)", re.sub(r"\s+", " ", text).strip())[0]
    return sentence if len(sentence) <= limit else sentence[:limit].rsplit(" ", 1)[0]


def block_scalar(lines: List[str]) -> str:
    """The text of a YAML block scalar's indented lines, up to the first line indented less than its first."""
    indent = len(lines[0]) - len(lines[0].lstrip()) if lines else 0
    taken: List[str] = []
    for line in lines:
        if line.strip() and len(line) - len(line.lstrip()) < indent:
            break
        taken.append(line.strip())
    return " ".join(taken)


def action_description(text: str) -> Optional[str]:
    """A composite action's top-level `description:`; a block scalar (`>`, `>-`, `|`) read to its first sentence."""
    lines = text.split("\n")
    for number, line in enumerate(lines):
        match = re.match(r"^description:\s*(.*?)\s*$", line)
        if match:
            return description_value(match.group(1), lines[number + 1:])
    return None


def description_value(value: str, rest: List[str]) -> Optional[str]:
    """A `description:`'s first sentence: its inline value, or the block scalar of the lines after it."""
    if value and value[0] not in ">|":
        return first_sentence(value.strip("'\"")) or None
    return first_sentence(block_scalar(block_body(rest))) or None


def block_body(rest: List[str]) -> List[str]:
    """The lines a block scalar may hold: the empty ones and the indented ones with words."""
    return [l for l in rest if l == "" or (l.strip() and l.startswith((" ", "\t")))]


def purpose_of(root: Files, path: str) -> Optional[str]:
    text = read_text(root, path)
    for line in text.split("\n")[:40]:
        match = PURPOSE_LINE.match(line)
        if match:
            return match.group(1)
    if os.path.basename(path).startswith("action.y"):
        return action_description(text)
    if is_python(root, path) and docstring_line(text):
        return docstring_line(text)
    return header_sentence(text) if path.startswith(HOST_FILES) else None


def header_sentence(text: str) -> Optional[str]:
    """The first sentence of a script's leading comment: what a NixOS host's file says of itself. Its content is part of
    the host's closure, so a line added for the catalogue alone would restage every host that runs it."""
    taken: List[str] = []
    for line in (raw.strip() for raw in text.split("\n")[1:40]):
        words = comment_words(line)
        if ends_header(line, words, bool(taken)):
            break
        if words:
            taken.append(words)
    return calm(first_sentence(" ".join(taken))) if taken else None


def comment_words(line: str) -> Optional[str]:
    """A stripped line's comment words; None: it is no comment. A shellcheck directive says nothing."""
    if not line.startswith("#"):
        return None
    words = line.lstrip("#").strip()
    return "" if words.startswith("shellcheck") else words


def ends_header(line: str, words: Optional[str], started: bool) -> bool:
    """Code before any comment (no header), or past the first words a line that is no comment or a bare `#`."""
    return (words is None and (started or bool(line))) or (started and line == "#")


def shouted(word: str) -> bool:
    letters = re.sub(r"[^A-Za-z]", "", word)
    return (len(letters) > 1 and letters.isupper() and letters not in ACRONYMS
            and not re.search(r"[0-9$_/`.]", word))


def calm(sentence: str) -> str:
    """A header written in capitals for emphasis, in sentence case: words of capitals alone lowered, the rest kept."""
    letters = [c for c in sentence if c.isalpha()]
    if sum(c.isupper() for c in letters) <= len(letters) // 2:
        return sentence
    words = [w.lower() if shouted(w) else w for w in sentence.split(" ")]
    text = " ".join(words)
    return text[:1].upper() + text[1:]


def area_of(path: str) -> str:
    for area, pattern in AREAS:
        if re.search(pattern, path):
            return area
    return "Dev"


def workflow_triggers(text: str) -> List[str]:
    block = re.search(r"^on:\s*\n((?:[ \t]+.*\n|\s*\n)+)", text, re.M)
    if not block:
        return []
    indents = [len(m.group(1)) for m in re.finditer(r"^([ \t]+)[a-z_]+:", block.group(1), re.M)]
    top = min(indents) if indents else 0
    return [m.group(2) for m in re.finditer(r"^([ \t]+)([a-z_]+):", block.group(1), re.M) if len(m.group(1)) == top]


def run_as(root: Files, path: str) -> str:
    if path.startswith(".github/workflows/"):
        return "workflow: " + (", ".join(workflow_triggers(read_text(root, path))) or "-")
    if os.path.basename(path) in ("action.yml", "action.yaml"):
        return "uses: ./" + os.path.dirname(path)
    executable = os.access(os.path.join(root.base, path), os.X_OK)
    if not first_line(root, path).startswith("#!"):
        return "sourced" if not is_python(root, path) else "imported"
    if executable:
        return path
    return ("python3 " if is_python(root, path) else "bash ") + path


def self_test_of(path: str, files: Set[str]) -> str:
    folder, base = os.path.split(path)
    stem = re.sub(r"\.(sh|py)$", "", base)
    names = (stem + "-test.sh", stem + "_test.py", stem.replace("-", "_") + "_test.py", "test_" + stem + ".py")
    for name in names:
        candidate = os.path.join(folder, name)
        if candidate in files:
            return name
    return "-"


def reference_keys(path: str) -> List[str]:
    base = os.path.basename(path)
    if base in ("action.yml", "action.yaml"):
        return [os.path.basename(os.path.dirname(path))]
    keys = [base]
    if base.endswith(".py"):
        keys.append(base[:-3])
    return keys


class CallerIndex:
    """Which repository files name each token, for the caller columns."""

    def __init__(self, root: Files, tracked: Iterable[str], tools: Set[str]) -> None:
        self.tokens: Dict[str, Set[str]] = {}
        self.tools = tools
        for path in tracked:
            if caller_kind(path) is None and path not in tools:
                continue
            for token in set(TOKEN.findall(read_text(root, path))):
                self.tokens.setdefault(token, set()).add(path)

    def callers(self, path: str) -> Set[str]:
        found: Set[str] = set()
        for key in reference_keys(path):
            found |= self.tokens.get(key, set())
        own = os.path.dirname(path) + "/" if os.path.basename(path) in ("action.yml", "action.yaml") else None
        return {c for c in found if c != path and not is_test(c) and not (own and c.startswith(own))}


def of_kind(callers: Set[str], kind: Optional[str]) -> List[str]:
    return [c for c in callers if caller_kind(c) == kind]


def skill_name(caller: str) -> str:
    return "CLAUDE.md" if caller == "CLAUDE.md" else caller.split("/")[2]


def labelled(label: str, names: Sequence[str], more: int = 0) -> str:
    """`<label> a, b` (`+N` past them when `more`), or nothing for no names."""
    return label + " " + ", ".join(names) + (f" +{more}" if more > 0 else "") if names else ""


def callers_text(callers: Set[str], agentctl: bool) -> str:
    workflows = sorted(os.path.basename(c).rsplit(".", 1)[0] for c in of_kind(callers, "wf"))
    tools = len(of_kind(callers, None))
    parts = [labelled("wf", workflows[:3], len(workflows) - 3),
             labelled("hook", sorted(os.path.basename(c) for c in of_kind(callers, "hook"))),
             "agentctl" if agentctl else "",
             labelled("skill", sorted({skill_name(c) for c in of_kind(callers, "skill")})),
             f"{tools} tool{'s' if tools > 1 else ''}" if tools else ""]
    return "; ".join(part for part in parts if part) or "by hand"


def read_lines(files: Files, path: str) -> List[str]:
    if not files.exists(path):
        return []
    return [line for line in files.read_text(path).split("\n") if line.strip() and not line.startswith("#")]


def migration_classes(root: Files) -> Dict[str, str]:
    pairs = (line.split("\t") for line in read_lines(root, MIGRATION_CLASSES))
    return {fields[0]: fields[1] for fields in pairs if len(fields) >= 2}


def migration_of(root: Files, path: str, classes: Dict[str, str]) -> str:
    if path.startswith(".github/") and path.endswith((".yml", ".yaml")):
        return "-"
    if is_python(root, path):
        return "Python"
    return classes.get(path, "-")


def catalogue(root: Files, tracked: Sequence[str]) -> List[Tool]:
    tools = [p for p in tracked if is_tool(root, p)]
    index = CallerIndex(root, tracked, set(tools))
    agentctl = set(read_lines(root, AGENTCTL_CALLERS))
    classes = migration_classes(root)
    present = set(tracked)
    return [Tool(p, purpose_of(root, p), area_of(p), run_as(root, p), callers_text(index.callers(p), p in agentctl),
                 self_test_of(p, present), migration_of(root, p, classes)) for p in sorted(tools)]


def cell(text: str) -> str:
    return text.replace("|", "\\|")


def render(tools: Sequence[Tool]) -> str:
    lines = ["# Tools", "",
             "GENERATED by `python3 scripts/tool_catalogue.py` from each tool's own one-line purpose (a `# Purpose:`",
             "line, a Python docstring's first line, an action's `description:`); edit the tool, then regenerate.",
             "`scripts/tool_catalogue_test.py` fails while a tool has no purpose or this page is stale. Callers: `wf`",
             "workflows, `hook` git hooks, `agentctl` ~/bin (scripts/tool-catalogue/agentctl-callers.txt), `skill`",
             "CLAUDE.md or a .claude skill, `N tools` other tools; `by hand` is none of them. Class: the shell tool's",
             "migration class (MIGRATE / KEEP), `Python` for one already in Python.", ""]
    for area in AREA_ORDER:
        rows = [t for t in tools if t.area == area]
        if not rows:
            continue
        lines += [f"## {area} ({len(rows)})", "", "| Tool | Purpose | Run as | Called by | Self-test | Class |",
                  "|---|---|---|---|---|---|"]
        lines += [f"| `{t.path}` | {cell(t.purpose or '')} | `{cell(t.run_as)}` | {cell(t.callers)} | {t.self_test} "
                  f"| {t.migration} |" for t in rows]
        lines.append("")
    return "\n".join(lines)


def purpose_problems(root: Files, tracked: Sequence[str]) -> List[str]:
    """The tools with no purpose line: nobody regenerates one, so every tree is held to it."""
    return [f"{t.path}: no purpose line (a `# Purpose: <one line>` in its first 40 lines)" for t in catalogue(root, tracked) if not t.purpose]


def problems(root: Files, tracked: Sequence[str]) -> List[str]:
    """purpose_problems and a stale page (`agentctl land` regenerates the page itself, scripts/land-before-queue: the
    pre-push `catalogue` check holds it where nothing does, a hand push)."""
    current = read_text(root, CATALOGUE) if root.exists(CATALOGUE) else ""
    stale = [f"{CATALOGUE} is stale: regenerate it with `python3 scripts/tool_catalogue.py`"] if current != render(catalogue(root, tracked)) else []
    return purpose_problems(root, tracked) + stale


def agentctl_callers(root: Files, tracked: Sequence[str], bin_dir: str, read: Callable[[str], str]) -> List[str]:
    """The tools agentctl's own code names: a path or a basename, whole, in ~/bin/agentctl or ~/bin/lib's Python."""
    text = "\n".join(read(p) for p in agentctl_sources(root, bin_dir))
    return [p for p in discover(root, tracked) if p.startswith(("scripts/", "infra/bin/", ".github/")) and named_in(p, text)]


def named_in(path: str, text: str) -> bool:
    """A tool is named by its path, or by a basename distinctive enough to be its alone (an extension or a dash)."""
    base = os.path.basename(path)
    if base in ("action.yml", "action.yaml"):
        return re.search(r"(?<![\w.-])" + re.escape(os.path.dirname(path)) + r"(?![\w-])", text) is not None
    names = [path] + ([base] if re.search(r"[-._]", base) else [])
    return any(re.search(r"(?<![\w.-])" + re.escape(name) + r"(?![\w-])", text) for name in names)


def agentctl_sources(root: Files, bin_dir: str) -> List[str]:
    library = os.path.join(bin_dir, "lib")
    sources = [os.path.join(bin_dir, "agentctl")] + [p for p in (root.under(library) if root.is_dir(library) else []) if p.endswith(".py")]
    return [s for s in sources if root.is_file(s)]


def write(root: Files, path: str, text: str) -> None:
    root.write_text(path, text)


def main(argv: Sequence[str], runner: tool_process.Runner, env: Mapping[str, str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0] if __doc__ else None)
    parser.add_argument("--root", default=os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--refresh-agentctl", nargs="?", const=os.path.expanduser("~/bin"), metavar="BIN")
    args = parser.parse_args(argv)
    root = Files(LocalDisk(), os.path.abspath(args.root))
    tracked = git_files(root, tool_git.Git(runner, env, root.base))
    if args.refresh_agentctl:
        found = agentctl_callers(root, tracked, args.refresh_agentctl, lambda path: read_text(root, path))
        write(root, AGENTCTL_CALLERS, "# The tools agentctl (~/bin) names: python3 scripts/tool_catalogue.py "
                                      "--refresh-agentctl\n" + "".join(p + "\n" for p in found))
    if args.check:
        found = problems(root, tracked)
        for line in found:
            print("tool-catalogue: " + line, file=sys.stderr)
        return 1 if found else 0
    write(root, CATALOGUE, render(catalogue(root, tracked)))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], tool_process.SubprocessRunner(), machine.environment()))
