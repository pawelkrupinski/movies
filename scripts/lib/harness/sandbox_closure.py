"""THE SANDBOX CLOSURE (scripts/lib): a self-test that runs a tool from a scratch tree copies the tool AND everything it
imports -- the `scripts/lib` adapters (`tool_git`, `tool_process`, `tool_files`...) a tool takes since the design rules
injected its effects -- never the tool alone. The closure is read from the tools' own `import` lines (`ast`), through
`Files`, so a new import is copied by itself and a test lists only the tools it runs.

  closure(files, root, tools) -> [relative path]     the tools and every repository module they import, transitively
  copy(files, root, dest, tools) -> [relative path]  the same files written under `dest` at the same relative paths,
                                                     a script with a shebang executable

A module is found as `<name>.py` beside the importer or in the directories every tool imports from (SEARCH), a dotted
one (`from vcs import tool_github`, `vcs.tool_github`) as `vcs/tool_github.py` below them; a name
that is no file of the repository (the standard library, a third party) is no dependency. A test file is never one. A tool is read as Python when its name says so or its shebang does."""
from __future__ import annotations

import ast
import os
from typing import Callable, Iterable, List, Protocol, Set


class Tree(Protocol):
    """What the closure reads of a checkout: tool_files.Files, or an in-memory one."""

    def read_text(self, path: str) -> str: ...

    def is_file(self, path: str) -> bool: ...

    def copy_script(self, source: str, target: str) -> None: ...

RUNS = "# sandbox-runs:"  # a file naming the commands it runs (no import reaches them): `# sandbox-runs: scripts/jvm-gate ...`

LIBRARY = "vendor/ratchets"  # the vendored shared library: its modules, their packages' `__init__.py` and its default tables go with them
SEARCH = ("scripts/lib", "scripts/ci", "scripts", "scripts/design-rules", "scripts/ratchets_lib", f"{LIBRARY}/python")
LIBRARY_DEFAULTS = {"rules_table.py": f"{LIBRARY}/defaults/design-rules.defaults.tsv"}  # a library module -> the data file it reads


def imported_names(source: str) -> Set[str]:
    """The module names a Python source imports, dotted as written (`import a.b`: a.b; `from c import d`: c and c.d,
    the name a module or a member of one)."""
    names: Set[str] = set()
    for node in ast.walk(ast.parse(source)):
        if isinstance(node, ast.Import):
            names.update(alias.name for alias in node.names)
        elif isinstance(node, ast.ImportFrom) and node.module and node.level == 0:
            names.add(node.module)
            names.update(f"{node.module}.{alias.name}" for alias in node.names if alias.name != "*")
    return names


def python_shebang(text: str) -> bool:
    """Whether a file with no `.py` name (`scripts/label-lookup`) is a Python script: its first line says so."""
    return text.startswith("#!") and "python" in text.split("\n", 1)[0]


def found(is_file: Callable[[str], bool], importer: str, name: str) -> List[str]:
    """The repository files `name` can be imported from by `importer`: beside it, else in SEARCH."""
    here = os.path.dirname(importer)
    relative = name.replace(".", "/")
    candidates = [f"{here}/{relative}.py" if here else f"{relative}.py", *(f"{d}/{relative}.py" for d in SEARCH)]
    return [c for c in dict.fromkeys(candidates) if is_file(c) and not c.endswith("_test.py")]


def named_runs(text: str) -> List[str]:
    """The commands a file says it runs (its `# sandbox-runs:` lines)."""
    return [word for line in text.splitlines() if line.startswith(RUNS) for word in line[len(RUNS):].split()]


def reached(is_file: Callable[[str], bool], path: str, text: str) -> List[str]:
    """What `path` (its source `text`) reaches: the first file each Python import names, and the commands it runs."""
    imports: List[str] = []
    if path.endswith(".py") or python_shebang(text):
        for name in sorted(imported_names(text)):
            imports.extend(found(is_file, path, name)[:1])
    return [*named_runs(text), *imports, *library_companions(is_file, path)]


def library_companions(is_file: Callable[[str], bool], path: str) -> List[str]:
    """What a module of the vendored library needs beside it: its packages' `__init__.py`, and the default table it reads."""
    if not path.startswith(f"{LIBRARY}/python/"):
        return []
    packages = [f"{os.path.dirname(path)}/__init__.py", f"{LIBRARY}/python/ratchets/__init__.py"]
    data = LIBRARY_DEFAULTS.get(os.path.basename(path), "")
    return [c for c in dict.fromkeys([*packages, data]) if c and is_file(c)]


def closure(read: Callable[[str], str], is_file: Callable[[str], bool], tools: Iterable[str]) -> List[str]:
    """`tools` (paths from the repository root) and every repository module their Python imports reach."""
    order: List[str] = []
    todo = list(tools)
    while todo:
        path = todo.pop(0)
        if path not in order:
            order.append(path)
            todo.extend(reached(is_file, path, read(path)))
    return order


def copy(files: Tree, root: str, dest: str, tools: Iterable[str]) -> List[str]:
    """The closure of `tools` in the checkout at `root`, each file copied under `dest` at the same relative path."""
    copied = closure(lambda p: files.read_text(f"{root}/{p}"), lambda p: files.is_file(f"{root}/{p}"), tools)
    for path in copied:
        files.copy_script(f"{root}/{path}", f"{dest}/{path}")
    return copied
