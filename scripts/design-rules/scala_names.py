"""THE SCALA EXTRACTOR of the general rule core's NAMING rules: a production Scala source's top-level types (and how
many public defs each holds) and their members' names, read from the text. The Scala coupling, data, quality and
`mixed` measures have their own readers (project/Coupling.scala and project/MixedEffects.scala from the class files,
the `quality` module from scalameta)."""
from __future__ import annotations

import itertools
import os
import re
from typing import Iterable, List, Tuple

import optional_booleans
from model import Module, Name

MODULES = ("geodata", "base", "http", "common", "identity", "scrapers", "worker", "web")
DECLARATION = re.compile(r"^(?:(?:private|protected)(?:\[\w+\])?\s+)?(?:(?:final|sealed|abstract|case|implicit|open|transparent|infix)\s+)*"
                         r"(class|object|trait|enum)\s+([A-Z]\w*)", re.M)
PACKAGE = re.compile(r"^package\s+([\w.]+)", re.M)
PUBLIC_DEF = re.compile(r"^  (?:(?:override|final|inline)\s+)*def\s+(\w+)", re.M)


def production(path: str) -> bool:
    return path.endswith(".scala") and path.split("/", 1)[0] in MODULES and "/src/main/" in path


# THE TEST-SUPPORT TREES (the owner, 2026-12-07: a three-state boolean hid in worker/src/fixtures): code that is no production
# and no spec -- each module's `src/fixtures` and the `testkit` / `itkit` helpers. Only the optional-boolean rule reads them;
# the naming rules, which hold production names, never see them.
SUPPORT_MODULES = MODULES + ("repochecks",)
SUPPORT_TREES = tuple(f"{module}/src/fixtures" for module in SUPPORT_MODULES) + ("testkit/src/main", "itkit/src/main")


def scala_paths(root: str, walked: Iterable[Tuple[str, List[str], List[str]]]) -> List[str]:
    """The `.scala` files of os.walk's (directory, subdirectories, files) rows, relative to `root`, sorted."""
    return sorted(os.path.relpath(os.path.join(d, f), root) for d, _, files in walked for f in files if f.endswith(".scala"))


def scala_files(root: str, trees: Tuple[str, ...]) -> List[str]:
    return scala_paths(root, itertools.chain.from_iterable(os.walk(os.path.join(root, tree)) for tree in trees))


def sources(root: str) -> List[str]:
    return scala_files(root, tuple(f"{module}/src/main" for module in MODULES))


def support_sources(root: str) -> List[str]:
    """The test-support Scala sources: fixtures, testkit and itkit."""
    return scala_files(root, SUPPORT_TREES)


def support_module(path: str, text: str, new: bool = False) -> Module:
    """A test-support source: no names (naming holds production's), only its three-state booleans."""
    return Module(language="scala", path=path, package=package_of(text, path), names=(), new=new,
                  optional_booleans=optional_booleans.scala_count(text))


def top_level(text: str) -> List[Tuple[str, str, int]]:
    """(name, body, line) of each top-level type: its declaration at the start of a line, its body to the next one."""
    found = list(DECLARATION.finditer(text))
    return [(m.group(2), text[m.end():found[i + 1].start() if i + 1 < len(found) else len(text)],
             text.count("\n", 0, m.start()) + 1) for i, m in enumerate(found)]


def package_of(text: str, path: str) -> str:
    parts = PACKAGE.findall(text)
    return ".".join(parts) if parts else os.path.dirname(path).split("/src/main/scala/")[-1].replace("/", ".")


def module(path: str, text: str, new: bool = False) -> Module:
    names: List[Name] = []
    for name, body, line in top_level(text):
        members = PUBLIC_DEF.findall(body)
        names.append(Name("type", name, len(members), line))
        names += [Name("function", d, 0, line) for d in sorted(set(members))]
    return Module(language="scala", path=path, package=package_of(text, path), names=tuple(names), new=new,
                  optional_booleans=optional_booleans.scala_count(text))
