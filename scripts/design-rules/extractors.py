"""EVERY LANGUAGE'S MODULES, for the general rule core: the Python tools (python_facts.py over the quality report's
own file list and import graph), the production JS/TS (scripts/js-quality-report's modules.json, facts.js) -- the Twirl templates' inline `<script>`s
among it, each the virtual `<template>.scriptN.js` file jsquality measures (web_templates/twirl_scripts.py) --, the
production Scala sources (scala_names.py) and the production Swift and Kotlin (mobile_facts.py), plus the Scala test-support trees (fixtures, testkit, itkit) for the optional-boolean
rule alone. Self-tests are left out: they are reported, never held."""
from __future__ import annotations

import ast
import dataclasses
import json
import os
import sys
from typing import Any, Dict, FrozenSet, List, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "py-quality"))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "lib"))
import imports  # noqa: E402
import python_facts  # noqa: E402
import report as py_quality  # noqa: E402  (scripts/py-quality/report.py: the measured files and their parse)
import mobile_facts  # noqa: E402
import scala_names  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from web_templates import twirl_scripts  # noqa: E402
from model import DispatchHead, Function, Module, Name  # noqa: E402

JS_REPORT = os.path.join(os.path.dirname(HERE), "js-quality-report")
JS_AREAS = os.path.join(os.path.dirname(HERE), "js-quality", "ratchet-areas.tsv")
JS_ROOTS = ("web/src/main/assets/js", "infra/version-dashboard/src", "web/src/main/twirl")  # ratchet-areas.tsv's paths
Modules = Dict[str, Module]


def held(path: str) -> bool:
    return not path.endswith(("_test.py", ".test.js", ".test.ts", ".spec.ts"))


def python_modules(root: str, added: Set[str]) -> Modules:
    sources = py_quality.read_sources(root, [p for p in py_quality.python_files(root) if held(p)])
    trees = py_quality.parse_all(sources)
    edges = imports.graph(trees)
    out: Modules = {}
    for path, tree in trees.items():
        if isinstance(tree, ast.Module):
            m = python_facts.module(path, tree, frozenset(edges.get(path, set())))
            out[path] = dataclasses.replace(m, new=path in added)
    return out


def strings(row: Dict[str, Any], key: str) -> Tuple[str, ...]:
    """The strings a facts row lists under `key` (none when the extractor wrote none)."""
    return tuple(str(v) for v in row.get(key) or ())


def counts(row: Dict[str, Any], key: str) -> Dict[str, int]:
    """The name -> count map a facts row holds under `key` (empty when the extractor wrote none)."""
    return {str(k): int(v) for k, v in (row.get(key) or {}).items()}


def js_function(f: Dict[str, Any]) -> Function:
    dispatch = tuple(DispatchHead(str(h["call"]), int(h["branches"]), tuple(tuple(str(c) for c in arm) for arm in h["arms"]),
                                  strings(h, "before")) for h in f.get("dispatch") or ())
    return Function(str(f["name"]), int(f["line"]), counts(f, "effects"), frozenset(strings(f, "calls")), int(f["cyclomatic"]),
                    dispatch, frozenset(strings(f, "localCalls")), frozenset(strings(f, "globalCalls")),
                    frozenset(strings(f, "importCalls")))


def js_module(row: Dict[str, Any], known: FrozenSet[str], added: Set[str]) -> Module:
    path = str(row["path"])
    return Module(
        language="js", path=path, package=os.path.dirname(path),
        names=tuple(Name(str(n["kind"]), str(n["name"]), int(n["publicDefs"]), int(n["line"])) for n in row["names"]),
        effects=counts(row, "effects"), import_io=int(row["importIo"]),
        state=tuple(row["state"]), stateful_types=tuple(row["statefulTypes"]),
        abstract_types=int(row["abstractTypes"]), optional_booleans=int(row.get("optionalBooleans", 0)),
        imports=frozenset(t for t in row["imports"] if t in known), new=path in added,
        functions=tuple(js_function(f) for f in row.get("functions", ())),
        references=frozenset((str(m), str(n)) for m, n in row.get("references", ())),
        globals=strings(row, "globals"), global_calls_at_load=counts(row, "globalCallsAtLoad"))


def read_js(files: Files, modules_json: str, added: Set[str]) -> Modules:
    rows: List[Dict[str, Any]] = json.loads(files.read_text(modules_json))
    rows = [r for r in rows if held(str(r["path"]))]
    known = frozenset(str(r["path"]) for r in rows)
    return {str(r["path"]): js_module(r, known, added) for r in rows}


def measured_js(git: tool_git.Git, files: Files, root: str, added: Set[str]) -> Modules:
    """The modules of the checkout `root`'s production JS/TS, measured by scripts/js-quality-report (through the root's
    runner)."""
    with files.scratch("design-js-") as out:
        argv = [JS_REPORT, "--root", root, "--areas", JS_AREAS, "--out", out]
        done = git.runner.capture(tool_process.Command(argv, git.env))
        if done.code != 0:
            raise RuntimeError(f"scripts/js-quality-report exited {done.code}: {done.stderr.strip()[-400:]}")
        return read_js(files, os.path.join(out, "modules.json"), added)


def twirl_modules(git: tool_git.Git, files: Files, added: Set[str]) -> Modules:
    """The Twirl templates' inline scripts as the production JS they are: each written as its virtual
    `<template>.scriptN.js` file (twirl_scripts.py, the files jsquality measures) into a scratch checkout, measured there."""
    with files.scratch("design-twirl-") as scratch:
        if twirl_scripts.materialize(files, git.root, scratch) == 0:
            return {}
        return measured_js(git, files, scratch, added)


def js_modules(git: tool_git.Git, files: Files, added: Set[str]) -> Modules:
    """The production JS/TS's modules, the Twirl templates' inline scripts among them."""
    if not any(files.is_dir(os.path.join(git.root, d)) for d in JS_ROOTS):
        return {}  # a checkout with no production JS/TS (a scratch repository) has nothing to measure
    return measured_js(git, files, git.root, added) | twirl_modules(git, files, added)


def read_source(files: Files, root: str, path: str) -> str:
    return files.read_text(os.path.join(root, path), errors="replace")


def scala_modules(files: Files, root: str, added: Set[str]) -> Modules:
    production = {path: scala_names.module(path, read_source(files, root, path), path in added)
                  for path in scala_names.sources(files, root)}
    support = {path: scala_names.support_module(path, read_source(files, root, path), path in added)
               for path in scala_names.support_sources(files, root)}
    return production | support


# The production Swift and Kotlin: scripts/ci/mobile_quality_ratchet.py's `held` (design_check_test pins the two together).
MOBILE_PRODUCTION = {"swift": ("ios/Kinowo/",), "kotlin": ("/src/main/", "/src/tuning/", "/src/noTuning/")}
MOBILE_SUFFIX = {"swift": ".swift", "kotlin": ".kt"}


def mobile_held(language: str, path: str) -> bool:
    roots = MOBILE_PRODUCTION[language]
    inside = path.startswith(roots) if language == "swift" else path.startswith("android/") and any(r in path for r in roots)
    return inside and path.endswith(MOBILE_SUFFIX[language])


def mobile_modules(git: tool_git.Git, files: Files, language: str, added: Set[str]) -> Modules:
    """The production Swift or Kotlin files, each read by mobile_facts.py against the types the language's files declare."""
    texts = {path: read_source(files, git.root, path) for path in git.lines("ls-files") if mobile_held(language, path)}
    return mobile_facts.modules(language, texts, frozenset(added))


LANGUAGES = ("scala", "py", "js", "swift", "kotlin")


def language_of(part: str) -> str:
    """The language a baseline key's file or directory (or a `<from>-><to>` edge's first) is in."""
    path = part.split("->", 1)[0].split(":", 1)[0]
    if path.endswith(".scala"):
        return "scala"
    if path.endswith(".swift"):
        return "swift"
    if path.endswith(".kt"):
        return "kotlin"
    if path.startswith(JS_ROOTS):
        return "js"
    return "py"


def by_language(git: tool_git.Git, files: Files, languages: Set[str], ranges: List[str]) -> Dict[str, Modules]:
    """Each asked language's modules."""
    added = added_files(git, ranges)
    readers = {"scala": lambda: scala_modules(files, git.root, added), "py": lambda: python_modules(git.root, added),
               "js": lambda: js_modules(git, files, added),
               "swift": lambda: mobile_modules(git, files, "swift", added), "kotlin": lambda: mobile_modules(git, files, "kotlin", added)}
    return {language: readers[language]() for language in LANGUAGES if language in languages}


def added_files(git: tool_git.Git, ranges: List[str]) -> Set[str]:
    return {p for rng in ranges for p in git.text("diff", "--name-only", "--diff-filter=A", "--no-renames", rng).split()}
