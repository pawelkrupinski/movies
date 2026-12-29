#!/usr/bin/env python3
# Purpose: Which specs a changed-files mutation run needs: those the weekly reports say cover its files, plus the changed tests
"""THE NARROWED SPECS of scripts/mutation-changed (pure): run 52438186394 spent 182 s of a 370 s per-landing run on an
initial test run of all 2302 tests of identity for 3 mutants. The newest weekly reports (each shard's) say which suites
covered a mutant of each file; a narrowed run runs only those of the selected files, plus every suite the range's changed
test sources declare. A selected file no report holds, or one no suite covered, widens the run to every spec."""
from __future__ import annotations

import json
import re
from typing import Any, Callable, Dict, List, Mapping, NamedTuple, Optional, Sequence, Set, Tuple

import code_reports


TEST_TREES = ("src/test/scala/", "src/it/scala/")
PACKAGE = re.compile(r"^package\s+([\w.]+)\s*$", re.M)
TOP_LEVEL = re.compile(r"^(?:(?:final|abstract|sealed|private|case)\s+)*(?:class|object)\s+(\w+)", re.M)


def declared_suites(source: str) -> List[str]:
    """The fully qualified names of the classes and objects a test source declares at its top level (its chained
    `package` clauses joined): what Stryker's test filter matches a suite by."""
    package = ".".join(PACKAGE.findall(source))
    return [f"{package}.{name}" if package else name for name in TOP_LEVEL.findall(source)]


def changed_tests(changed: Sequence[str], source_of: Callable[[str], Optional[str]]) -> Dict[str, List[str]]:
    """{module: the suites its changed (added, modified, renamed) test and integration sources declare}: they run in a
    narrowed run whatever the earlier coverage says, so a test the range added is never left out."""
    found: Dict[str, List[str]] = {}
    for path in changed:
        module, _, rest = path.partition("/")
        source = source_of(path) if path.endswith(".scala") and rest.startswith(TEST_TREES) else None
        if module in code_reports.PRODUCTION_MODULES and source is not None:
            found.setdefault(module, []).extend(declared_suites(source))
    return found


def suite_of(test_file: str) -> str:
    """A report's test file key (the fork's: the suite's fully qualified name, `/` for `.`, plus `.scala`) as the suite."""
    return test_file[: -len(".scala")].replace("/", ".") if test_file.endswith(".scala") else test_file.replace("/", ".")


def covering_suites(report: str) -> Dict[str, Set[str]]:
    """{source path: the suites any of its mutants was covered or killed by} of a report.json."""
    parsed: Mapping[str, Any] = json.loads(report)
    names = {str(t.get("id")): suite_of(path) for path, entry in parsed.get("testFiles", {}).items()
             for t in entry.get("tests", [])}
    return {path: {names[i] for m in entry.get("mutants", []) for i in [*m.get("coveredBy", []), *m.get("killedBy", [])]
                   if i in names}
            for path, entry in parsed.get("files", {}).items()}


class Narrowing(NamedTuple):
    suites: Tuple[str, ...]  # none: every spec of the module
    note: str


def narrowed(entries: Sequence[str], reports: Sequence[str], tests: Sequence[str]) -> Narrowing:
    """THE NARROWED SPECS of one module's run: the suites the earlier reports (each a shard's or the module's) say covered
    any mutant of every selected file, plus the suites of the changed tests. A selected file no report holds, or one no
    suite covered, widens it to the whole module: narrowing never guesses."""
    covering: Dict[str, Set[str]] = {}
    for report in reports:
        covering.update(covering_suites(report))
    paths = sorted({e.split(":")[0] for e in entries})
    unknown = [p for p in paths if not covering.get(p)]
    if unknown:
        return Narrowing((), f"every spec: no earlier report's coverage of {' '.join(unknown)}")
    suites = sorted(set().union(*(covering[p] for p in paths)) | set(tests))
    return Narrowing(tuple(suites), f"{len(suites)} spec(s): the earlier coverage of the selected files"
                                    f"{f' and {len(set(tests))} changed' if tests else ''}")


def coverage_rows(coverage: str) -> Dict[str, str]:
    """{row name: the run keeping its report} of the plan's `coverage` ({module: {rows: [{name, run}], tests}}), each once."""
    wanted: Mapping[str, Mapping[str, Any]] = json.loads(coverage) if coverage else {}
    return dict(sorted((row["name"], row["run"]) for entry in wanted.values() for row in entry.get("rows", [])))


def narrowings_of(coverage: str, selection: str, reports: Mapping[str, Optional[str]]) -> Dict[str, Narrowing]:
    """Each module's narrowed specs from the plan's `coverage` and the rows' report.json texts (None: not downloaded,
    so its files widen that module to every spec)."""
    wanted: Mapping[str, Mapping[str, Any]] = json.loads(coverage) if coverage else {}
    chosen: Mapping[str, List[str]] = json.loads(selection)
    return {module: narrowed(chosen.get(module, []),
                             [text for row in entry.get("rows", []) for text in [reports.get(row["name"])] if text],
                             entry.get("tests", []))
            for module, entry in wanted.items()}
