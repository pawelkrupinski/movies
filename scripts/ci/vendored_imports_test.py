#!/usr/bin/env python3
# script-test-reads: scripts/ci/* scripts/design-rules/* scripts/lib/* scripts/py-quality/*
"""A VENDORED FILE IMPORTS NOTHING OF MOVIES' OWN. agentctl keeps byte-equal copies of the files below
(agentctl's devtools/design_rules/VENDORED.tsv; `python3 devtools/vendor.py sync`), and it has no `seams` package nor
movies' `scripts/lib`: a vendored file that imports one makes the automatic sync fail with ModuleNotFoundError
(2026-12-06: trailers.py's `from seams.tool_files import Files`). So each file below imports the standard library
and the other files below only; a movies-only read (a file, the clock) is made by a movies-only caller and handed in.
Keep VENDORED in step with agentctl's table when a file is added there."""
from __future__ import annotations

import ast
import os
import sys
import unittest
from typing import List, Set

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
VENDORED = (
    "scripts/design-rules/model.py", "scripts/design-rules/naming.py", "scripts/design-rules/collaborators.py",
    "scripts/design-rules/design_lint.py", "scripts/design-rules/packages.py", "scripts/design-rules/python_facts.py",
    "scripts/design-rules/exemptions.py", "scripts/lib/rules_table.py", "scripts/py-quality/imports.py",
    "scripts/ci/baseline_ratchet.py", "scripts/ci/trailers.py", "scripts/ci/coupling_reasons.py", "scripts/lib/tool_git.py",
    "scripts/lib/tool_process.py", "scripts/design-rules/splits.py", "scripts/design-rules/optional_booleans.py",
    "scripts/design-rules/thread_locals.py",
)


def imported_modules(source: str) -> Set[str]:
    """The top-level module name of every import in `source` (a relative import names its sibling)."""
    names: Set[str] = set()
    for node in ast.walk(ast.parse(source)):
        if isinstance(node, ast.Import):
            names.update(a.name.split(".")[0] for a in node.names)
        elif isinstance(node, ast.ImportFrom) and node.level == 0 and node.module:
            names.add(node.module.split(".")[0])
    return names


def foreign_imports(source: str, allowed: Set[str]) -> List[str]:
    return sorted(m for m in imported_modules(source) if m not in allowed and m not in sys.stdlib_module_names)


class VendoredImportsTest(unittest.TestCase):
    def test_a_vendored_file_imports_only_the_standard_library_and_the_other_vendored_files(self):
        siblings = {os.path.splitext(os.path.basename(p))[0] for p in VENDORED}
        for path in VENDORED:
            with open(os.path.join(ROOT, path)) as f:
                self.assertEqual(foreign_imports(f.read(), siblings), [], f"{path} imports a movies-only module")

    def test_the_guard_catches_the_import_that_broke_the_sync(self):
        self.assertEqual(foreign_imports("from seams.tool_files import Files\nimport os\nimport tool_git", {"tool_git"}),
                         ["seams"])


if __name__ == "__main__":
    unittest.main()
