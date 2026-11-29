"""WHAT THE TOOL CATALOGUE (docs/tools.md, scripts/tool_catalogue.py) READS: one definition of a tool, a test and a
caller, shared by the catalogue and by the pre-push hook's `catalogue` check, so the check runs for exactly the paths
the page is rendered from -- a tool, a workflow, a git hook, CLAUDE.md, a skill, the catalogue's own data and the page
itself -- never for a hand list that drifts from them. Pure: a file's first line comes in as a function."""
from __future__ import annotations

import os
import re
from typing import Callable, Optional

CATALOGUE = "docs/tools.md"
DATA_DIR = "scripts/tool-catalogue"
TOOL_ROOTS = ("scripts/", ".github/scripts/", ".github/actions/", "infra/bin/", "infra/nix/", "infra/test/",
              "android/scripts/", "ios/scripts/", "tools/")
SKIPPED_PARTS = ("/src/", "/node_modules/", "/fixtures/", "/testdata/", "/__pycache__/")


def is_test(path: str) -> bool:
    base = os.path.basename(path)
    return (base.endswith(("-test.sh", "_test.py", "-test-lib.sh")) or base.startswith("test_")
            or base in ("__init__.py", "conftest.py"))


def is_tool(path: str, first_line: Callable[[str], str]) -> bool:
    if path.startswith(".github/workflows/"):
        return path.endswith((".yml", ".yaml"))
    if any(part in "/" + path for part in SKIPPED_PARTS) or is_test(path):
        return False
    in_root = path.startswith(TOOL_ROOTS) or re.match(r"^[^/]+\.sh$|^data/[^/]+/scripts/|^[^/]+/scripts/", path)
    if not in_root:
        return False
    base = os.path.basename(path)
    if base in ("action.yml", "action.yaml"):
        return path.startswith(".github/actions/")
    if base.endswith((".py", ".sh")):
        return True
    return "." not in base and first_line(path).startswith("#!")


def caller_kind(path: str) -> Optional[str]:
    if path.startswith(".github/workflows/"):
        return "wf"
    if path.startswith("scripts/hooks/") and not is_test(path) and not path.endswith((".tsv", ".txt")):
        return "hook"
    if path == "CLAUDE.md" or path.startswith(".claude/skills/"):
        return "skill"
    return None


def is_input(path: str, first_line: Callable[[str], str]) -> bool:
    """Whether a change to `path` can change the rendered page."""
    return (path == CATALOGUE or path.startswith(DATA_DIR + "/") or caller_kind(path) is not None
            or is_tool(path, first_line))
