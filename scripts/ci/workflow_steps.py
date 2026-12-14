"""The `uses: <action>` steps of the workflows and composite actions, each with its `with:` block, for the lint tests
that hold every use of an action to one rule (upload_artifact_overwrite_test.py, download_artifact_layout_test.py, performance_budget_upload_test.py)."""

import os
import re

import ci_machine

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))


def workflow_files():
    """Every workflow and composite action file of the checkout."""
    return sorted(ci_machine.glob(os.path.join(ROOT, ".github/workflows/*.yml"))
                  + ci_machine.glob(os.path.join(ROOT, ".github/actions/*/action.yml")))


def _indent(line: str) -> int:
    """The width of the whitespace a line starts with."""
    return len(line) - len(line.lstrip())


def _with_block(lines: list[str], uses: int) -> str:
    """The `with:` block of the step whose `uses:` is lines[uses]; "" when no `with:` line follows."""
    j = uses + 1
    while j < len(lines) and not re.match(r"\s*with:\s*$", lines[j]):
        j += 1
    if j == len(lines):
        return ""
    w_indent = _indent(lines[j])
    block = []
    j += 1
    while j < len(lines) and (not lines[j].strip() or _indent(lines[j]) > w_indent):
        block.append(lines[j])
        j += 1
    return "\n".join(block)


def action_steps(text, action):
    """(line number, the step's `with:` block) for each `uses: <action>@...` in text."""
    lines = text.split("\n")
    for i, line in enumerate(lines):
        if line.lstrip().startswith("#") or not re.search(r"uses:\s*" + re.escape(action) + "@", line):
            continue
        yield i + 1, _with_block(lines, i)


def _step(lines: list[str], uses: int) -> str:
    """The whole step (every key, `with:` included) whose `uses:` is lines[uses]: from its `- ` line to the next line
    at or left of that dash."""
    start = uses
    while start > 0 and not lines[start].lstrip().startswith("- "):
        start -= 1
    dash_indent = _indent(lines[start])
    end = start + 1
    while end < len(lines) and (not lines[end].strip() or _indent(lines[end]) > dash_indent):
        end += 1
    return "\n".join(lines[start:end])


def action_step_bodies(text, action):
    """(line number, the whole step) for each `uses: <action>@...` in text."""
    lines = text.split("\n")
    for i, line in enumerate(lines):
        if line.lstrip().startswith("#") or not re.search(r"uses:\s*" + re.escape(action) + "@", line):
            continue
        yield i + 1, _step(lines, i)
