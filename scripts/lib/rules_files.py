"""THE DESIGN RULES TABLE, read through the files a tool is handed (movies-only: rules_table.py is vendored to agentctl,
which has no `seams`, so it parses the text and never reads the file)."""
from __future__ import annotations

import os

import rules_table
from seams.tool_files import Files


def load(files: Files, root: str, table: str = rules_table.TABLE) -> rules_table.Rules:
    """The rules of `table` (relative to `root`; the checkout's own by default: another repository names its own)."""
    return rules_table.parse(files.read_text(os.path.join(root, table)), table)
