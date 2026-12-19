"""AN EXCEPTION TABLE'S TEXT, read through the files a tool is handed (movies-only: exemptions.py is vendored to agentctl,
which has no `seams`, so it takes the text and never reads the file)."""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
from seams.tool_files import Files  # noqa: E402


def text_of(files: Files, root: str, table: str) -> str:
    """The table's text under `root`; none where there is no table."""
    return files.read_text_or(os.path.join(root, table), "")
