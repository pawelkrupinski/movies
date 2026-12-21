"""A file a command was to write: there, and not empty."""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from seams.tool_files import Files  # noqa: E402


def has_content(files: Files, path: str) -> bool:
    """Whether `path` is a file holding at least one byte (a run that wrote nothing leaves it missing or empty)."""
    return files.is_file(path) and files.size(path) > 0
