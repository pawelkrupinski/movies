"""A LIST FILE of paths (scripts/identity-slice-tool-files.txt, scripts/title-trace-tool-files.txt): one path a line, blank
lines and `#` comments left out. `listed` is the pure reading of its text, `read_listed` the one read through the `Files` seam."""
from __future__ import annotations

from typing import List

from seams.tool_files import Files


def listed(text: str) -> List[str]:
    """The entries of a list file's text: each line stripped, the blank and the `#` ones dropped."""
    stripped = (line.strip() for line in text.splitlines())
    return [line for line in stripped if line and not line.startswith("#")]


def read_listed(files: Files, path: str) -> List[str]:
    return listed(files.read_text(path))
