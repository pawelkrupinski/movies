#!/usr/bin/env python3
# Purpose: Commit-msg helper: read a commit message FILE and refuse (exit 1) a misplaced known-trailer line
"""`check_commit_message.py FILE`: the commit-msg hook's entry. It reads the file through the Files seam (movies-only, which
is why it is not in trailers.py, a file agentctl vendors) and hands the text to trailers.refusal, a pure function."""
from __future__ import annotations

import os
import sys
from typing import List

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import trailers  # noqa: E402
from seams.tool_files import Files  # noqa: E402


def main(argv: List[str]) -> int:
    if len(argv) != 1:
        print("usage: check_commit_message.py FILE", file=sys.stderr)
        return 2
    said = trailers.refusal(Files.here().read_text(argv[0]))
    print(said, end="", file=sys.stderr)
    return int(bool(said))


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
