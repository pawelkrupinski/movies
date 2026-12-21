"""The build both of scripts/fail_before.py's trees start from: which one to seed them with. Reads files only through the injected `files`."""
from __future__ import annotations

import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
from seams import tool_files  # noqa: E402


def seed_of(asked: str, top: str, at_head: bool, has_build: bool) -> str:
    """The build both trees start from: the one asked for, else the caller's own checkout when it is at the commit and
    has built it, else none."""
    return top if not asked and at_head and has_build else asked


def built(files: tool_files.Files, top: str) -> bool:
    """Whether some module of `top` holds zinc's analysis (`*/target/scala-*/zinc`): a build to seed from."""
    targets = (os.path.join(top, module, "target") for module in files.list(top))
    return any(files.exists(os.path.join(target, name, "zinc"))
               for target in targets if files.is_dir(target) for name in files.list(target) if name.startswith("scala-"))
