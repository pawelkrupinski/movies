"""The stryker4s fork the mutation runs use, laid over a build from ONE place: .github/stryker4s-fork/.
CI copies those two files into the build (code-reports.yml, mutation-changed.yml: `cp .github/stryker4s-fork/plugins.sbt
project/stryker4s.sbt`, `cp .github/stryker4s-fork/resolvers.sbt stryker4s-fork.sbt`); the local runners (scripts/mutation-report
without --sbt, scripts/mutation-check) lay in the same two files, so the fork's version and resolver are written once.
The normal build keeps upstream sbt-stryker4s (project/stryker4s.sbt) and never needs the token.

  laid(files, tools, root)   the two files copied over `root`'s build for the with-block, the build's own put back after
  token_absent(env)          the message (exit 2) when STRYKER4S_PACKAGES_TOKEN is not in `env`, else ""
  version(files, tools)      the fork's version, read from plugins.sbt (the test compares it with what a run lays in)
"""
from __future__ import annotations

import os
import re
from contextlib import contextmanager
from typing import Iterator, List, Mapping, Optional, Tuple

from seams.tool_files import Files

FORK_DIR = os.path.join(".github", "stryker4s-fork")
# (file of FORK_DIR, where CI and the local runners lay it in the build)
LAID = (("plugins.sbt", os.path.join("project", "stryker4s.sbt")), ("resolvers.sbt", "stryker4s-fork.sbt"))
TOKEN = "STRYKER4S_PACKAGES_TOKEN"
VERSION = re.compile(r'"sbt-stryker4s"\s*%\s*"([^"]+)"')


def token_absent(env: Mapping[str, str]) -> str:
    """Why the fork cannot be resolved, "" when its token is in `env`. Never a fallback to upstream: its settings differ."""
    if env.get(TOKEN):
        return ""
    return (f"{TOKEN} is not set: the local mutation run uses the stryker4s fork from GitHub Packages, as CI does "
            f"(.github/stryker4s-fork/). Run it as: secrets run movies {TOKEN} -- <the same command>")


def version(files: Files, tools: str) -> str:
    found = VERSION.search(files.read_text(os.path.join(tools, FORK_DIR, LAID[0][0])))
    return found.group(1) if found else ""


@contextmanager
def laid(files: Files, tools: str, root: str) -> Iterator[None]:
    """The fork's two files copied over `root`'s build; on leaving, each target is what it was (a tracked file restored, a new one removed)."""
    before: List[Tuple[str, Optional[str]]] = []
    for source, target in LAID:
        path = os.path.join(root, target)
        before.append((path, files.read_text(path) if files.exists(path) else None))
        files.copy_file(os.path.join(tools, FORK_DIR, source), path)
    try:
        yield
    finally:
        for path, text in before:
            files.remove(path) if text is None else files.write_text(path, text)
