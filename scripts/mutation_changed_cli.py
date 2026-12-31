#!/usr/bin/env python3
# Purpose: The composition root of mutation-changed: wires the real disk, runner, git, GitHub and clock into mutation_changed.main
"""scripts/mutation-changed's entry (mutation_changed.py holds the tool; this wires its real edges)."""
from __future__ import annotations

import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(HERE, "lib")]
import code_reports  # noqa: E402
import mutation_changed  # noqa: E402
import mutation_yield  # noqa: E402
from processes import machine  # noqa: E402
from seams.tool_files import Files, LocalDisk  # noqa: E402
from tool_git import Git, SubprocessGitRepo  # noqa: E402
from tool_process import SubprocessRunner  # noqa: E402
from vcs import tool_github  # noqa: E402

if __name__ == "__main__":
    environment = dict(machine.environment())
    disk = Files(LocalDisk(), code_reports.TOOLS)
    github = tool_github.GitHub.here(disk)
    repo = environment.get("GITHUB_REPOSITORY", "pawelkrupinski/movies")
    sys.exit(mutation_changed.main(sys.argv[1:], disk, SubprocessRunner(), SubprocessGitRepo(Git.here(code_reports.TOOLS)),
                                   lambda: mutation_changed.workflow_runs(github, repo), environment,
                                   mutation_yield.live_edges(github, repo)))
