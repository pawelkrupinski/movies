"""identity-drift-ci's live collaborators (scripts/identity_drift_ci.py), built once from the runner and the environment."""
from __future__ import annotations

import os
import sys
from typing import Mapping

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(HERE, "lib"))
from identity_tooling.ci import identity_dispatch  # noqa: E402
from identity_drift_ci_runs import Runs  # noqa: E402
from seams.tool_clock import Clock  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from vcs import tool_dispatch  # noqa: E402
from vcs import tool_github  # noqa: E402
import tool_git  # noqa: E402
import tool_process  # noqa: E402


class Wiring:
    """The drift check's live collaborators, built once from the runner and the environment: gh and the run reads
    through it, the dispatcher, git in the working directory and the measure CI that pushes and dispatches."""

    def __init__(self, runner: tool_process.Runner, env: Mapping[str, str], timeout: float, baselines: Files,
                 workflow: str, clock: Clock) -> None:
        gh = tool_github.GitHub(runner, env, baselines, env.get("KINOWO_GH") or "gh")
        self.reads = Runs(runner, env, gh, timeout, baselines, workflow)
        self.dispatcher = tool_dispatch.Dispatcher(gh, tool_dispatch.Settings.of(env, timeout), clock)
        self.git = tool_git.Git(runner, env, os.getcwd())
        self.ci = identity_dispatch.MeasureCi(runner, env, self.git, self.dispatcher, baselines)
