"""THE CHECKS' SHARED PER-FILE MEASURES: the ratchets library keeps a measure keyed by the file's text and its own code
(`RATCHETS_MEASURE_CACHE`, ratchets.measure_cache), so a check reading a file another one (or an earlier push) already measured
reads the answer: naming_lint and design_check each measured every Python module again (7-9 s of CPU apiece). The hook names the
directory once, in the git dir every worktree shares, for every check it starts, and drops entries a fortnight old."""
from __future__ import annotations

from processes import machine
from pre_push_hook import pre_push_steps as steps
from pre_push_hook.plan.pre_push_repo import Repo


def keep(repo: Repo) -> None:
    """The cache named in the checks' environment (none when the caller named one, or there is no git dir)."""
    kept = steps.measure_cache_dir(repo.git_out("rev-parse", "--path-format=absolute", "--git-common-dir").strip(), repo.env)
    if kept:
        repo.env[steps.MEASURE_CACHE] = kept
        drop_stale(repo, kept)


def drop_stale(repo: Repo, kept: str) -> None:
    if repo.files.is_dir(kept):
        machine.status(["find", kept, "-type", "f", "-mtime", f"+{steps.STALE_MEASURE_DAYS}", "-delete"], cwd=repo.cwd, env=repo.env)
