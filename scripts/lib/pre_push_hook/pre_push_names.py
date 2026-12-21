"""The names the pre-push hook's entry (scripts/hooks/pre-push) and its run share, in a module that imports nothing, so the
entry answers a plan mode or hands a push over without loading the hook's checks."""
from __future__ import annotations

# the modes a person or agentctl asks (the hook's own questions in pre_push_modes are answered too, never listed as plan modes)
PLAN_MODES = ("--plan", "--compile-plan", "--coupling-plan", "--quality-plan", "--js-quality-plan",
              "--py-quality-plan", "--identity-change", "--unit-plan", "--unit-universe", "--source-lints",
              "--lint-plan", "--per-file-lints", "--script-test-plan", "--failure-summary")
# the dry runs: each names the file it means, so none is handed over to the pushing checkout's own copy
# the dry runs that name their own ranges or checks (a push of git's makes none of them)
DRY_RUNS = ("--range", "--checks-only", "--fast-only", "--verify-only")
DRY_RUN_MODES = ("--range", "--checks-only", "--fast-only", "--verify-only", "--check")
# git exports these for the repository being pushed (for a worktree, ITS git dir): cleared once, for every check
GIT_VARIABLES = ("GIT_DIR", "GIT_INDEX_FILE", "GIT_WORK_TREE", "GIT_OBJECT_DIRECTORY",
                 "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_COMMON_DIR", "GIT_PREFIX")
