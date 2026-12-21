"""The last line scripts/land_precheck.py prints, and the exit it ends with."""
from __future__ import annotations

from typing import Dict, Mapping, Optional, Tuple


def final_line(failed: str, unchecked: str, took: int) -> Tuple[str, int]:
    """The last line of the precheck and its exit: FAIL (1) over UNCHECKED (2) over PASS (0)."""
    if failed:
        return f"PRECHECK FAIL:{failed} ({took} s)", 1
    if unchecked:
        return f"PRECHECK UNCHECKED:{unchecked} ({took} s)", 2
    return f"PRECHECK PASS ({took} s)", 0


def without_gitops_flag(env: Mapping[str, str]) -> Dict[str, str]:
    """The environment minus an inherited PREPUSH_GITOPS (the checkout's own manifests decide it)."""
    return {k: v for k, v in env.items() if k != "PREPUSH_GITOPS"}


def replayed_head(output: str, ref: str) -> Optional[str]:
    """The rebased commit `git replay --ref-action=print` names for `ref`: its `update <ref> <new> <old>` line."""
    for line in output.splitlines():
        words = line.split()
        if len(words) == 4 and words[:2] == ["update", ref]:
            return words[2]
    return None
