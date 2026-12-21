"""The last line scripts/land_precheck.py prints, and the exit it ends with."""
from __future__ import annotations

from typing import Tuple


def final_line(failed: str, unchecked: str, took: int) -> Tuple[str, int]:
    """The last line of the precheck and its exit: FAIL (1) over UNCHECKED (2) over PASS (0)."""
    if failed:
        return f"PRECHECK FAIL:{failed} ({took} s)", 1
    if unchecked:
        return f"PRECHECK UNCHECKED:{unchecked} ({took} s)", 2
    return f"PRECHECK PASS ({took} s)", 0
