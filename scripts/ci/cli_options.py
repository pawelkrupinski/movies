"""The `--name value` options and positional arguments of a scripts/ci tool's command line, as the tools that take them
read them (one parser, not one a tool). Test: cli_options_test.py"""
from __future__ import annotations

from typing import Dict, List, Tuple


def options(argv: List[str]) -> Tuple[Dict[str, str], List[str]]:
    """({name: value} of each `--name value`, the other arguments in order); a `--name` last has the value ""."""
    opts: Dict[str, str] = {}
    rest: List[str] = []
    it = iter(argv)
    for a in it:
        if a.startswith("--"):
            opts[a[2:]] = next(it, "")
        else:
            rest.append(a)
    return opts, rest
