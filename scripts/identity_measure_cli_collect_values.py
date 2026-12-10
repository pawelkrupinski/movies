"""THE VALUES of scripts/identity_measure_cli_collect.py: each takes row's conclusion by country, whose judgements classify a
run, a row's phases line and a base file's first line. No IO here."""
from __future__ import annotations

import enum
from typing import Dict, List, Optional

from cli import tool_countries


class JudgementsFrom(enum.Enum):
    """Which judgements classify a run."""
    CHECKOUT = "this checkout's, committed or not"
    COMMIT = "the head commit's"


def judgements_source(checkout: bool, checkout_has_them: bool) -> JudgementsFrom:
    return JudgementsFrom.CHECKOUT if checkout and checkout_has_them else JudgementsFrom.COMMIT


def takes_conclusions(jobs: str) -> Dict[str, str]:
    """`<takes job name>\\t<conclusion>` lines as {country code: conclusion}, "unfinished" for an empty one."""
    conclusions: Dict[str, str] = {}
    for line in jobs.splitlines():
        name, _, conclusion = line.partition("\t")
        if name:
            conclusions[tool_countries.code(name)] = conclusion or "unfinished"
    return conclusions


def phases_text(artifact_dir: str, timings: str) -> str:
    """`<cc> phases: ...` from an artifact directory's name and its timings.tsv (header first)."""
    rows = [line.rstrip("\n").split("\t") for line in timings.splitlines(keepends=True)[1:]]
    cc = artifact_dir[len("identity-takes-"):]
    return f"{cc} phases: " + ", ".join(f"{r[0]} {r[1]}s ({r[2]})" for r in rows if len(r) >= 3)


def first_line_or_none(text: str) -> Optional[str]:
    return text.split("\n", 1)[0] or None


def timings_report(run: str, times: str, phases: List[str]) -> List[str]:
    """The stderr lines of a run's timings: the run's and each takes row's, then each row's phases."""
    return [f"timings of run {run}"] + [f"  {line}" for line in times.rstrip("\n").split("\n")] + [f"  {p}" for p in phases]
