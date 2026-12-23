#!/usr/bin/env python3
"""THE FAMILY CHECK'S REACH (the owner, 2026-11-06, option 1): which families a change must walk again. The rest are
served from the check's cache, kept under rules that name no code, so a commit pays only for the families its code can
move -- and a full cold walk runs nightly (convergence-daily.yml).

The mapping is the what-if's (scripts/lib/identity_tooling/identity_what_if_attribution.py `attribute`): the changed code walked up its callers to the
rule roots (scripts/identity-what-if-roots.tsv), and the rule-id patterns those roots can move. A family is walked again
when any rule its walk fired -- in any subset, the check's verdict records them -- or its index entry fired matches one.
Anything the mapping cannot attribute walks EVERY family and says why: the agreement stage, code outside the identity
model, shared resolver code. And the check itself: a change to its own tools (the lattice walk, the final settle, the
family index, the drift harness it replays answers through) walks everything too.

  family_reach.py reach --repo DIR --base SHA --head SHA --out FILE
      writes the patterns, one a line (`*` alone: ALL; empty: none), prints `reach: ...` with why
  family_reach.py price --walks family-walks-<cc>.tsv --reach FILE
      the seconds the reached families' walks cost (the walks table of a cold run), and how many

Exit 0, 2 on usage or an unreadable input. Tested by family_reach_test.py.
"""

import argparse
import os
import subprocess
import sys
from typing import Dict, List, Optional, Sequence, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import header_tsv  # noqa: E402
from identity_tooling import identity_what_if_attribution as attribution  # noqa: E402
from seams.tool_files import Files  # noqa: E402

# the what-if's rule roots (scripts/identity_what_if.py select reads the same file)
ROOTS = os.path.join(os.path.dirname(HERE), "identity-what-if-roots.tsv")

# the check's own tools: a change to one walks every family (nothing about the code names which families it moves)
CHECK_TOOLS = (
    "worker/src/test/scala/services/identity/FamilyConvergence.scala",
    "worker/src/test/scala/services/identity/agreement/FamilyFinalReads.scala",
    "worker/src/test/scala/scripts/IdentityDrift.scala",
    "worker/src/test/scala/scripts/IdentitySlice.scala",
    "identity/src/main/scala/services/identity/FamilyIndex.scala",
    "identity/src/main/scala/services/identity/PopulationMonotonicity.scala",
    "scripts/ci/identity-family-check.sh",
    "scripts/ci/family_reach.py",
    "scripts/identity_what_if.py",
    "scripts/lib/identity_tooling/identity_what_if_attribution.py",
    "scripts/identity-what-if-roots.tsv",
)


def reach(repo: str, base: str, head: str, files: Files) -> Tuple[List[str], Optional[str]]:
    """(patterns, why): `['*']` for ALL, `[]` for none."""
    changes = attribution.changes_between(files, repo, base, head)
    tools = _tools_changed(changes)
    if tools:
        return ["*"], f"the family check's own tools changed ({' '.join(tools)})"
    patterns, why = attribution.attribute(changes, attribution.Sources(repo, base, head, files), attribution.read_roots(files, ROOTS))
    return _reached(patterns, why)


def _tools_changed(changes: Sequence[attribution.Change]) -> List[str]:
    """The family check's own tools among the changed paths."""
    return sorted({path for path, *_ in changes if path in CHECK_TOOLS})


def _reached(patterns: Optional[Set[str]], why: Optional[str]) -> Tuple[List[str], Optional[str]]:
    """What the attribution said, as `reach` answers it."""
    if patterns is None:
        return ["*"], why
    if not patterns:
        return [], "no change reaches a rule"
    return sorted(patterns), f"rules {' '.join(sorted(patterns))}"


def read_walks(path: str) -> List[Dict[str, str]]:
    return header_tsv.read(path)


def price(walks: List[Dict[str, str]], patterns: List[str]) -> Tuple[int, float, int, float]:
    """(families reached, their seconds, every family, every family's seconds)."""
    every = sum(float(w["seconds"].replace(",", ".")) for w in walks)
    if "*" in patterns:
        return len(walks), every, len(walks), every
    hit = [w for w in walks if attribution.matches(w["rules"].split() if w.get("rules") else [], patterns)]
    return len(hit), sum(float(w["seconds"].replace(",", ".")) for w in hit), len(walks), every


def main(argv: Sequence[str], files: Files) -> int:
    p = argparse.ArgumentParser(description="the family check's reach")
    sub = p.add_subparsers(dest="cmd", required=True)
    r = sub.add_parser("reach")
    r.add_argument("--repo", required=True)
    r.add_argument("--base", required=True)
    r.add_argument("--head", required=True)
    r.add_argument("--out", required=True)
    c = sub.add_parser("price")
    c.add_argument("--walks", required=True)
    c.add_argument("--reach", required=True)
    a = p.parse_args(argv)
    try:
        if a.cmd == "reach":
            patterns, why = reach(a.repo, a.base, a.head, files)
            files.write_text(a.out, "".join(x + "\n" for x in patterns))
            print(f"reach: {'ALL' if '*' in patterns else len(patterns)} ({why})")
        else:
            patterns = [x.strip() for x in files.read_text(a.reach).splitlines() if x.strip()]
            n, seconds, total, every = price(read_walks(a.walks), patterns)
            print(f"price: {n} of {total} families, {seconds:.0f} of {every:.0f} s of walking")
    except (OSError, KeyError, ValueError, subprocess.CalledProcessError) as e:
        print(f"family_reach.py: {e}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
