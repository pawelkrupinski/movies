"""THE DESIGN MEASURE: every language's modules read by the general rule core (naming, optional booleans, thread locals, the
design lint, fan-out, data guard, packages), as the `(kind, key, value)` rows design_check.py holds to the baseline. No
baseline, exemption or trailer logic lives here: that is the gate's (design_check.py)."""
from __future__ import annotations

import os
import sys
from typing import Dict, List, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import collaborators  # noqa: E402
import design_lint  # noqa: E402
import extractors  # noqa: E402
import naming  # noqa: E402
import optional_booleans  # noqa: E402
import packages  # noqa: E402
import rules_table  # noqa: E402
import thread_locals  # noqa: E402
import tool_git  # noqa: E402
from model import Module  # noqa: E402
from seams.tool_files import Files  # noqa: E402

Row = Tuple[str, str, float]


def language_rows(language: str, modules: Dict[str, Module], rules: rules_table.Rules) -> List[Row]:
    """Every row of one language's modules past a rule, the exempted ones too."""
    out = naming.rows(modules.values(), rules) + optional_booleans.rows(modules.values()) + thread_locals.rows(modules.values())
    if language in ("swift", "kotlin"):  # mobile_facts.py's facts: the design lint and fan-out (no data types, packages or layers)
        collaborating = collaborators.collaborators(modules, rules)
        return out + design_lint.rows(modules.values(), rules) + [
            ("fanout", p, n) for p, m in sorted(modules.items()) if (n := collaborators.fanout(m, collaborating)) > rules.limit("fanout")]
    if language == "scala":  # its coupling, data, mixed and other design measures are the build's (project/Coupling.scala,
        return out           # project/MixedEffects.scala with the quality module: scala-mixed-baseline.tsv)
    collaborating = collaborators.collaborators(modules, rules)
    out += design_lint.rows(modules.values(), rules)
    out += [("fanout", p, n) for p, m in sorted(modules.items())
            if (n := collaborators.fanout(m, collaborating)) > rules.limit("fanout")]
    out += collaborators.rows(modules, rules)
    if language == "js":  # its directory cycles are the JS/TS quality ratchet's `cycle` rows already
        return out + [r for r in packages.rows(language, modules, collaborating, rules) if r[0] != "dircycle"]
    out += packages.rows(language, modules, collaborating, rules)
    return out


def measured_side(git: tool_git.Git, files: Files, asked: Set[str], rules: rules_table.Rules) -> Tuple[Dict[str, Module], Set[str], Dict[str, int]]:
    """One side of a split commit: its modules, the collaborators among them and each module's fan-out."""
    modules = {p: m for found in extractors.by_language(git, files, asked, []).values() for p, m in found.items()}
    collaborating = collaborators.collaborators(modules, rules)
    return modules, collaborating, {p: collaborators.fanout(m, collaborating) for p, m in modules.items()}
