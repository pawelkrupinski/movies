"""The coupling exemption table as the weekly list reads it (the one exception model's columns, `kind pattern added why
limit`: scripts/design-rules/coupling_exemptions.py lints every row and holds each loosening to its trailer;
the library's bytecode/Coupling.scala's Exemptions.parse judges the shape): the rows an agent added."""
from __future__ import annotations

from typing import Dict, List, Tuple

FAN_OUT_KINDS = ("root", "registry", "config", "class")  # the library's bytecode/Coupling.scala's Exemptions.FanOutKinds
# The rows held to AN AGENT'S ROW ADDED: every fan-out kind, and `package` (one package's distance, by its role).
ADMITTED_KINDS = FAN_OUT_KINDS + ("package",)
ALL_KINDS = FAN_OUT_KINDS + ("foundation", "package")  # every kind the table may hold (Coupling.Exemptions.DistanceKinds too)

def exemption_columns(text: str) -> Dict[Tuple[str, str], List[str]]:
    """The exemption table's admitted rows (fan-out and package), (kind, pattern) -> all its columns (kind, pattern, added, why, limit)."""
    return {(cols[0], cols[1]): cols for cols in (line.split("\t") for line in text.splitlines()
                                                  if line.strip() and not line.startswith("#"))
            if len(cols) >= 5 and cols[0] in ADMITTED_KINDS}
