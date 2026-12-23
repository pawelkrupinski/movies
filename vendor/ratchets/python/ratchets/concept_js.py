"""THE JS/TS/SVELTE UNITS of the concept measure: node/js-quality/concept_units.js run over the tracked sources under the registry's
`concept-js-roots`, through the js quality gate's pinned toolchain (js_tools.py; the pinned `typescript` parses them). A reader
that fails, or a source it could not read, is could not measure (RuntimeError), never fewer units."""
from __future__ import annotations

import json
import os
from typing import Any, List, Sequence

from ratchets import js_tools
from ratchets.concept_units import Unit
from ratchets.seams.tool_files import Files

EXTENSIONS = (".js", ".mjs", ".cjs", ".jsx", ".ts", ".mts", ".cts", ".tsx", ".svelte")
SCRIPT = "concept_units.js"


def is_source(path: str) -> bool:
    return path.endswith(EXTENSIONS)


def unit_of(row: Any) -> Unit:
    """One unit of the reader's JSON (ValueError naming the field a row lacks)."""
    try:
        return Unit(file=str(row["file"]), name=str(row["name"]), start=int(row["start"]), end=int(row["end"]),
                    shape=tuple(row["shape"]), lines=tuple(int(n) for n in row["lines"]), bound=tuple(row["bound"]),
                    literals=tuple(str(t) for t in row["literals"]), statements=int(row["statements"]), logic=bool(row["logic"]))
    except (KeyError, TypeError) as e:
        raise ValueError(f"{SCRIPT}: a unit without {e}: not measured") from e


def units(toolchain: js_tools.Toolchain, files: Files, root: str, paths: Sequence[str]) -> List[Unit]:
    """The units of the sources (paths relative to `root`); RuntimeError when node or the reader fails."""
    if not paths:
        return []
    installed = toolchain.ensure()
    with files.scratch("concept-js-") as scratch:
        out = os.path.join(scratch, "units.json")
        status = toolchain.run_script(installed, toolchain.script(SCRIPT), ["--root", root, "--out", out, *paths], root)
        if status != 0:
            raise RuntimeError(f"{SCRIPT} failed (node status {status}): not measured")
        rows = json.loads(files.read_text(out))
    return [unit_of(row) for row in rows]
