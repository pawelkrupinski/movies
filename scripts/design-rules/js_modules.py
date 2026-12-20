#!/usr/bin/env python3
"""Movies' design-modules js extractor (what the switch lane commits as scripts/design-rules/js_modules.py): the production JS/TS's
module facts plus the Twirl templates' inline scripts, as one JSON array on stdout, run from the checkout's root."""
import json
import os
import subprocess
import sys
import tempfile
from typing import Any, Dict, List

ROOT = os.getcwd()
sys.path.insert(0, os.path.join(ROOT, "scripts", "lib"))
from seams.tool_files import Files  # noqa: E402
from web_templates import twirl_scripts  # noqa: E402

AREAS = os.path.join(ROOT, "scripts", "js-quality", "ratchet-areas.tsv")
JS_ROOTS = ("web/src/main/assets/js", "infra/version-dashboard/src", "web/src/main/twirl")
SELF_TESTS = (".test.js", ".test.ts", ".spec.ts")


def measured(root: str) -> List[Dict[str, Any]]:
    with tempfile.TemporaryDirectory(prefix="design-js-") as out:
        done = subprocess.run([os.path.join(ROOT, "scripts", "js-quality-report"), "--root", root, "--areas", AREAS, "--out", out],
                              capture_output=True, text=True)
        if done.returncode != 0:
            sys.exit(f"scripts/js-quality-report exited {done.returncode}: {done.stderr.strip()[-400:]}")
        with open(os.path.join(out, "modules.json"), encoding="utf-8") as handle:
            rows: List[Dict[str, Any]] = json.load(handle)
            return rows


def main() -> int:
    if not any(os.path.isdir(os.path.join(ROOT, d)) for d in JS_ROOTS):
        print("[]")
        return 0
    rows = measured(ROOT)
    with tempfile.TemporaryDirectory(prefix="design-twirl-") as scratch:
        if twirl_scripts.materialize(Files.here(), ROOT, scratch) > 0:
            rows += measured(scratch)
    print(json.dumps([r for r in rows if not str(r["path"]).endswith(SELF_TESTS)]))
    return 0


if __name__ == "__main__":
    sys.exit(main())
