#!/usr/bin/env python3
# Purpose: Main's ratchets results artifact: runs the python-engine ratchet gates with RATCHETS_RESULTS_DIR set, then writes ratchets-results.json
"""THE RATCHETS RESULTS ARTIFACT (CLAUDE.md, "Shared ratchets library"): each gate below runs as the pre-push hook runs it, with
`RATCHETS_RESULTS_DIR` in its environment, so it records the rows it judged (the library's measured_rows.py); then
`ratchets.results` folds the recorded rows into ONE JSON document, which Main's `test (heavy1)` row uploads as
`ratchets-results-<sha>` for the ratchets web page. A MEASUREMENT, NEVER A GATE: a gate that refuses or cannot run is said
(`results: <gate>: exit N`) and its rows are what it recorded, or "could not measure" in the document; the hook judges, this
step reports. Exit 0 when the document was written, 2 when it was not.

  ratchets_results.py --out FILE --dir DIR     (DIR is made fresh by the caller; the gates record under it)

Left out: the gates that need an sbt build (the code-quality and coupling ratchets, the concept gate): they hand their rows over
as sbt exports, which a row that runs no compile does not have."""
from __future__ import annotations

import argparse
import os
import sys
from typing import Dict, List, Mapping, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # ratchets_path beside it
import ratchets_path  # noqa: E402

ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import measured_rows, tool_process  # noqa: E402

GATES = (
    ("scripts/py-quality-report", "--check"),
    ("scripts/js-quality-report", "--check"),
    ("scripts/config-quality-report", "--check"),
    ("scripts/mobile-quality-report", "--check"),
    ("scripts/nosync-report", "--check"),
    ("python3", "-B", "scripts/design-rules/shell_gate.py", "check"),
    ("python3", "-B", "scripts/design-rules/design_check.py", "check"),
)


def gate_commands(env: Mapping[str, str], directory: str) -> List[tool_process.Command]:
    recording = dict(env, **{measured_rows.ENVIRONMENT: directory})
    return [tool_process.Command(list(argv), recording) for argv in GATES]


def results_command(env: Mapping[str, str], directory: str, out: str) -> tool_process.Command:
    return tool_process.Command(["python3", "-B", "-m", "ratchets.results", "--out", out, "--from-dir", directory],
                                dict(env, PYTHONPATH=os.path.join("vendor", "ratchets", "python")))


def run(runner: tool_process.Runner, env: Mapping[str, str], directory: str, out: str) -> int:
    for command in gate_commands(env, directory):
        code = runner.run(command)
        if code != 0:
            print(f"results: {' '.join(command.argv)}: exit {code}", flush=True)
    return runner.run(results_command(env, directory, out))


def arguments(argv: Sequence[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--out", required=True)
    parser.add_argument("--dir", required=True)
    return parser.parse_args(argv)


def main(argv: Optional[Sequence[str]] = None) -> int:
    """The composition point: the environment read once, the real runner."""
    args = arguments(sys.argv[1:] if argv is None else argv)
    env: Dict[str, str] = tool_process.environment()
    return run(tool_process.SubprocessRunner(), env, os.path.abspath(args.dir), args.out)


if __name__ == "__main__":
    sys.exit(main())
