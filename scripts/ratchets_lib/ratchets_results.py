#!/usr/bin/env python3
# Purpose: Main's ratchets results artifact: runs the python-engine ratchet gates with RATCHETS_RESULTS_DIR set, then writes ratchets-results.json
"""THE RATCHETS RESULTS ARTIFACT (CLAUDE.md, "Shared ratchets library"): each gate below runs as the pre-push hook runs it, with
`RATCHETS_RESULTS_DIR` in its environment, so it records the rows it judged (the library's measured_rows.py); then
`ratchets.results` folds the recorded rows into ONE JSON document, which .github/workflows/ratchets-results.yml uploads as
`ratchets-results-<sha>` for the ratchets web page. A MEASUREMENT, NEVER A GATE: a gate that refuses or cannot run is said
(`results: <gate>: exit N`) and its rows are what it recorded, or "could not measure" in the document; the hook judges, this
step reports. Exit 0 when the document was written, 2 when it was not.

  ratchets_results.py --out FILE --dir DIR     (DIR is made fresh by the caller; the gates record under it)

With `--jvm DIR` (the job that compiles the Scala: ratchets_results_jvm.py) the concept and Scala warnings gates run too, and the Scala ratchets' rows,
which `--sbt-command DIR` says how to export into DIR, are handed to the writer as `--gate`s. `--sbt-command DIR` prints that command."""
from __future__ import annotations

import argparse
import functools
import os
import sys
from typing import Callable, Dict, List, Mapping, Optional, Sequence

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # ratchets_path beside it
import ratchets_path  # noqa: E402

ratchets_path.enable()  # the shared library (vendor/ratchets)
from ratchets import measured_rows, tool_process  # noqa: E402
from ratchets.seams.tool_files import Files  # noqa: E402
import ratchets_results_jvm  # noqa: E402

GATES = (
    ("scripts/py-quality-report", "--check"),
    ("scripts/js-quality-report", "--check"),
    ("scripts/config-quality-report", "--check"),
    ("scripts/mobile-quality-report", "--check"),
    ("scripts/nosync-report", "--check"),
    ("python3", "-B", "scripts/design-rules/shell_gate.py", "check"),
    ("python3", "-B", "scripts/design-rules/design_check.py", "check"),
)
CONCEPT_GATE = ("python3", "-B", "-m", "ratchets.concept_gate", "check")  # over the units the sbt export wrote, not scripts/concept-gate's sbt-warm
WARNINGS_GATE = ("python3", "-B", "-m", "ratchets.scala_warnings", "check")  # over the lint compile's warnings files the sbt export wrote
LIBRARY = os.path.join("vendor", "ratchets", "python")


def gate_commands(env: Mapping[str, str], directory: str, with_concepts: bool) -> List[tool_process.Command]:
    recording = dict(env, **{measured_rows.ENVIRONMENT: directory}, PYTHONPATH=LIBRARY)
    return [tool_process.Command(list(argv), recording) for argv in GATES + ((CONCEPT_GATE, WARNINGS_GATE) if with_concepts else ())]


def results_command(env: Mapping[str, str], directory: str, out: str, gates: Sequence[str] = ()) -> tool_process.Command:
    return tool_process.Command(["python3", "-B", "-m", "ratchets.results", "--out", out, "--from-dir", directory, *gates],
                                dict(env, PYTHONPATH=LIBRARY))


def said(command: tool_process.Command, code: int) -> None:
    if code != 0:
        print(f"results: {' '.join(command.argv)}: exit {code}", flush=True)


def run(runner: tool_process.Runner, env: Mapping[str, str], directory: str, out: str, scala: Optional[Callable[[], List[str]]]) -> int:
    """The gates, then the writer; `scala` (the Scala gates' `--gate` arguments, asked after the gates ran) is None where nothing was exported."""
    for command in gate_commands(env, directory, scala is not None):
        said(command, runner.run(command))
    return runner.run(results_command(env, directory, out, [] if scala is None else scala()))


def arguments(argv: Sequence[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--out")
    parser.add_argument("--dir")
    parser.add_argument("--jvm", help="the directory the sbt export wrote the Scala rows in")
    parser.add_argument("--sbt-command", metavar="DIR", help="print the sbt command that exports the Scala rows into DIR")
    args = parser.parse_args(argv)
    if not args.sbt_command and not (args.out and args.dir):
        parser.error("--out and --dir are required")
    return args


def main(argv: Optional[Sequence[str]] = None) -> int:
    """The composition point: the environment read once, the real runner."""
    args = arguments(sys.argv[1:] if argv is None else argv)
    if args.sbt_command:
        print(ratchets_results_jvm.sbt_command(os.path.abspath(args.sbt_command), os.getcwd()))
        return 0
    env: Dict[str, str] = tool_process.environment()
    directory, jvm = os.path.abspath(args.dir), None if args.jvm is None else os.path.abspath(args.jvm)
    scala = None if jvm is None else functools.partial(ratchets_results_jvm.scala_gates, Files.here(), directory, jvm)
    return run(tool_process.SubprocessRunner(), env, directory, args.out, scala)


if __name__ == "__main__":
    sys.exit(main())
