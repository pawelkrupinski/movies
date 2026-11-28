#!/usr/bin/env python3
"""READ A CONVERGENCE RUN'S BISECT REQUESTS (.github/workflows/convergence-bisect.yml, plan job, the `requests` step; a `run:`
block until 2026-11-28). The red run, as GitHub records it, must be a run of SUITE (its conclusion is not read: it was still
in progress when its last job dispatched this). Writes to $GITHUB_OUTPUT its `head-sha` and `red-run` (its url) and, for a
run on main, the `bisect-request-*` artifact's requests: a red leg that filed none has no artifact (absent), a failed download
fails the step. A run on another branch has nothing to bisect: no requests.

  requests     the request files' objects, a JSON array (`[]` for none)
  countries    each request's country, a JSON array
  by-country   the requests keyed by their country, a JSON object (`{}` for none)

  plan_bisect_requests.py        env: GH_REPO, RUN, SUITE, GITHUB_OUTPUT (+ GH_TOKEN)"""
from __future__ import annotations

import json
import os
import sys
from typing import Any, Callable, Dict, List, Mapping, Sequence, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path[:0] = [HERE, os.path.join(os.path.dirname(HERE), "lib")]
import ci_machine  # noqa: E402
from seams.tool_files import Files  # noqa: E402

GH_OPTIONAL = os.path.join(HERE, "gh-optional.sh")
REQUESTS = "requests"


def compact(value: Any) -> str:
    return json.dumps(value, separators=(",", ":"), ensure_ascii=False)


def request_objects(files: Files) -> List[Any]:
    """Every JSON document of every request file, in path order."""
    decoder, found = json.JSONDecoder(), []  # type: json.JSONDecoder, List[Any]
    for path in (path for path in files.under(REQUESTS) if path.endswith(".json")):
        text, at = files.read_text(path), 0
        while True:
            at += len(text[at:]) - len(text[at:].lstrip())
            if at >= len(text):
                break
            value, at = decoder.raw_decode(text, at)
            found.append(value)
    return found


def outputs_for(requests: Sequence[Any]) -> List[str]:
    by_country: Dict[str, Any] = {}
    for request in requests:
        by_country[request["country"]] = request
    return [f"requests={compact(list(requests))}", f"countries={compact([request['country'] for request in requests])}",
            f"by-country={compact(by_country)}"]


def plan(env: Mapping[str, str], run: Callable[[Sequence[str]], Tuple[int, str]], files: Files,
         say: Callable[[str], None]) -> List[str]:
    """The `$GITHUB_OUTPUT` lines; SystemExit(1) when the run is not a SUITE run."""
    status, text = run(["gh", "api", f"repos/{env['GH_REPO']}/actions/runs/{env['RUN']}"])
    record = json.loads(text) if status == 0 and text.strip() else {}
    name = record.get("name") or ""
    if name != env["SUITE"]:
        say(f"::error::run {env['RUN']} is a '{name}' run, not '{env['SUITE']}'")
        raise SystemExit(1)
    lines = [f"head-sha={record.get('head_sha') or ''}", f"red-run={record.get('html_url') or ''}"]
    if record.get("head_branch") != "main":
        say(f"run {env['RUN']} is on {record.get('head_branch')}, not main — nothing to bisect")
        return lines + outputs_for([])
    files.make_directories(REQUESTS)
    status, present = run([GH_OPTIONAL, "run", "download", env["RUN"], "--pattern", "bisect-request-*", "--dir", REQUESTS])
    if status != 0:
        raise SystemExit(status)
    say(f"bisect requests artifact: {present.strip()}")
    requests = request_objects(files)
    say(f"bisect requests: {compact(requests)}")
    return lines + outputs_for(requests)


def process(argv: Sequence[str]) -> Tuple[int, str]:
    done = ci_machine.run(argv, stdout=ci_machine.PIPE)
    return done.returncode, done.stdout or ""


def main() -> int:
    """The composition root: the environment, gh and the disk."""
    env, files = ci_machine.environment(), Files.here()
    lines = plan(env, process, files, print)
    files.append_text(env["GITHUB_OUTPUT"], "".join(line + "\n" for line in lines))
    return 0


if __name__ == "__main__":
    sys.exit(main())
