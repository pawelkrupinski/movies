#!/usr/bin/env python3
"""THE DRIFT HARNESS'S A/A SELF-TEST (identity-and-convergence review 2026-11-06, P5; the owner approved it).

WHY. The differential drift gate compares head vs base under the same harness, so a harness that is itself not a function
of its inputs (the shared rng that changed what a change asked) reads as the resolver's defect: 13 convergence episodes,
~71 red hours, harness-bug. An A/A run -- the harness at one commit replayed twice against ITSELF -- has nothing a
resolver change could move, so any difference is the harness's own fault, and fails as such.

WHERE. In main's Identity takes (identity-takes.yml, the takes rows' workflow since 2026-11-08), AFTER landing, never in pre-push or `agentctl land`: the
preflight runs `decide`, and when the push changed a path of .github/harness-aa-paths.txt each leg adds two rows,
`takes-drift-aa-pass0|1 (<country>)`, side by side, each running scripts/ci/identity-drift-check.sh once on the group-1
seeds with DRIFT_BASE=<head> (no base replay: base and head are one commit), then `judge`; Identity takes' `takes-drift-aa` job then
compares the two passes' TSVs (scripts/ci/drift-replays-compare.sh) as `takes-drift-aa (<country>)` and `judge`s that;
and one row `takes-aa (<country>)`, the
takes check's own harness (scripts/ci/identity-takes-check.sh with TAKES_AA=true: the head resolved and its final takes
replayed twice, in two checkouts, nothing reused from the store), then `takes`. A push touching no harness path runs no
such row: it costs nothing elsewhere. The rows are registered `unproven` in .github/gating-checks.tsv until their first
green run on main, so a red there reports and holds no push until then.

usage: harness_aa.py decide --head SHA [--since SHA] [--paths FILE]
         prints `harness-aa=true|false` and `harness-aa-paths=<changed harness paths>` (GITHUB_OUTPUT lines): the range is
         since..head, `since` the previous convergence run's head on main; empty, unknown or not an ancestor: head's parent.
       harness_aa.py since --run-id ID < gh-run-list.json
         prints the head of the newest convergence run on main before run ID that ran (`gh run list --json
         databaseId,headSha,conclusion` on stdin): never a CANCELLED one (a queued run a newer push replaced -- its push's
         harness change would fall outside every run's range), a skipped one, or a newer one; empty when none is listed.
       harness_aa.py judge --cc CC --code N --verdict FILE
         the A/A row's drift-check exit N: 0 PASS; 1 with a `not deterministic` verdict: HARNESS FAULT (exit 1); 1
         otherwise (a divergence: the head's own, judged by takes-drift): a notice, exit 0; anything else: exit 2.
       harness_aa.py takes --cc CC --a DIR --b DIR
         THE TAKES HARNESS'S A/A (the `takes-aa` row: identity-takes-check.sh with TAKES_AA=true resolves and replays the
         head twice over one recording, against itself): DIR/decisions-CC.jsonl (the model's takes) and
         DIR/ratchet-takes.tsv (the final takes) of the two sides. Any listing whose take differs at all -- lost, changed or
         gained -- is HARNESS FAULT (exit 1), never a move to judge or accept; the same: PASS (0); a side unreadable: 2.
       harness_aa.py moved --cc CC --a DIR --b DIR
         prints `moved` when any take differs between the two sides, `unmoved` when none does, `unknown` when a side cannot
         be read (the takes check's skip-gate shadow); exit 0.
Tested by harness_aa_test.py.
"""
from __future__ import annotations

import csv
import io
import json
import os
import sys
from typing import Any, Callable, Mapping, Tuple

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "lib"))
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from data_records import records  # noqa: E402

PATHS = ".github/harness-aa-paths.txt"


def prefixes(files: Files, path: str) -> list[str]:
    lines = files.read_text(path).splitlines()
    return [line.strip() for line in lines if line.strip() and not line.lstrip().startswith("#")]


def range_base(head: str, since: str, since_is_ancestor: bool) -> str:
    """The range's base: `since` when it is an ancestor of the head, else the head's parent."""
    return since if since and since_is_ancestor else f"{head}^"


def watched_hits(diff_stdout: str, watched: list[str]) -> list[str]:
    """The changed paths under a watched prefix, sorted."""
    return sorted(p for p in diff_stdout.split("\n") if p and any(p.startswith(w) for w in watched))


def is_ancestor(since: str, head: str) -> bool:
    """Whether `since` names a commit that is an ancestor of the head."""
    return bool(since) and tool_git.Git.here().ok("merge-base", "--is-ancestor", since, head, quiet=True)


def unknown_since(since: str, head: str, ancestor: bool) -> str:
    """What to say of a `since` that is unknown here or no ancestor ("" when it is fine or none)."""
    if since and not ancestor:
        return f"harness-aa: {since[:12]} is unknown here or no ancestor of {head[:12]}: judging the parent alone"
    return ""


def verdict_lines(hit: list[str]) -> str:
    """The two output lines: whether a watched path changed, and which."""
    return f"harness-aa={'true' if hit else 'false'}\nharness-aa-paths={' '.join(hit)}"


def decide(files: Files, head: str, since: str, paths_file: str) -> int:
    ancestor = is_ancestor(since, head)
    base = range_base(head, since, ancestor)
    unknown = unknown_since(since, head, ancestor)
    if unknown:
        print(unknown, file=sys.stderr)
    diff = tool_git.Git.here().call("diff", "--name-only", "--no-renames", base, head, quiet=True)
    if diff.code != 0:
        print(f"harness-aa: could not diff {base}..{head}: {diff.stderr.strip()}", file=sys.stderr)
        return 2
    watched = prefixes(files, paths_file)
    hit = watched_hits(diff.stdout, watched)
    print(verdict_lines(hit))
    return 0


def since(run_id: int, runs: list[dict[str, Any]]) -> str:
    earlier = [r for r in runs if int(r.get("databaseId") or 0) < run_id
               and (r.get("conclusion") or "") not in ("cancelled", "skipped")]
    return max(earlier, key=lambda r: int(r["databaseId"]))["headSha"] if earlier else ""


def judge(files: Files, cc: str, code: int, verdict_file: str) -> int:
    try:
        verdict = files.read_text(verdict_file).strip()
    except OSError:
        verdict = ""
    line, rc = judgement(cc, code, verdict)
    print(line)
    return rc


def judgement(cc: str, code: int, verdict: str) -> tuple[str, int]:
    """The A/A row's line and exit for the drift check's exit `code` and the verdict text it left ("" for none)."""
    title = f"harness A/A ({cc})"
    if code == 0:
        return f"{title}: PASS -- two replays of the head against itself wrote the same drift and flips TSVs", 0
    if code == 1 and verdict.startswith("not deterministic"):
        return (f"::error title={title}::HARNESS FAULT, not the resolver's: {verdict} -- the head replayed twice against "
                "itself (base = head) must be identical; fix the harness (docs/design/identity-no-drift.md, \"The A/A self-test\")"), 1
    if code == 1:
        return (f"::notice title={title}::the A/A replays agree; the head's own verdict ({verdict or 'see the log'}) is "
                "takes-drift's to judge, not this row's"), 0
    return f"::error title={title}::the drift check could not run (exit {code}): nothing was judged", 2


def takes_of(files: Files, side: str, cc: str) -> tuple[dict[str, Any], dict[Tuple[str, str, str], Tuple[Any, Any]]]:
    """A side's takes: the model's {listing key: film} and the final {(country, venue, raw title): (status, film)}."""
    decisions = records(files.read_text(os.path.join(side, f"decisions-{cc}.jsonl")))
    model = {d["key"]: d.get("film") for d in map(json.loads, filter(str.strip, decisions))}
    ratchet = io.StringIO(files.read_text(os.path.join(side, "ratchet-takes.tsv")), newline="")
    final = {(r["country"], r["venue"], r["rawTitle"]): (r.get("status"), r.get("film"))
             for r in csv.DictReader(ratchet, delimiter="\t")}
    return model, final


def differing(a: Mapping[Any, Any], b: Mapping[Any, Any]) -> list[Any]:
    return sorted((k for k in a.keys() | b.keys() if a.get(k, "absent") != b.get(k, "absent")), key=str)


def takes_differences(files: Files, a: str, b: str, cc: str) -> tuple[list[Any], list[Any]] | None:
    """The listings whose model take and whose final take differ between the sides; None when a side cannot be read."""
    try:
        (am, af), (bm, bf) = takes_of(files, a, cc), takes_of(files, b, cc)
    except (OSError, ValueError, KeyError):
        return None
    return differing(am, bm), differing(af, bf)


def takes(files: Files, cc: str, a: str, b: str) -> int:
    title = f"harness A/A ({cc})"
    found = takes_differences(files, a, b, cc)
    if found is None:
        print(f"::error title={title}::a side's takes could not be read ({a}, {b}): nothing was judged")
        return 2
    model, final = found
    if not model and not final:
        print(f"{title}: PASS -- the head resolved and replayed twice against itself took every listing alike")
        return 0
    named = "; ".join(str(k) for k in (model + final)[:5])
    print(f"::error title={title}::HARNESS FAULT, not the resolver's: {len(model)} model take(s) and {len(final)} final "
          f"take(s) differ between two runs of the head against itself (first: {named}) -- the takes check must be a "
          "function of its commit and recording; fix the harness (docs/design/identity-no-drift.md, \"The A/A self-test\")")
    return 1


def moved(files: Files, cc: str, a: str, b: str) -> int:
    found = takes_differences(files, a, b, cc)
    print("unknown" if found is None else "moved" if found[0] or found[1] else "unmoved")
    return 0


DOCSTRING = __doc__ or ""  # None under python -OO


def _options(rest: list[str]) -> dict[str, str]:
    """{option: value} of `--name value` pairs; ValueError names an argument that is no pair."""
    opts = {}
    while rest:
        if not rest[0].startswith("--") or len(rest) < 2:
            raise ValueError(rest[0])
        opts[rest[0][2:]] = rest[1]
        rest = rest[2:]
    return opts


def _decide(opts: dict[str, str], files: Files) -> int:
    return decide(files, opts["head"], opts.get("since", ""), opts.get("paths", PATHS))


def _since(opts: dict[str, str], files: Files) -> int:
    print(since(int(opts["run-id"]), json.load(sys.stdin)))
    return 0


def _takes(opts: dict[str, str], files: Files) -> int:
    return takes(files, opts["cc"], opts["a"], opts["b"])


def _moved(opts: dict[str, str], files: Files) -> int:
    return moved(files, opts["cc"], opts["a"], opts["b"])


def _judge(opts: dict[str, str], files: Files) -> int:
    return judge(files, opts["cc"], int(opts["code"]), opts["verdict"])


COMMANDS: dict[str, Callable[[dict[str, str], Files], int]] = {
    "decide": _decide, "since": _since, "takes": _takes, "moved": _moved, "judge": _judge}


def _run(command: str, opts: dict[str, str], files: Files) -> int:
    """The command's handler (any other name is `judge`'s, as before)."""
    return COMMANDS.get(command, _judge)(opts, files)


def main(argv: list[str], files: Files) -> int:
    usage = DOCSTRING.split("usage: ", 1)[1].split("Tested by", 1)[0]
    if not argv or argv[0] not in ("decide", "since", "judge", "takes", "moved"):
        print(f"usage: {usage}", file=sys.stderr)
        return 2
    try:
        opts = _options(argv[1:])
    except ValueError as e:
        print(f"harness-aa: unknown argument {str(e)!r}", file=sys.stderr)
        return 2
    try:
        return _run(argv[0], opts, files)
    except (KeyError, ValueError) as e:
        print(f"harness-aa: missing or bad argument {e}\nusage: {usage}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
