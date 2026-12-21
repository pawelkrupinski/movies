#!/usr/bin/env python3
"""THE METHODS A CHANGE TOUCHES, and what the refactoring tools say about each (scripts/mutation-check,
scripts/coverage-touched).

A change's production lines (every `.scala` under a deployed module's `src/main`, `git diff -U0 <base> <head>`, new
side) are met with the head's method spans (`ratchets.quality.MethodSpans`: the outermost `def`s, keyed `<path>:<Owner.method>`
as the quality ratchets key them). A method is TOUCHED when a hunk adds or changes a line in it, or deletes lines next
to one of its lines; a touched line in no method (a class body, an import) belongs to no method and is said apart.

  touched_methods.py paths <base> <head>                     the head's changed production sources, one a line
  touched_methods.py touched <base> <head> --spans <tsv>     the touched methods: path, key, first line, last line
  touched_methods.py coverage --touched <tsv> --xml <scoverage.xml>... [--below <percent>]
                                                             each touched method's statement coverage, those below the
                                                             bar (default 80) first; exit 0 (a report, never a gate)
  touched_methods.py mutation --touched <tsv> --report <stryker report.json>...
                                                             each touched method's mutants: killed, survived, no
                                                             coverage, other; every survivor with its line and
                                                             replacement; exit 0 (a report, never a gate)
"""

import argparse
import json
import os
import re
import sys
import xml.etree.ElementTree as ElementTree
from typing import Any, Dict, Iterable, Iterator, List, Match, Optional, Sequence, Set, Tuple

Span = Tuple[str, str, int, int]
Lines = Dict[str, Set[int]]   # {path: new-side lines a diff changes}
Counts = Dict[str, List[int]]  # {method key: [statements, invoked]}
MutantRow = Dict[str, Any]     # one method's mutants: the four tallies and its survivors

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "lib"))
import tool_git  # noqa: E402
from seams.tool_files import Files  # noqa: E402
from code_tools.production_scala import is_production  # noqa: E402

HUNK = re.compile(r"^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@")


def production_paths(name_only: str) -> List[str]:
    """The production sources among the paths of `git diff --name-only` text."""
    return [p for p in name_only.splitlines() if is_production(p)]


def changed_paths(repo: str, base: str, head: str) -> List[str]:
    """The production sources the head has and the range changed (added, modified or renamed to)."""
    return production_paths(tool_git.Git.here(repo).text("diff", "--name-only", "--diff-filter=AMR", "-M", base, head))


def changed_lines(diff_text: str) -> Lines:
    """{path: set of new-side lines} from `git diff -U0` text: each added or changed line, and for a hunk that only
    deletes, the lines either side of where the deleted ones were."""
    lines: Lines = {}
    path: Optional[str] = None
    for line in diff_text.splitlines():
        if line.startswith("+++ "):
            path = line[6:] if line[4:].startswith("b/") else None
        elif path is not None and (match := HUNK.match(line)):
            lines.setdefault(path, set()).update(_hunk_lines(match))
    return lines


def production_lines(lines: Lines) -> Lines:
    """The production sources' lines of a diff (a rename's old side can name a path that is none)."""
    return {p: ls for p, ls in lines.items() if is_production(p)}


def _hunk_lines(match: Match[str]) -> Iterable[int]:
    start, count = int(match.group(1)), int(match.group(2) if match.group(2) is not None else 1)
    return range(start, start + count) if count else (start, start + 1)


def range_lines(repo: str, base: str, head: str) -> Lines:
    paths = changed_paths(repo, base, head)
    if not paths:
        return {}
    return production_lines(changed_lines(tool_git.Git.here(repo).text("diff", "-U0", "-M", base, head, "--", *paths)))


def spans_of(rows: Iterable[str]) -> List[Span]:
    """The (path, key, first line, last line) spans of the tsv's rows; a blank row is none."""
    spans: List[Span] = []
    for row in rows:
        if row.strip():
            source, key, first, last = row.rstrip("\n").split("\t")
            spans.append((source, key, int(first), int(last)))
    return spans


def read_spans(files: Files, path: str) -> List[Span]:
    return spans_of(files.read_text(path).splitlines())


def touched(spans: List[Span], lines: Lines) -> Tuple[List[Span], Dict[str, List[int]]]:
    """The spans a changed line falls in, in source order; and {path: lines in no method}."""
    hit: List[Span] = []
    loose: Dict[str, List[int]] = {}
    for path, changed in sorted(lines.items()):
        own = [s for s in spans if s[0] == path]
        hit.extend(_touching(own, changed))
        outside = sorted(n for n in changed if not any(_holds(s, n) for s in own))
        if outside:
            loose[path] = outside
    return hit, loose


def _touching(own: List[Span], changed: Iterable[int]) -> List[Span]:
    return [s for s in own if any(_holds(s, n) for n in changed)]


def _holds(span: Span, line: int) -> bool:
    return span[2] <= line <= span[3]


def method_of(spans: Sequence[Span], path: str, line: int) -> Optional[Span]:
    """The touched method holding `line` of `path`, or None."""
    for span in spans:
        if span[0] == path and span[2] <= line <= span[3]:
            return span
    return None


def repo_relative(source: str, roots: Sequence[str]) -> str:
    """A report's absolute (or module-relative) source path, as a path from the repository root."""
    for root in roots:
        prefix = root.rstrip("/") + "/"
        if source.startswith(prefix):
            return source[len(prefix):]
    return source


def coverage_rows(spans: List[Span], xml_paths: Sequence[str], roots: Sequence[str]) -> Counts:
    """Each touched method's (statements, invoked) from scoverage XML reports: a statement counts once (several reports
    can carry one module's statements), invoked when any report saw it run."""
    seen: Dict[Tuple[str, Optional[str], Optional[str]], bool] = {}
    for xml_path in xml_paths:
        for key, invoked in _statements(spans, xml_path, roots):
            seen[key] = seen.get(key, False) or invoked
    counts = {s[1]: [0, 0] for s in spans}
    for (method, _, _), invoked in seen.items():
        counts[method][0] += 1
        counts[method][1] += 1 if invoked else 0
    return counts


def _statements(spans: List[Span], xml_path: str, roots: Sequence[str]) -> Iterator[Tuple[Tuple[str, Optional[str], Optional[str]], bool]]:
    """((method, start, end), invoked) of each statement of one scoverage report that lies in a touched method."""
    for statement in ElementTree.parse(xml_path).getroot().iter("statement"):
        span = method_of(spans, repo_relative(statement.get("source", ""), roots), int(statement.get("line", "0")))
        if statement.get("ignored") != "true" and span is not None:
            yield (span[1], statement.get("start"), statement.get("end")), int(statement.get("invocation-count", "0")) > 0


def _percent(c: Sequence[int]) -> Optional[float]:
    return 100.0 * c[1] / c[0] if c[0] else None


def _coverage_section(title: str, part: List[Tuple[Span, List[int]]]) -> List[str]:
    out = [title]
    if not part:
        out.append("(none)")
    for span, (total, invoked) in part:
        figure = "no statements on record" if total == 0 else f"{_percent((total, invoked)):5.1f}% ({invoked}/{total})"
        out.append(f"{figure:>28}  {span[1]}  (lines {span[2]}-{span[3]})")
    out.append("")
    return out


def coverage_report(spans: List[Span], counts: Counts, below: float) -> List[str]:
    """The report's lines: each touched method under the bar (or with no statement on record), least covered first,
    then the rest."""
    rows = [(s, counts.get(s[1], [0, 0])) for s in spans]
    low = sorted((r for r in rows if r[1][0] == 0 or (_percent(r[1]) or 0.0) < below), key=lambda r: (_percent(r[1]) or 0.0, r[0][1]))
    ok = [r for r in rows if r not in low]
    out = [f"# coverage-touched: {len(spans)} touched method(s), {len(low)} below {below:g}% statement coverage"]
    out.append("")
    for title, part in (("## below the bar (write pinning tests first)", low), ("## covered", ok)):
        out.extend(_coverage_section(title, part))
    return out


MUTANT_KINDS = ("Killed", "Survived", "NoCoverage")


def mutant_kind(status: str) -> str:
    """The tally a mutant's status goes to; a Timeout is a mutant the tests stopped (an endless loop): killed, as Stryker counts it."""
    if status == "Timeout":
        return "Killed"
    return status if status in MUTANT_KINDS else "Other"


def file_mutants(report: Dict[str, Any], roots: Sequence[str]) -> Iterator[Tuple[str, Dict[str, Any]]]:
    """(repo-relative path, mutant) of every mutant of a Stryker report."""
    base = report.get("projectRoot", "")
    for name, entry in report.get("files", {}).items():
        path = repo_relative(os.path.join(base, name) if base and not os.path.isabs(name) else name, roots)
        for mutant in entry.get("mutants", []):
            yield path, mutant


def read_reports(files: Files, paths: Sequence[str]) -> List[Dict[str, Any]]:
    """The Stryker JSON reports at `paths`."""
    return [json.loads(files.read_text(path)) for path in paths]


def mutation_rows(spans: List[Span], reports: Sequence[Dict[str, Any]], roots: Sequence[str]) -> Tuple[Dict[str, MutantRow], int]:
    """Each touched method's mutants, and the mutants of touched files outside every touched method (a count), over the
    parsed Stryker `reports`."""
    by_method: Dict[str, Dict[str, Any]] = {s[1]: {"Killed": 0, "Survived": 0, "NoCoverage": 0, "Other": 0, "survivors": []} for s in spans}
    outside = 0
    for report in reports:
        for path, mutant in file_mutants(report, roots):
            line = mutant["location"]["start"]["line"]
            span = method_of(spans, path, line)
            if span is None:
                outside += 1
                continue
            row, kind = by_method[span[1]], mutant_kind(mutant.get("status", ""))
            row[kind] += 1
            if kind in ("Survived", "NoCoverage"):
                row["survivors"].append((line, kind, mutant.get("mutatorName", ""), mutant.get("replacement", "")))
    return by_method, outside


def mutation_report(spans: List[Span], by_method: Dict[str, MutantRow], outside: int) -> List[str]:
    total = {k: sum(r[k] for r in by_method.values()) for k in ("Killed", "Survived", "NoCoverage", "Other")}
    out = [_mutation_header(len(spans), total, outside), "", "| method | killed | survived | no coverage |", "|---|---|---|---|"]
    order = sorted(spans, key=lambda s: (-(by_method[s[1]]["Survived"] + by_method[s[1]]["NoCoverage"]), s[1]))
    for span in order:
        row = by_method[span[1]]
        out.append(f"| `{span[1]}` | {row['Killed']} | {row['Survived']} | {row['NoCoverage']} |")
    survivors = [(span, s) for span in order for s in sorted(by_method[span[1]]["survivors"])]
    out.append("")
    out.append("## surviving mutants (a behaviour change no test caught)" if survivors else "## no surviving mutant")
    for span, (line, kind, mutator, replacement) in survivors:
        shown = replacement.replace("\n", " ")
        shown = shown[:97] + "..." if len(shown) > 100 else shown
        out.append(f"- {span[0]}:{line} [{kind}] {mutator}: `{shown}`  ({span[1].split(':', 1)[1]})")
    return out


def _mutation_header(touched_methods: int, total: Dict[str, int], outside: int) -> str:
    scored = total["Killed"] + total["Survived"] + total["NoCoverage"]
    score = f"{100.0 * total['Killed'] / scored:.1f}%" if scored else "n/a"
    other = f"; {total['Other']} other (compile/runtime error, ignored)" if total["Other"] else ""
    more = f"; {outside} more in the touched files outside the touched methods, not reported" if outside else ""
    return (f"# mutation-check: {touched_methods} touched method(s), {scored} mutants: {total['Killed']} killed, "
            f"{total['Survived']} survived, {total['NoCoverage']} not covered ({score} killed){other}{more}")


DOCSTRING = __doc__ or ""  # None under python -OO


def main(argv: Optional[Sequence[str]], files: Files) -> int:
    parser = argparse.ArgumentParser(prog="touched_methods.py", description=DOCSTRING.split("\n\n")[0])
    sub = parser.add_subparsers(dest="command", required=True)
    paths = sub.add_parser("paths")
    paths.add_argument("base")
    paths.add_argument("head")
    paths.add_argument("--repo", default=".")
    touch = sub.add_parser("touched")
    touch.add_argument("base")
    touch.add_argument("head")
    touch.add_argument("--spans", required=True)
    touch.add_argument("--repo", default=".")
    cov = sub.add_parser("coverage")
    cov.add_argument("--touched", required=True)
    cov.add_argument("--xml", action="append", default=[])
    cov.add_argument("--below", type=float, default=80.0)
    cov.add_argument("--root", action="append", default=[])
    mut = sub.add_parser("mutation")
    mut.add_argument("--touched", required=True)
    mut.add_argument("--report", action="append", default=[])
    mut.add_argument("--root", action="append", default=[])
    args = parser.parse_args(argv)
    if args.command == "paths":
        print("\n".join(changed_paths(args.repo, args.base, args.head)))
    elif args.command == "touched":
        hit, loose = touched(read_spans(files, args.spans), range_lines(args.repo, args.base, args.head))
        for span in hit:
            print("\t".join(map(str, span)))
        for path, lines in loose.items():
            print(f"touched_methods: {path}: lines {','.join(map(str, lines))} changed in no method", file=sys.stderr)
    elif args.command == "coverage":
        spans = read_spans(files, args.touched)
        print("\n".join(coverage_report(spans, coverage_rows(spans, args.xml, args.root), args.below)))
    elif args.command == "mutation":
        spans = read_spans(files, args.touched)
        print("\n".join(mutation_report(spans, *mutation_rows(spans, read_reports(files, args.report), args.root))))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], Files.here()))
