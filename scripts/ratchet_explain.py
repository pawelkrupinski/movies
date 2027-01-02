#!/usr/bin/env python3
"""The ratchet explainer (CLAUDE.md, "Code quality ratchets"): why a Scala measure counts a row, read from the measure's own output.

THE RATCHET EXPLAINER (CLAUDE.md, "Code quality ratchets"): WHY a Scala ratchet row counts, read from what the measure
itself wrote -- never a second reading of the code. A suspected false positive is checked here first; a confirmed one is
fixed by adding its pair to the measures' negative fixtures (the shared ratchets library's fixtures).

  scripts/ratchet-explain <kind> <key> [--from DIR]

  mixed <path>:<Owner.method>        its effect sites (path:line, each site's path to IO, `through` when it only arms a
                                     task), its decisions (path:line, what) and the dispatch left out of its count
  clock-reads | repeat-reads <key>   the chain's reads: where, the frame (method) making each, its entry and path to IO
  swallowed-error | boolean-parameter | parameters <path>:<Owner.method>, partial-call <path>
                                     each instance counted: where, and what it is (ratchets.quality.Safety)
  list-empty | list-append <path>    each `List.empty` / append to a List: where, and what it is (ratchets.quality.ListEmpties, ListAppends)
  string-id <path>                   each id declared a bare String / Int / Long: where, its name and type (ratchets.quality.TypedIds)
  hand-json <path>                   each JSON read by hand: where, and how (ratchets.quality.HandJson)
  hand-release <path>                each `finally` releasing by hand what its method opened (ratchets.quality.HandReleases)
  value-class-lambda <path>          each lambda over a value class that crashes once eta-reduced (ratchets.quality.ValueClassLambdas)
  point-marker <path>  each misplaced `thePoint { }` (ratchets.quality.PointMarkers)
  port-bare-impl | private-transport | port-subclass-client <path>
                                     each link of a port's chain off its forwarding base, transport built by hand or client
                                     subclassing the port: where, and what (ratchets.quality.PortDecorators)
  catch-all | impl-suffix | magic-duration | println | await-unsafe | raw-sql | pool-creation | loop-query
  | default-boolean | default-collaborator <path>
                                     each instance a per-source rule counts: where, and what (ratchets.quality.SourceRules)
  construction-io <path>:<Type>      the sites its body reaches IO from while it is built: where, the body's method, the path to IO
  family <root FQN>                  a family of implementations: its score and components, its dominant component and why,
                                     its top contributing members, then its bases, members, the clones between members,
                                     repeated concepts, bypassing members, methods over a limit and drifting fakes
                                     (ratchets.quality.Families, ratchets.quality.FamilyReport)
  family <path>:<Root>               the same for a Python Protocol / ABC or a JS/TS interface (keyed by its source; the
                                     measure scripts/family-report --language py|js, the language read from the path, its
                                     rows py-quality-baseline.tsv / js-quality-baseline.tsv, kept ones family-exceptions.tsv)
  fanout <class>                     the collaborators counted, each with its verdict's reason (collaborators.tsv)
  datafanout <class>                 the data types counted
  databag <type>                     the types a data type references, each with its verdict
  ce <package>                       the outside packages counted, with the class references behind each

then the frozen baseline row and any exception-table row covering the key (scala-mixed-exceptions.tsv,
coupling-exemptions.tsv). A key may be given by its unique ending (`Owner.method`, a class's simple name).

The measure runs in this checkout's kept sbt server: `scripts/quality-report --out` (explain.tsv, effects.tsv) for the
first four kinds, `scripts/coupling-report --out` (fanouts.tsv, shapes.tsv, edges.tsv, collaborators.tsv) for the
rest. `--from DIR` reads an earlier `--out DIR` instead, in a second. Exit 0 explained, 1 the key is no row of that
kind (the candidates said), 2 a usage error or a failed measure."""
from __future__ import annotations

import fnmatch
import os
import sys
from collections import OrderedDict
from dataclasses import dataclass
from typing import Callable, Dict, List, Optional, Sequence, Tuple

sys.path[:0] = [os.path.join(os.path.dirname(os.path.abspath(__file__)), name) for name in ("lib", "ratchets_lib", "ci")]
import ratchets_path  # noqa: E402

ratchets_path.enable()
import design_rules  # noqa: E402
import opt_in_kinds  # noqa: E402
from ratchets import family_rows  # noqa: E402
from processes import machine  # noqa: E402
import tool_process  # noqa: E402
from cli import tool_cli  # noqa: E402
from seams.tool_files import Files  # noqa: E402

TOOL = "ratchet-explain"
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SAFETY_KINDS = ("swallowed-error", "partial-call", "boolean-parameter", "parameters", "list-empty", "list-append")
PORT_KINDS = ("port-bare-impl", "private-transport", "port-subclass-client")
SOURCE_RULE_KINDS = ("catch-all", "impl-suffix", "magic-duration", "println", "await-unsafe", "raw-sql", "pool-creation", "loop-query", "default-boolean", "default-collaborator")
QUALITY_KINDS = ("mixed", "clock-reads", "repeat-reads", "construction-io") + SAFETY_KINDS + ("string-id", "hand-json", "value-class-lambda", "point-marker") + opt_in_kinds.KINDS + PORT_KINDS + SOURCE_RULE_KINDS + ("family",)
COUPLING_KINDS = ("fanout", "datafanout", "databag", "ce")
# each measure: its tool, and the baseline and exception tables its rows are held to
MEASURES = {"quality": ("quality-report", "test/resources/scala-mixed-baseline.tsv", "test/resources/scala-mixed-exceptions.tsv"),
            "coupling": ("coupling-report", "test/resources/coupling-baseline.tsv", "test/resources/coupling-exemptions.tsv")}
SAFETY_BASELINE = "test/resources/scala-safety-baseline.tsv"  # the safety kinds' baseline (their exceptions: the quality table)
TYPED_IDS_BASELINE = "test/resources/scala-typed-ids-baseline.tsv"  # string-id's baseline (its exceptions: the quality table)
HAND_JSON_BASELINE = "test/resources/scala-hand-json-baseline.tsv"  # hand-json's baseline (its two exceptions, the JSON-LD flattening and TmdbStore: the quality table)
FINDING_KINDS = SAFETY_KINDS + ("string-id", "hand-json", "value-class-lambda", "point-marker") + opt_in_kinds.KINDS + PORT_KINDS + SOURCE_RULE_KINDS  # the kinds explained by their findings
# a kind held to a baseline of its own, not its measure's
BASELINES = {**{kind: SAFETY_BASELINE for kind in SAFETY_KINDS}, "string-id": TYPED_IDS_BASELINE, "hand-json": HAND_JSON_BASELINE,
             "value-class-lambda": "test/resources/scala-value-class-baseline.tsv",
             **opt_in_kinds.BASELINE_OF,
             **{kind: "test/resources/scala-point-markers-baseline.tsv" for kind in ("point-marker",)},
             "construction-io": "test/resources/scala-construction-baseline.tsv", "family": "test/resources/scala-family-baseline.tsv",
             **{kind: "test/resources/scala-ports-baseline.tsv" for kind in PORT_KINDS},
             **{kind: "test/resources/scala-source-rules-baseline.tsv" for kind in SOURCE_RULE_KINDS},
             "default-boolean": "test/resources/scala-source-rules-baseline.tsv", "default-collaborator": "test/resources/scala-source-rules-baseline.tsv"}


class Usage(Exception):
    """A command line it does not take: its message said, exit 2."""


@dataclass(frozen=True)
class Request:
    kind: str
    key: str
    source: str  # an earlier --out directory, or "" to measure

    @property
    def measure(self) -> str:
        return "quality" if self.kind in QUALITY_KINDS else "coupling"


# a Python or JS/TS family's measure, baseline and table of kept ones
FAMILY_BASELINES = {"py": "test/resources/py-quality-baseline.tsv", "js": "test/resources/js-quality-baseline.tsv"}


def family_language(kind: str, key: str) -> str:
    """A family key's language: a source path's (`scripts/lib/tool_process.py:Runner` py, `src/a.ts:Api` js), else Scala's FQN."""
    if kind != "family" or ":" not in key:
        return "scala"
    return family_rows.language_of(key)


def request(argv: Sequence[str]) -> Optional[Request]:
    """The request; None when --help asked for the header."""
    if any(a in ("-h", "--help") for a in argv):
        return None
    words = list(argv)
    source = ""
    if "--from" in words:
        at = words.index("--from")
        if at + 1 >= len(words):
            raise Usage("--from needs a directory")
        source = words[at + 1]
        del words[at:at + 2]
    if len(words) != 2 or words[0] not in QUALITY_KINDS + COUPLING_KINDS or not words[1]:
        raise Usage(f"<kind> <key> [--from DIR], kind one of {', '.join(QUALITY_KINDS + COUPLING_KINDS)}")
    return Request(words[0], words[1], source)


# ── the pure reading: the measure's files in, the explanation's lines out ──

def rows(text: str) -> List[List[str]]:
    """A TSV's rows, comments and blank lines left out."""
    return [line.split("\t") for line in text.splitlines() if line.strip() and not line.startswith("#")]


def resolve(key: str, keys: Sequence[str]) -> Tuple[Optional[str], List[str]]:
    """The key itself, else the one key ending in it (after a `:`, `.` or `/`); otherwise None and the candidates."""
    if key in keys:
        return key, []
    ending = [k for k in keys if any(k.endswith(sep + key) for sep in (":", ".", "/"))]
    if len(ending) == 1:
        return ending[0], []
    return None, sorted(set(ending)) if ending else sorted({k for k in keys if key in k})[:10]


def cell(row: Sequence[str], at: int) -> str:
    return row[at] if len(row) > at else ""


def value_of(table: str, kind: str, key: str) -> str:
    """The value of the `kind key value` row of a table, "" when it has none."""
    return next((cell(r, 2) for r in rows(table) if cell(r, 0) == kind and cell(r, 1) == key), "")


def covers(row: Sequence[str], kind: str, key: str) -> bool:
    """Whether an exception-table row covers the key: a mixed table's of its kind, a coupling one's any (its kinds are
    the row's role: root, registry, class...); a coupling key may be a `*` pattern."""
    return fnmatch.fnmatchcase(key, cell(row, 1)) and (cell(row, 0) == kind or kind not in QUALITY_KINDS)


def held(kind: str, key: str, baseline: str, exceptions: str) -> List[str]:
    """The kind's limit, the key's frozen baseline row, and every exception-table row covering it."""
    limit, frozen = value_of(baseline, "limit", kind), value_of(baseline, kind, key)
    covering = [f"exception: {r[0]} {r[1]} ({cell(r, 2)}) limit {cell(r, 4) or '-'}: {cell(r, 3)}"
                for r in rows(exceptions) if covers(r, kind, key)]
    return [f"limit: {limit or '(none in the baseline)'}", f"baseline: {frozen + ' (frozen)' if frozen else 'no row'}"] + \
        (covering or ["exception: none"])


def explain_mixed(key: str, lines: List[List[str]]) -> List[str]:
    """A mixed method's sites, decisions and dispatch left out (explain.tsv's `mixed` lines of the key)."""
    def what(w: str) -> List[List[str]]:
        return [r for r in lines if r[2] == w]
    sites, decisions, dispatched = what("site"), what("decision"), what("dispatch")
    left = sum(int(r[4].lstrip("-")) for r in dispatched)
    out = [f"mixed {key}: {1 + len(decisions) - left} counted decisions (1 + {len(decisions)} decisions - {left} dispatched)",
           f"  effect sites ({len(sites)}):"]
    out += [f"    {r[3]}  {r[4]}{'  [task: ' + r[5] + ']' if len(r) > 5 and r[5] else ''}" for r in sites]
    out.append(f"  decisions ({len(decisions)}):")
    out += [f"    {r[3]}  {r[4]}" for r in decisions]
    if dispatched:
        out.append("  left out of the count (a straight dispatch on a pure decision's result):")
        out += [f"    {r[3]}  {r[4]} on {r[5]}" for r in dispatched]
    return out


def explain_chain(kind: str, key: str, lines: List[List[str]]) -> List[str]:
    """A chain's reads, grouped by what each reads (the clock, or a read's entry), each with the frame making it."""
    groups: "OrderedDict[str, List[List[str]]]" = OrderedDict()
    for r in lines:
        groups.setdefault("the wall clock" if kind == "clock-reads" else r[5], []).append(r)
    out = [f"{kind} {key}: {len(lines)} reads in its call chain"]
    for source, reads in groups.items():
        out.append(f"  {source} ({len(reads)}):")
        out += [f"    {r[3]}  in {r[4]}{'  [task: ' + r[7] + ']' if len(r) > 7 and r[7] else ''}\n      {r[6]}" for r in reads]
    return out


def verdicts(collaborators: str) -> Dict[str, Tuple[str, str]]:
    """collaborators.tsv: each type's verdict (data or collaborator) and why."""
    return {r[0]: (r[1], r[2] if len(r) > 2 else "") for r in rows(collaborators) if len(r) >= 2}


def verdict_of(name: str, verdict: Dict[str, Tuple[str, str]]) -> str:
    """A type's verdict and why; for a data type, the collaborators nested in it (its object `X$`, a nested `X$Y`), which
    a use of it may be (a nested type is judged by itself)."""
    kind, why = verdict.get(name, ("?", "no verdict recorded"))
    said = f"{kind}{': ' + why if why else ''}"
    nested = [f"{n}: {w}" for n, (k, w) in sorted(verdict.items()) if n.startswith(name + "$") and k == "collaborator"]
    return said + "".join(f"\n      nested collaborator {n}" for n in nested) if kind == "data" else said


def explain_types(title: str, targets: Sequence[str], verdict: Dict[str, Tuple[str, str]]) -> List[str]:
    """A list of types counted, each with its verdict and why."""
    return [f"{title}: {len(targets)}"] + [f"  {t}  {verdict_of(t, verdict)}" for t in sorted(targets)]


def explain_ce(package: str, edges: str) -> List[str]:
    """A package's outside packages, each with the class references behind it (edges.tsv)."""
    by: "OrderedDict[str, List[str]]" = OrderedDict()
    for pair, refs in ((r[0], r[1]) for r in rows(edges) if len(r) >= 2):
        source, _, target = pair.partition("->")
        if source == package and target != package:
            by.setdefault(target, []).append(refs)
    out = [f"ce {package}: {len(by)} outside packages"]
    for target in sorted(by):
        refs = by[target]
        out.append(f"  {target} ({len(refs)} references): {', '.join(refs[:3])}{f', +{len(refs) - 3} more' if len(refs) > 3 else ''}")
    return out


# each coupling kind: the file whose first column keys its rows, and how a resolved key's explanation is read from the files
def _targets_of(name: str) -> Callable[[str, Dict[str, str]], List[str]]:
    def read(key: str, files: Dict[str, str]) -> List[str]:
        row = next(r for r in rows(files[name]) if r[0] == key)
        return [t for t in (row[2] if len(row) > 2 else "").split(",") if t]
    return read


def _referenced(key: str, files: Dict[str, str]) -> List[str]:
    return sorted({r[1].partition("->")[2] for r in rows(files["edges.tsv"]) if len(r) >= 2 and r[1].partition("->")[0] == key})


def _datafanout_rows(files: Dict[str, str]) -> List[List[str]]:
    """shapes.tsv's `datafanout <class> <count> <data types>` lines as the `<class> <count> <types>` rows fanouts.tsv has."""
    return [r[1:] for r in rows(files["shapes.tsv"]) if r and r[0] == "datafanout"]


def _datafanout_targets(key: str, files: Dict[str, str]) -> List[str]:
    row = next(r for r in _datafanout_rows(files) if r[0] == key)
    return [t for t in (row[2] if len(row) > 2 else "").split(",") if t]


COUPLING = {"fanout": ("fanouts.tsv", "collaborators counted", _targets_of("fanouts.tsv")),
            "datafanout": ("shapes.tsv", "data types counted", _datafanout_targets),
            "databag": ("collaborators.tsv", "types referenced", _referenced)}


def coupling_keys(kind: str, files: Dict[str, str]) -> List[str]:
    if kind == "ce":
        return sorted({r[0].partition("->")[0] for r in rows(files["edges.tsv"]) if r})
    keyed = [r[0] for r in (_datafanout_rows(files) if kind == "datafanout" else rows(files[COUPLING[kind][0]]))]
    return [k for k in keyed if kind != "databag" or verdicts(files["collaborators.tsv"]).get(k, ("",))[0] == "data"]


def explain_findings(kind: str, key: str, lines: List[List[str]]) -> List[str]:
    """A safety row's instances, each where it is and what it is."""
    return [f"{kind} {key}: {len(lines)} counted"] + [f"    {r[3]}  {cell(r, 4)}" for r in lines]


def explain_construction(key: str, lines: List[List[str]]) -> List[str]:
    """A type's construction sites (explain.tsv's `construction-io` lines of the key): where, the body's method, the path to IO."""
    out = [f"construction-io {key}: {len({r[3] for r in lines})} sites reach IO while it is built"]
    return out + [f"    {r[3]}  in {cell(r, 4)}\n      {cell(r, 5)}" for r in lines]


# a family's findings, in the order they print, each with its heading
FAMILY_SECTIONS = (("dominant", "dominant component"), ("contributor", "top contributing members"),
                   ("branch", "branches (the family under each base)"),
                   ("base", "bases"), ("forwarding-base", "forwarding bases"), ("member", "members"),
                   ("clone", "clones between members"), ("concept", "repeated concepts"), ("bypass", "bypassing members"),
                   ("over-limit", "methods past a limit"), ("drift", "fakes drifting from production"))


def explain_family(key: str, lines: List[List[str]]) -> List[str]:
    """A family's score, then each kind of finding behind it (explain.tsv's `family` lines of the key)."""
    score = next((cell(r, 4) for r in lines if r[2] == "score"), "?")
    out = [f"family {key}: score {score}"]
    for what, title in FAMILY_SECTIONS:
        found = [r for r in lines if r[2] == what]
        if found:
            out.append(f"  {title} ({len(found)}):")
            out += [f"    {cell(r, 3)}  {cell(r, 4)}" for r in found]
    return out


def quality_body(r: Request, key: str, lines: List[List[str]]) -> List[str]:
    mine = [row for row in lines if row[1] == key]
    if r.kind == "family":
        return explain_family(key, mine)
    if r.kind in FINDING_KINDS:
        return explain_findings(r.kind, key, mine)
    if r.kind == "construction-io":
        return explain_construction(key, mine)
    return explain_mixed(key, mine) if r.kind == "mixed" else explain_chain(r.kind, key, mine)


def coupling_body(r: Request, key: str, files: Dict[str, str]) -> List[str]:
    if r.kind == "ce":
        return explain_ce(key, files["edges.tsv"])
    _, title, targets = COUPLING[r.kind]
    return explain_types(f"{r.kind} {key}: {title}", targets(key, files), verdicts(files["collaborators.tsv"]))


def explain(r: Request, files: Dict[str, str], baseline: str, exceptions: str) -> Tuple[int, List[str]]:
    """The explanation's exit code and lines, from the measure's files (by name) and the key's tables."""
    lines = [row for row in rows(files.get("explain.tsv", "")) if row[0] == r.kind]
    keys = sorted({row[1] for row in lines}) if r.measure == "quality" else coupling_keys(r.kind, files)
    key, candidates = resolve(r.key, keys)
    if key is None:
        said = [f"{r.key} is no {r.kind} row in this measurement" + (": did you mean" if candidates else "")]
        return 1, said + [f"  {c}" for c in candidates] + held(r.kind, r.key, baseline, exceptions)
    body = quality_body(r, key, lines) if r.measure == "quality" else coupling_body(r, key, files)
    return 0, body + held(r.kind, key, baseline, exceptions)


# ── the edges: the measure run, its files read ──

FILES = {"quality": ("explain.tsv",), "coupling": ("fanouts.tsv", "shapes.tsv", "edges.tsv", "collaborators.tsv")}


MISSING = "\0missing"  # what a measure's file not there reads as


def commands(r: Request, out: str, env: Dict[str, str]) -> List[tool_process.Command]:
    """The measure to run into `out`: none when --from names an earlier --out; a Python or JS/TS family's, the family report."""
    return [] if r.source else [tool_process.Command(measure_argv(r, out), env, cwd=ROOT)]


def measure_argv(r: Request, out: str) -> List[str]:
    """The measure's command line: the request's report into `out`, a Python or JS/TS family's the family report."""
    language = family_language(r.kind, r.key)
    if language == "scala":
        return [os.path.join(ROOT, "scripts", MEASURES[r.measure][0]), "--out", out]
    return [os.path.join(ROOT, "scripts", "family-report"), "--out", out, "--language", language]


def where_of(r: Request, out: str) -> str:
    return r.source or out


def problem(r: Request, captured: Sequence[tool_process.Captured], read: Dict[str, str], where: str) -> str:
    """Why the measure's files cannot be explained ("" when they can): the measure failed (1 is the ratchet's verdict,
    its files written), or a file is missing (an older measure's --out)."""
    failed = [c for c in captured if c.code not in (0, 1)]
    if failed:
        tail = failed[0].stdout[-2000:] + failed[0].stderr[-2000:]
        return f"{tail}{TOOL}: scripts/{MEASURES[r.measure][0]} failed ({failed[0].code})\n"
    missing = [n for n, text in read.items() if text == MISSING]
    return f"{TOOL}: {where} holds no {', '.join(missing)} (an older measure's --out?)\n" if missing else ""


def outcome(r: Request, captured: Sequence[tool_process.Captured], read: Dict[str, str], where: str,
            baseline: str, exceptions: str) -> Tuple[int, str, str]:
    """The exit code, stdout and stderr of an explanation over what the measure left."""
    said = problem(r, captured, read, where)
    if said:
        return 2, "", said
    code, lines = explain(r, read, baseline, exceptions)
    return code, "\n".join(lines) + "\n", ""


def tables_of(r: Request) -> Tuple[str, str]:
    """The baseline and the exception table holding the request's rows."""
    language = family_language(r.kind, r.key)
    if language != "scala":
        return FAMILY_BASELINES[language], design_rules.FAMILY_EXCEPTIONS
    _, measured_baseline, exceptions = MEASURES[r.measure]
    return BASELINES.get(r.kind, measured_baseline), exceptions


def captured_runs(r: Request, out: str, runner: tool_process.Runner, env: Dict[str, str]) -> List[tool_process.Captured]:
    """Each command the request runs, over the scratch directory `out`, with its output captured."""
    return [runner.capture(c) for c in commands(r, out, env)]


def read_outputs(r: Request, where: str, files: Files) -> Dict[str, str]:
    """The measure's output files under `where`, each read (MISSING for one it did not write)."""
    return {n: files.read_text_or(os.path.join(where, n), MISSING) for n in FILES[r.measure]}


def run(r: Request, files: Files, runner: tool_process.Runner, env: Dict[str, str]) -> int:
    """Read (the measure run in a scratch directory, or --from), decide (outcome), write."""
    with files.scratch(f"{TOOL}-") as out:
        captured = captured_runs(r, out, runner, env)
        where = where_of(r, out)
        read = read_outputs(r, where, files)
    baseline, exceptions = tables_of(r)
    code, said, err = outcome(r, captured, read, where, files.read_text_or(baseline, ""), files.read_text_or(exceptions, ""))
    sys.stdout.write(said)
    sys.stderr.write(err)
    return code


def main() -> int:
    r, code = tool_cli.read_or_help(TOOL, __doc__, request, sys.argv[1:], (Usage,))
    if r is None:
        return code or 0
    files = Files.here()
    if r.source:
        r = Request(r.kind, r.key, files.path(r.source))
    return run(r, Files(files.disk, ROOT), tool_process.SubprocessRunner(), dict(machine.environment()))


if __name__ == "__main__":
    sys.exit(main())
