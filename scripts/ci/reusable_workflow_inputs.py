#!/usr/bin/env python3
"""Every call of a reusable workflow (`uses: ./.github/workflows/<file>.yml`) hands it inputs its `on.workflow_call`
declares: no input the callee lacks, every required one without a default, and no string where it takes a number or a
boolean. GitHub answers a call that breaks any of these by dropping it -- the caller's job never appears, the run
fails with no failed job and no annotation (Identity takes #1, run 42515079814: the rows' "55" and "true" strings).

Usage: reusable_workflow_inputs.py [workflow dir]   (default: this repository's .github/workflows) -- prints each
problem, exits 1 on any. A value that is one whole `${{ }}` expression is typed by GitHub when it runs and passes, unless
the expression is a quoted literal; a literal is typed as YAML types it."""

from __future__ import annotations

import os
import re
import sys
from dataclasses import dataclass
from typing import Dict, Iterator, List, Mapping, Optional, Sequence, Tuple

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ci_machine  # noqa: E402

LOCAL_CALL = re.compile(r"^\./\.github/workflows/([\w.-]+\.ya?ml)$")
WHOLE_EXPRESSION = re.compile(r"^\$\{\{(.*)}}$", re.S)
QUOTED = re.compile(r"""^\s*(?:'(?:[^']|'')*'|"[^"]*")\s*$""")
NUMBER = re.compile(r"^[-+]?(\d+(\.\d*)?|\.\d+)([eE][-+]?\d+)?$")


Entry = Tuple[str, List[str]]  # a block mapping's entry: its inline value, the lines nested under it


@dataclass(frozen=True)
class Input:
    """One input a reusable workflow's `on.workflow_call` declares."""
    type: str
    required: bool
    default: bool  # whether it declares a default


def read(path: str) -> str:
    return ci_machine.read_text(path)


# What a line holds that hides a `#`, or is one: an expression `${{ }}`, a quoted string (to the line's end when never
# closed), or a `#` at the line's start or after whitespace.
_LINE_TOKEN = re.compile(r"\$\{\{.*?(?:\}\}|$)|'[^']*'?|\"[^\"]*\"?|(?:(?<=[ \t])|^)#")


def strip_comment(line: str) -> str:
    """`line` without a trailing `# comment` (one outside quotes and `${{ }}`), and a whole-comment line as empty."""
    comment = next((m for m in _LINE_TOKEN.finditer(line) if m.group() == "#"), None)
    return line.rstrip() if comment is None else line[:comment.start()].rstrip()


def mapping(raw: Sequence[str]) -> Dict[str, Entry]:
    """A block mapping's entries at its first line's indent, as {key: (inline value, the lines nested under it)}."""
    stripped = [strip_comment(l) for l in raw]
    lines = [l for l in stripped if l.strip()]
    if not lines:
        return {}
    indent = len(lines[0]) - len(lines[0].lstrip())
    out: Dict[str, Entry] = {}
    key: Optional[str] = None
    for line in lines:
        here = len(line) - len(line.lstrip())
        if here == indent and not line.lstrip().startswith("- "):
            k, _, v = line.strip().partition(":")
            key = k.strip().strip("'\"")
            out[key] = (v.strip(), [])
        elif here > indent and key is not None:
            out[key][1].append(line)
    return out


def scalar(value: str) -> Tuple[str, str]:
    """A literal as YAML types it: ('string'|'number'|'boolean', the text)."""
    if QUOTED.match(value):
        return "string", value.strip()[1:-1]
    if value in ("true", "false", "True", "False", "TRUE", "FALSE"):
        return "boolean", value
    if NUMBER.match(value):
        return "number", value
    return "string", value


def declared_inputs(text: str) -> Optional[Dict[str, Input]]:
    """{name: its Input} of a workflow's `on.workflow_call.inputs`; None for a workflow not reusable."""
    top = mapping(text.split("\n"))
    on = top.get("on") or top.get("true")  # YAML 1.1 reads a bare `on` as true
    if on is None:
        return None
    call = mapping(on[1]).get("workflow_call")
    if call is None:
        return None
    inputs = mapping(call[1]).get("inputs")
    out: Dict[str, Input] = {}
    for name, (_, body) in mapping(inputs[1] if inputs else []).items():
        fields = {k: v for k, (v, _) in mapping(body).items()}
        out[name] = Input(fields.get("type", "string"), fields.get("required") == "true", "default" in fields)
    return out


def calls(text: str) -> Iterator[Tuple[str, str, Dict[str, str]]]:
    """(job, callee file, {input: value}) for each job of `text` that calls a local reusable workflow."""
    jobs = mapping(text.split("\n")).get("jobs")
    for job, (_, body) in mapping(jobs[1] if jobs else []).items():
        keys = mapping(body)
        uses = LOCAL_CALL.match(keys.get("uses", ("", []))[0].strip("'\""))
        if not uses:
            continue
        with_ = keys.get("with")
        given = {k: (v if v not in ("|", ">", "|-", ">-") else "\n".join(l.strip() for l in nested))
                 for k, (v, nested) in mapping(with_[1] if with_ else []).items()}
        yield job, uses.group(1), given


def value_problem(kind: str, value: str) -> Optional[str]:
    """Why `value` cannot be handed to an input of type `kind`, or None."""
    if kind not in ("number", "boolean"):
        return None
    whole = WHOLE_EXPRESSION.match(value.strip())
    if whole:
        return f"a quoted literal {whole.group(1).strip()} to a {kind} input" if QUOTED.match(whole.group(1)) else None
    typed, _ = scalar(value.strip())
    return None if typed == kind else f"{value.strip()!r} (a {typed}) to a {kind} input"


MATRIX_REFERENCE = re.compile(r"^\$\{\{\s*matrix\.([\w-]+)\s*}}$")
PYTHON_TYPES = {"number": (int, float), "boolean": (bool,)}


def _matrix_row_problems(name: str, key: str, kind: str, rows: Sequence[Mapping[str, object]]) -> List[str]:
    """The rows whose `key` is no `kind` (a number or boolean input `name` is handed `matrix.<key>`)."""
    found: List[str] = []
    for row in rows:
        got = row.get(key)
        if not isinstance(got, PYTHON_TYPES[kind]) or (kind == "number" and isinstance(got, bool)):
            found.append(f"row {row.get('code', row)}: `{name}` takes matrix.{key} = {got!r}, not a {kind}")
    return found


def matrix_problems(given: Mapping[str, str], declared: Mapping[str, Input], rows: Sequence[Mapping[str, object]]) -> List[str]:
    """A planned matrix's rows (a preflight's JSON, typed only when it runs) against the inputs: each `${{ matrix.k }}`
    handed to a number or boolean input must be one in every row -- a JSON "55" or "true" is a string."""
    found: List[str] = []
    for name, value in sorted(given.items()):
        ref, spec = MATRIX_REFERENCE.match(value.strip()), declared.get(name)
        kind = spec.type if spec else None
        if ref and kind is not None and kind in PYTHON_TYPES:
            found += _matrix_row_problems(name, ref.group(1), kind, rows)
    return found


def _input_problems(where: str, declared: Mapping[str, Input], given: Mapping[str, str]) -> List[str]:
    """What one call gets wrong of the callee's declared inputs: one it does not declare, a required one missing, a value
    of the wrong type."""
    found = [f"{where} with `{name}`, an input it does not declare" for name in sorted(set(given) - set(declared))]
    for name, spec in sorted(declared.items()):
        if spec.required and not spec.default and name not in given:
            found.append(f"{where} without `{name}`, which it requires")
        elif name in given and (why := value_problem(spec.type, given[name])):
            found.append(f"{where} passing `{name}` {why}")
    return found


def _call_problems(where: str, callee: str, texts: Dict[str, str], given: Dict[str, str]) -> List[str]:
    """What one call of `callee` gets wrong: no such workflow, no `workflow_call`, or its inputs."""
    if callee not in texts:
        return [f"{where}, which does not exist"]
    declared = declared_inputs(texts[callee])
    if declared is None:
        return [f"{where}, which declares no `on: workflow_call`"]
    return _input_problems(where, declared, given)


def _workflow_texts(workflow_dir: str) -> Dict[str, str]:
    return {os.path.basename(p): read(p) for p in ci_machine.glob(os.path.join(workflow_dir, "*.y*ml"))}


def problems(workflow_dir: str) -> List[str]:
    return problems_of(_workflow_texts(workflow_dir))


def problems_of(texts: Dict[str, str]) -> List[str]:
    """The problems of every reusable-workflow call among the workflows' texts ({file name: text})."""
    return [found for caller, text in texts.items() for job, callee, given in calls(text)
            for found in _call_problems(f"{caller}: job {job} calls {callee}", callee, texts, given)]


def main(argv: Sequence[str]) -> int:
    found = problems(argv[0] if argv else os.path.join(ROOT, ".github/workflows"))
    for line in found:
        print(line)
    return 1 if found else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
