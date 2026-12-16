#!/usr/bin/env python3
"""THE DESIGN RULES GATE (CLAUDE.md, "Design rules"): the general rule core's rules, ONE implementation over every
language's modules (extractors.py: Scala, Python, JS/TS), held to test/resources/design-baseline.tsv by the ratchet
engine every quality ratchet uses (scripts/ci/baseline_ratchet.py): what is past a rule today is frozen and may only
fall; a new row, or a frozen row rising, fails whatever the commit says (THE NEW-CODE RULE, the owner, 2026-12-16: "fix all
or exempt with reason") -- a key kept on purpose is a dated row of test/resources/design-exemptions.tsv, whose row added or
loosened carries the kind's trailer below; the one other way up is a split's (below).

  Naming:    suffix, abbreviation <file>:<name>          naming.py (and permutations BLOCK, action names warn)
  Design:    optional-boolean <file> (a three-state boolean: optional_booleans.py; every language);
             thread-local <file> (`threading.local`, `contextvars.ContextVar`: thread_locals.py; Python);
             effect, state, import-io <file>; effect <file>:<files|storage|network>   design_lint.py (Python, JS/TS)
             mixed <file>:<function> (an effect and decisions in one function)    design_lint.py (every language)
  Coupling:  fanout <file> (collaborators only), databag <file>:<type>, datafanout <file>   collaborators.py
             distance, unplaced, dircycle <directory>, layer <from>-><to>                    packages.py
  A `Coupling: split of <X> into <A>[, <B>]` commit may raise its importers' fan-out where splits.py proves the use
  moved from X into the pieces (the owner, 2026-11-27: the split credit for importers); nothing else of it rises, and no
  other `Coupling:` trailer raises a Coupling kind (SPEC's trailer_prefix).
  An exemption (test/resources/design-exemptions.tsv: kind, key, added date, a SPECIFIC why -- coupling_reasons.py's
  lint -- and its LIMIT, the value it was exempted at) admits one NEW row up to its limit and no further; its row added
  or loosened carries the kind's trailer too, and a fall below the limit is refused until the limit is lowered.

THE INTRODUCTION (the owner, 2026-12-16: "make it a rule for new code (add ratchets where missing)"): when a rule first reads
code it did not read before -- the Twirl templates' inline scripts, the Swift and Kotlin -- today's findings there are frozen
once, as baseline rows that only fall. The push doing so adds a `scope <path prefix>` row to test/resources/design-introductions.tsv
(its date, a specific why, its limit: how many rows it freezes; the commit carries `Design:`), and in that push alone the
baseline takes up to that many NEW rows under the prefix (`fresh_under`). A scope's row stays, so no later push re-freezes it.

Scala's own fan-out, distance, layers, cycles and data guard stay project/Coupling.scala's (read from the class files);
Scala is held here for its names and its `mixed` functions (scala_names.py reads both from the text).

  design_check.py check  [--root DIR] [--range A..B]... [--languages scala,py,js,swift,kotlin]
      the asked languages' rows held (each pre-push check holds its own); exit 1 on a violation, 2 on an error
  design_check.py update [--root DIR]                                     the baseline rewritten from the measure
The blocking permutation rule and the action-name warning are naming_lint.py's, over the same modules."""
from __future__ import annotations

import argparse
import contextlib
import dataclasses
import os
import sys
import tempfile
from typing import Dict, Generator, Iterable, List, Optional, Set, Tuple

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(1, os.path.join(os.path.dirname(HERE), "ci"))
sys.path.insert(2, os.path.join(os.path.dirname(HERE), "lib"))
import baseline_ratchet  # noqa: E402
import collaborators  # noqa: E402
import design_lint  # noqa: E402
import exemptions  # noqa: E402
import extractors  # noqa: E402
import naming  # noqa: E402
import optional_booleans  # noqa: E402
import packages  # noqa: E402
import rules_table  # noqa: E402
import splits  # noqa: E402
import thread_locals  # noqa: E402
import tool_git  # noqa: E402
from model import Module  # noqa: E402

BASELINE = "test/resources/design-baseline.tsv"
TRAILERS: Dict[str, Tuple[str, ...]] = {
    "Naming": ("suffix", "abbreviation"),
    "Design": ("effect", "state", "import-io", "mixed", optional_booleans.KIND, thread_locals.KIND),
    "Coupling": ("fanout", "distance", "layer", "unplaced", "dircycle", "databag", "datafanout"),
}
UNADMITTED = TRAILERS["Naming"] + TRAILERS["Design"]  # no trailer raises them: a kept key is a design-exemptions row
ZERO_LIMITS = ("suffix", "abbreviation", "effect", "state", "import-io", "mixed", optional_booleans.KIND, thread_locals.KIND, "layer",
               "unplaced", "dircycle")
HEADER = """# THE DESIGN BASELINE (scripts/design-rules/design_check.py update writes it; the pre-push pyquality, jsquality and
# quality checks hold every push to it). Every module, name and directory of the Scala, Python and JS/TS past a
# general rule (test/resources/design-rules.tsv), frozen:
#   suffix / abbreviation <file>:<name>                 Naming:
#   effect / state / import-io <file>, effect <file>:<files|storage|network>, mixed <file>:<function>,
#   optional-boolean <file> (`Option[Boolean]`, `bool | None`, `boolean | null`, `Bool?`, `Boolean?`),
#   thread-local <file> (Python's `threading.local`, `contextvars.ContextVar`)   Design:
#   fanout <file>, databag <file>:<type>, datafanout <file>, distance / unplaced / dircycle <directory>,
#   layer <from>-><to>                                  Coupling:
# A row may only fall (update records it, no trailer); NO trailer adds or raises one (2026-12-16) -- a key kept on purpose
# is a dated row of test/resources/design-exemptions.tsv (its kind's trailer above on the commit adding it), and only a
# `Coupling: split of` commit's proven split credit raises an importer's fanout."""
HINT = ("Rename it, inject the clock / runner / settings, move the state into an object the root passes on, cut the"
        " dependency -- or keep it as a dated, specific row of test/resources/design-exemptions.tsv (its commit carrying the"
        " kind's trailer: `Naming:`, `Design:`, `Coupling: <why>`); no trailer adds a baseline row.")
SPEC = baseline_ratchet.Spec(
    title="DESIGN RULES", tool="design rules", baseline=BASELINE, header=HEADER, hint=HINT,
    update_command="scripts/design-rules/design_check.py update", held_rows="rows past a general rule",
    trailers=TRAILERS, held=lambda _: True, unadmitted=UNADMITTED, trailer_prefix=(("Coupling", "split of "),))
EXEMPTIONS = exemptions.Table(exemptions.TABLE, trailers=TRAILERS)  # the one exception model
SCOPE = "scope"
INTRODUCTIONS = exemptions.Table("test/resources/design-introductions.tsv", trailers={"Design": (SCOPE,)})  # THE INTRODUCTION
Row = Tuple[str, str, float]


def language_rows(language: str, modules: Dict[str, Module], rules: rules_table.Rules) -> List[Row]:
    out = naming.rows(modules.values(), rules) + optional_booleans.rows(modules.values()) + thread_locals.rows(modules.values())
    if language in ("swift", "kotlin"):  # mobile_facts.py's facts: the design lint and fan-out (no data types, packages or layers)
        collaborating = collaborators.collaborators(modules, rules)
        return out + design_lint.rows(modules.values(), rules) + [
            ("fanout", p, n) for p, m in sorted(modules.items()) if (n := collaborators.fanout(m, collaborating)) > rules.limit("fanout")]
    if language == "scala":  # its coupling, data, mixed and other design measures are the build's (project/Coupling.scala,
        return out           # project/MixedEffects.scala with the quality module: scala-mixed-baseline.tsv)
    collaborating = collaborators.collaborators(modules, rules)
    out += design_lint.rows(modules.values(), rules)
    out += [("fanout", p, n) for p, m in sorted(modules.items())
            if (n := collaborators.fanout(m, collaborating)) > rules.limit("fanout")]
    out += collaborators.rows(modules, rules)
    if language == "js":  # its directory cycles are the JS/TS quality ratchet's `cycle` rows already
        return out + [r for r in packages.rows(language, modules, collaborating, rules) if r[0] != "dircycle"]
    out += packages.rows(language, modules, collaborating, rules)
    return out


def limits(rules: rules_table.Rules) -> List[Row]:
    out: List[Row] = [("limit", kind, 0) for kind in ZERO_LIMITS]
    return out + [("limit", kind, rules.limit(kind)) for kind in ("fanout", "distance", "databag", "datafanout")]


def measured_rows(git: tool_git.Git, args: argparse.Namespace) -> List[Row]:
    """Every row past a rule of the asked languages, the exempted ones too."""
    rules = rules_table.load(git.root)
    found = extractors.by_language(git, languages(args), args.range)
    return [r for language, modules in found.items() for r in language_rows(language, modules, rules)]


def current_rows(git: tool_git.Git, measured: List[Row]) -> List[Row]:
    """The rows the baseline holds: the limits, then every measured row but the exempted ones."""
    admitted = exemptions.keys(git.root)
    return limits(rules_table.load(git.root)) + [r for r in measured if (r[0], r[1]) not in admitted]


def exemption_problems(args: argparse.Namespace, measured: List[Row]) -> List[str]:
    """The exemption table's refusals: its rows' lint, rows added or loosened without the kind's trailer, and every
    exempted key of the asked languages measured off its limit; and the introductions' rows' lint and trailers."""
    asked = languages(args)
    introductions = exemptions.parse(exemptions.text_of(args.root, INTRODUCTIONS.path))
    return (exemptions.refusals(EXEMPTIONS, exemptions.text_of(args.root), {(kind, key): value for kind, key, value in measured},
                                args.range, lambda key: extractors.language_of(key) in asked)
            + [f"{INTRODUCTIONS.path}: {p}" for p in exemptions.row_problems(introductions)]
            + [f"{INTRODUCTIONS.path}: {kind} {key}: not a {SCOPE} row" for kind, key in sorted(introductions) if kind != SCOPE]
            + exemptions.trailer_problems(args.range, INTRODUCTIONS.trailers, INTRODUCTIONS.path))


def scopes_in(text: Optional[str]) -> Dict[str, float]:
    """An introductions table's scopes (none where there is no table): path prefix -> its limit (the rows it freezes)."""
    return {key: limit for (kind, key), limit in exemptions.limits(text or "").items() if kind == SCOPE and limit is not None}


def introduced(now: Dict[str, float], before: List[Dict[str, float]]) -> Dict[str, float]:
    """The scopes of `now` some base in `before` did not have: those the push introduces."""
    return {scope: limit for scope, limit in now.items() if any(scope not in base for base in before)}


def under(key: str, scope: str) -> bool:
    """Whether every source of a baseline key (`<path>[:<name>]`, a directory, `<from>-><to>`) lies under `scope`."""
    return all(part.split(":", 1)[0].startswith(scope) for part in key.split("->"))


def fresh_under(scopes: Dict[str, float]):  # -> baseline_ratchet.Spec's fresh
    """A baseline row NEW under a scope the push introduces is admitted while that scope's new rows number at most its
    limit; every other new row is growth, as before."""
    def fresh(kind: str, key: str, old: baseline_ratchet.Rows, new: baseline_ratchet.Rows, _follows: baseline_ratchet.Follows) -> bool:
        scope = next((s for s in scopes if under(key, s)), None)
        added = [k for k in new if scope is not None and k[0] != "limit" and k not in old and under(k[1], scope)]
        return scope is not None and len(added) <= scopes[scope]
    return fresh


def pushed_bases(ranges: List[str], fork: Optional[str]) -> List[str]:
    """Where the push starts: each range's base; for `update` (no range), the branch's `fork` from origin/main, else HEAD."""
    return [rng.split("..")[0] for rng in ranges] or [fork or "HEAD"]


def introduced_scopes(git: tool_git.Git, ranges: List[str]) -> Dict[str, float]:
    """The scopes this push introduces (THE INTRODUCTION): the table's rows absent at a base of the push."""
    repo = tool_git.SubprocessGitRepo(git)
    now = scopes_in(exemptions.text_of(git.root, INTRODUCTIONS.path))
    bases = pushed_bases(ranges, repo.merge_base("HEAD", "origin/main"))
    return introduced(now, [scopes_in(repo.show(base, INTRODUCTIONS.path)) for base in bases])


def write(rows: Iterable[Row], path: str) -> None:
    with open(path, "w", encoding="utf-8") as f:
        f.write("".join(f"{k}\t{key}\t{baseline_ratchet.show(v)}\n" for k, key, v in rows))


def languages(args: argparse.Namespace) -> Set[str]:
    asked = set(args.languages.split(","))
    if args.command == "update" and asked != set(extractors.LANGUAGES):
        raise ValueError("update measures every language (the baseline holds them all): drop --languages")
    return asked


@contextlib.contextmanager
def revision_tree(git: tool_git.Git, rev: str) -> Generator[tool_git.Git, None, None]:
    """A detached worktree of `rev` under the repository's own git directory, removed after: the tree the split credit
    measures a side of the commit in."""
    common = os.path.join(git.root, git.text("rev-parse", "--git-common-dir").strip())
    tree = os.path.join(common, "design-split", git.text("rev-parse", rev).strip())
    git.text("worktree", "add", "-q", "--detach", tree, rev)
    try:
        yield tool_git.Git(git.runner, git.env, tree)
    finally:
        git.ok("worktree", "remove", "--force", tree, quiet=True)


def measured_side(git: tool_git.Git, asked: Set[str], rules: rules_table.Rules) -> Tuple[splits.Modules, Set[str], Dict[str, int]]:
    """One side of a split commit: its modules, the collaborators among them and each module's fan-out."""
    modules = {p: m for found in extractors.by_language(git, asked, []).values() for p, m in found.items()}
    collaborating = collaborators.collaborators(modules, rules)
    return modules, collaborating, {p: collaborators.fanout(m, collaborating) for p, m in modules.items()}


def split_check_for(git: tool_git.Git, asked: Set[str]):  # -> baseline_ratchet.Spec's split_check
    """The split credit (splits.py) over both sides of a `split of` commit, measured from its trees."""
    def check(sha: str, values: List[str], grown: List[baseline_ratchet.Grown]) -> List[str]:
        rules = rules_table.load(git.root)
        held = {extractors.language_of(key) for _kind, key, _old, _new in grown} & asked
        with revision_tree(git, f"{sha}^") as before, revision_tree(git, sha) as after:
            base, head = measured_side(before, held, rules), measured_side(after, held, rules)
        return splits.refusals_any(values, grown, ((base[0], head[0]), (base[1], head[1]), (base[2], head[2])))
    return check


def spec_for(asked: Set[str], git: tool_git.Git, ranges: List[str]) -> baseline_ratchet.Spec:
    """SPEC holding only the asked languages' rows (a Python push measures no JS, and leaves its rows be), with the
    split credit judging a `split of` commit's importers and the scopes the push introduces freezing their rows."""
    def held(part: str) -> bool:
        return extractors.language_of(part) in asked

    return dataclasses.replace(SPEC, held=held, split_check=split_check_for(git, asked),
                               fresh=fresh_under(introduced_scopes(git, ranges)))


def ratchet(git: tool_git.Git, args: argparse.Namespace) -> int:
    measured = measured_rows(git, args)
    problems = exemption_problems(args, measured)
    for p in problems:
        print(f"DESIGN EXEMPTION REFUSED: {p}")
    with tempfile.TemporaryDirectory(prefix="design-") as out:
        current = os.path.join(out, "current.tsv")
        write(current_rows(git, measured), current)
        status = baseline_ratchet.run(spec_for(languages(args), git, args.range), args.command, current, args.range)
    return 1 if problems and status == 0 else status


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("command", choices=("check", "update"))
    parser.add_argument("--root", default=os.path.dirname(os.path.dirname(HERE)))
    parser.add_argument("--range", action="append", default=[])
    parser.add_argument("--languages", default=",".join(extractors.LANGUAGES), help="check: the languages held")
    args = parser.parse_args(argv)
    args.root = os.path.abspath(args.root)
    os.chdir(args.root)
    git = tool_git.Git.here(args.root)  # the composition root: the one runner and environment every reader is handed
    try:
        return ratchet(git, args)
    except (OSError, ValueError, RuntimeError, tool_git.Failed) as e:
        print(f"design_check: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
