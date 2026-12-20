#!/usr/bin/env python3
"""THE PYTHON QUALITY RATCHET (the pre-push `pyquality` check; CLAUDE.md, "Code quality ratchets"): the repository's
Python tools' measures (scripts/py-quality-report --check: every `.py` and extension-less Python tool under HELD_ROOTS:
scripts/, .github/scripts/, infra/bin/, infra/nix/bin/, infra/nix/files/, android/scripts/, ios/scripts/) may not grow past test/resources/py-quality-baseline.tsv -- the JS/TS ratchet's model and engine
(baseline_ratchet.py). NO trailer adds or raises a row any more (the owner, 2026-12-16: "fix all or exempt with reason"): a
key kept on purpose is a dated row of test/resources/quality-exceptions.tsv (quality_ratchet.QUALITY_EXCEPTIONS), whose commit
carries the kind's trailer below; the rows here only fall:

  Complexity:   cognitive, cyclomatic, inner-defs     <file>:<function>[#n] (no line: an edit above never re-keys it)
  Length:       method-lines <file>:<function>[#n], file-lines <file>
  Duplication:  copies <file>|<file>... (the copies of every clone group spanning exactly those files), clone-tokens
  Coupling:     cycle <member>|<member>... (fan-out and distance are the design rules': scripts/design-rules/)
  Typing:       pyright <file> (its ANNOTATION DEBT: reportUnknown*, reportMissingParameterType, reportMissingTypeArgument;
                a new file has none)
  (no trailer)  pyright-other: every OTHER strict pyright error rule (reportArgumentType, reportReturnType, reportAttributeAccess,
                reportUnused*, ...): limit 0 and NO row, ever -- refused outright like nosync's `sync-use`: no `Typing:` trailer,
                exemption or --update admits one (the owner, 2026-12-07: "don't allow these to raise for any reason in the future")
  (no trailer)  family <file>:<Root>, and its family-clones / -concepts / -bypass / -over-limit / -drift: a family of
                implementations (a Protocol or ABC and every class reaching it, scripts/lib/family_measure/families.py), EVERY one
                recorded, frozen with its smells; a rise, or a new family past the design rules' `family-score`, is refused
                outright (the owner, 2026-12-15) -- one kept on purpose is a dated row of test/resources/family-exceptions.tsv

Self-tests (`*_test.py`) are reported, never held. THE MIGRATED TOOLS (scripts/py-quality/migrated.py: every tool of
scripts/shell-py-progress/migrate-tools.tsv and its new `.py` files) have NO row: one past a limit is refused whatever
the baseline or a trailer says -- "migrated tools stay under the bar — split it".

  py_quality_ratchet.py check --current <over-limit.tsv> --migrated <files.txt> [--range A..B ...]
                                                                              exit 1 on a violation, 2 on an error
                                                                              (files.txt: the migrated tools' files, one
                                                                              a line; `check` without it is an error, as
                                                                              scripts/py-quality-report names them)
  py_quality_ratchet.py update --current <over-limit.tsv>                     rewrite the baseline from the measure"""
from __future__ import annotations

import argparse
import dataclasses
import os
import sys
from typing import Dict, List, Optional, Set, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # the engine beside it, under `python3 -I` too
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
import quality_ratchet  # noqa: E402  (the quality exceptions' table, shared by every language)
import ci_machine  # noqa: E402

BASELINE = "test/resources/py-quality-baseline.tsv"
DEBT = "pyright"          # strict pyright's annotation debt per file: frozen rows, only falling, a rise under `Typing:`
OTHER = "pyright-other"   # every other strict error rule: limit 0, no row, no trailer admits one
FAMILY_KINDS = baseline_ratchet.FAMILY_KINDS  # families.KINDS
HELD_ROOTS = ("scripts/", ".github/scripts/", "infra/bin/", "infra/nix/bin/", "infra/nix/files/", "android/scripts/", "ios/scripts/")
TRAILERS: Dict[str, Tuple[str, ...]] = {
    "Complexity": ("cognitive", "cyclomatic", "inner-defs"),
    "Length": ("method-lines", "file-lines"),
    "Duplication": ("copies", "clone-tokens"),
    "Coupling": ("cycle",),
    "Typing": (DEBT,),
}
KINDS = tuple(kind for kinds in TRAILERS.values() for kind in kinds)  # every trailer's kind: a kept key is a quality-exceptions row
DEBT_RULES = ("reportUnknown", "reportMissingParameterType", "reportMissingTypeArgument")


def kind_of(rule: Optional[str]) -> str:
    """The kind an error of pyright's `rule` counts under (an error with no rule, a syntax error, is OTHER)."""
    return DEBT if rule is not None and rule.startswith(DEBT_RULES) else OTHER


HEADER = """# THE PYTHON QUALITY BASELINE (scripts/py-quality-report --update writes it; scripts/ci/py_quality_ratchet.py holds
# every push touching the Python tools to it). Every function, file, clone set and module of the Python under scripts/
# and .github/scripts/ past a limit, frozen, and every file's strict pyright errors:
#   limit         each kind's limit: a key without a row stays at or below it
#   cognitive / cyclomatic / inner-defs   <file>:<function>[#n]                 Complexity:
#   method-lines <file>:<function>[#n], file-lines <file>                       Length:
#   copies <file>|<file>... (clone groups spanning exactly them), clone-tokens  Duplication:
#   cycle <member>|<member>...                                                  Coupling:
#   pyright <file> (annotation debt: reportUnknown*, reportMissingParameterType, reportMissingTypeArgument)   Typing:
#   pyright-other <file> (every other strict error rule): limit 0, never a row -- no trailer admits one
#   family <file>:<Root> (every family of implementations: its score), family-clones / -concepts / -bypass / -over-limit /
#     -drift its smells: no trailer admits a rise (scripts/lib/family_measure/families.py; kept on purpose: family-exceptions.tsv)
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one, nor a limit (2026-12-16): a key kept on
# purpose is a dated row of test/resources/quality-exceptions.tsv (its kind's trailer on the commit adding it; a family's:
# family-exceptions.tsv). Self-tests are reported, not held."""
HINT = ("Split the function or file, extract the clone, cut the import, type it -- or keep it as a dated, specific row of"
        " test/resources/quality-exceptions.tsv (its commit carrying the kind's trailer: `Complexity:`, `Length:`, `Duplication:`,"
        " `Coupling:`, `Typing: <why>`); no trailer adds a baseline row. A `pyright-other` error (any strict rule but the annotation debt)"
        " is fixed, never recorded: no trailer admits it. Nor does one admit a `family` row or its smells: review the family as one"
        " (scripts/family-report --language py, scripts/ratchet-explain family <root>) -- one shared base, the fake sharing the"
        " real logic, each repeated helper folded -- or keep it on purpose with a dated row of test/resources/family-exceptions.tsv.")


def held(part: str) -> bool:
    """A key's file (`<file>` or `<file>:<function>`) is a tool's under HELD_ROOTS; a self-test's
    is reported, never held."""
    path = part.split(":", 1)[0]
    return path.startswith(HELD_ROOTS) and not path.endswith("_test.py")


SPEC = baseline_ratchet.Spec(
    title="PYTHON QUALITY", tool="py quality", baseline=BASELINE, header=HEADER, hint=HINT,
    update_command="scripts/py-quality-report --update",
    held_rows="held rows past a limit; self-tests reported, not held", trailers=TRAILERS, held=held,
    unadmitted=(OTHER,) + FAMILY_KINDS + KINDS,  # no trailer admits any rise (2026-12-16): fixed, or a dated quality-exceptions row
    exceptions=quality_ratchet.QUALITY_EXCEPTIONS, exception_owns=quality_ratchet.owner("py"),
    fresh=baseline_ratchet.new_family_within_limit, records_every_row=baseline_ratchet.FAMILY_KINDS)  # every family recorded; a new one within the limit admitted


MIGRATED_HINT = ("migrated tools stay under the bar — split it (a tool of scripts/shell-py-progress/migrate-tools.tsv"
                 " and its new files, scripts/py-quality/migrated.py: no baseline row or trailer admits one)")


def spec_for(migrated: Set[str]) -> baseline_ratchet.Spec:
    """SPEC with the migrated tools' files strict: none of their rows past a limit is admitted."""
    def strict(part: str) -> bool:
        return part.split(":", 1)[0] in migrated

    return dataclasses.replace(SPEC, strict=strict, strict_hint=MIGRATED_HINT)


def main(argv: List[str]) -> int:
    parser = argparse.ArgumentParser(description="The Python quality ratchet (scripts/py-quality-report --check).")
    parser.add_argument("command", choices=("check", "update"))
    parser.add_argument("--current", required=True)
    parser.add_argument("--range", action="append", default=[])
    parser.add_argument("--migrated", help="the migrated tools' files, one a line (required by `check`)")
    args = parser.parse_args(argv)
    if args.command == "update":
        return baseline_ratchet.run(SPEC, args.command, args.current, args.range, trailers.checkout())
    if args.migrated is None:
        print("py quality: `check` needs --migrated <files.txt>: without the migrated tools' files the strict rule"
              " (no row admits one past a limit) would silently not apply", file=sys.stderr)
        return 2
    try:
        files = {line.strip() for line in ci_machine.lines(args.migrated, encoding="utf-8") if line.strip()}
    except OSError as e:
        print(f"py quality: {e}", file=sys.stderr)
        return 2
    return baseline_ratchet.run(spec_for(files), args.command, args.current, args.range, trailers.checkout())


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
