#!/usr/bin/env python3
# Purpose: The code-quality ratchets (the pre-push sbt check's quality step)
# THE CODE-QUALITY RATCHETS (the pre-push sbt check's quality step; CLAUDE.md, "Code quality ratchets"): the production
# code's measures (`quality/runMain ratchets.quality.QualityReport`, scripts/quality-report) may not grow past their checked-in
# baselines -- the coupling ratchet's model (scripts/ci/coupling_ratchet.py) over other measures. Each ratchet holds
# some row kinds to its own baseline, under its own trailer:
#
#   complexity   cognitive / cyclomatic / inner-defs of a method    test/resources/complexity-baseline.tsv   (none: only falls)
#   length       method-lines of a method, file-lines of a source   test/resources/length-baseline.tsv       (none: only falls)
#   duplication  copies of the clone groups over a set of files     test/resources/duplication-baseline.tsv  (none: only falls)
#                (and clone-tokens, a limit only: the shortest clone counted)
#   test-duplication  copies of the clone groups over a set of Scala TEST files  test/resources/test-duplication-baseline.tsv  Duplication:
#                (`test-clone-lines`, ratchets.quality.TestClones: CLAUDE.md, "Extract repeated patterns at two uses"); only falls
#   test-length  test-method-lines of a Scala TEST method past 50 lines  test/resources/test-length-baseline.tsv  (none: only falls)
#                (ratchets.quality.TestClones beside the clones; the owner, 2026-12-16)
#   mixed        a method performing an effect and deciding         test/resources/scala-mixed-baseline.tsv  (none: only falls)
#                (its counted decisions; ratchets.quality.MixedMethods over `sbt effectSites`: CLAUDE.md, "Side effects
#                live at the leaves"), and clock-reads: a method reading the wall clock twice (CLAUDE.md, "Read once"),
#                and repeat-reads: a call chain fetching one source twice
#   safety       swallowed-error / boolean-parameter / parameters of test/resources/scala-safety-baseline.tsv  (none: only falls)
#                a method, partial-call a source (ratchets.quality.Safety: CLAUDE.md, "Errors are seen, calls are total,
#                signatures are small"); no trailer admits a rise -- a new instance is fixed, or kept as a dated
#                exception row (scala-mixed-exceptions.tsv, `Design: <why>`)
#                and list-empty / list-append of ANY Scala source (ratchets.quality.ListEmpties / ListAppends: CLAUDE.md, "Lists: Nil, and
#                prepend"), limit 0, which no exception row admits either
#   typed-ids    string-id of a source: its ids declared a bare String / Int / Long  test/resources/scala-typed-ids-baseline.tsv  (none)
#                (ratchets.quality.TypedIds: CLAUDE.md, "Typed ids, not strings"); only falls, as safety
#   hand-json    hand-json of a source: its JSON read by hand  test/resources/scala-hand-json-baseline.tsv  (none)
#                (ratchets.quality.HandJson: CLAUDE.md, "JSON is decoded into classes"); only falls, and the two exceptions are the
#                JSON-LD flattening's and TmdbStore's rows of scala-mixed-exceptions.tsv (the owner, 2026-12-14; mixed_exceptions.py refuses
#                a hand-json row for any other source)
#   value-class  value-class-lambda of any Scala source (ratchets.quality.ValueClassLambdas)  test/resources/scala-value-class-baseline.tsv  (none)
#   point-markers  point-marker of a test source (ratchets.quality.PointMarkers)  test/resources/scala-point-markers-baseline.tsv  (none)
#   ports        port-bare-impl / private-transport / port-subclass-client of a source  test/resources/scala-ports-baseline.tsv  (none)
#                (ratchets.quality.PortDecorators over production, test, it, fixtures and the kits: CLAUDE.md, "A port's
#                cross-cutting concerns are decorators"); only falls, as safety
#   source-rules catch-all / impl-suffix / magic-duration / println / await-unsafe / raw-sql / pool-creation / loop-query of a
#                production source  test/resources/scala-source-rules-baseline.tsv  (none: only falls)
#                (ratchets.quality.SourceRules: CLAUDE.md, "Sources say what they mean"; frozen 2026-12-25 by its introduction)
#   default-arguments  default-boolean / default-collaborator of a production source  test/resources/scala-default-arguments-baseline.tsv
#                (none: only falls; the same SourceRules, the library's v0.50.0, frozen 2026-12-25 by their own introduction)
#   family       EVERY family of implementations  test/resources/scala-family-baseline.tsv  (none: only falls)
#                (`family <root>` its score, `family-clones` / `-concepts` / `-bypass` / `-over-limit` / `-drift` its smells;
#                ratchets.quality.Families: CLAUDE.md, "A family of implementations is reviewed as one"); the owner, 2026-12-15: every
#                measured family is recorded, a rise or a new family past `family-score` refused whatever the trailer, a new
#                family within it recorded components and all, a root git renamed carrying its rows (RootRenames); an exception
#                row of scala-mixed-exceptions.tsv keyed `family <root>` takes every one of the family's kinds
#   construction a type reaching IO while it is built              test/resources/scala-construction-baseline.tsv  (none: only falls)
#                (construction-io: its sites; ratchets.quality.ConstructionIo over `sbt effectSites`' second output: CLAUDE.md,
#                "No IO at construction")
#
# THE SCALA MIXED EXCEPTIONS (test/resources/scala-mixed-exceptions.tsv; the owner, 2026-12-09): a `mixed` method, a
# `clock-reads` or `repeat-reads` call chain or a `copies` clone group kept on purpose, with its dated why and limit. Its key is the table's, not the baseline's: the
# mixed ratchet leaves it out of the measured rows (`check` and `update` alike), and scripts/design-rules/mixed_exceptions.py
# holds it to its row's limit in the same pre-push step.
#
# THE DATA TABLES (quality/baselines/quality-data-tables.tsv: the hand-written tables the length ratchet does not hold) are
# checked by scripts/design-rules/data_tables.py, over the same measured rows, in the same pre-push step.
#
# A row is `kind<TAB>key<TAB>value`, `limit<TAB>kind<TAB>value` a kind's limit; `#` lines are comments. The measure
# writes a row for each key past its kind's limit. A key with a baseline row may not rise past it; a key without one
# fails (a NEW method over a limit) -- unless it is a MOVE: a baseline row gone from the measure whose source git's
# rename detection (`git diff -M`, content similarity) followed to this key's source, the method or class name unchanged,
# at or above it (a source moved to another package re-keys its rows; the move carries the value over and may lower it,
# never raise it -- a higher moved row is a rise, and a same-named source git does not call a rename is no move). The
# measure's limit may not rise past the baseline's. THE NEW-CODE RULE (the owner, 2026-12-16: "fix all or exempt with
# reason"): the baselines only fall -- no trailer adds or raises a row, nor a limit, in any of these ratchets. A key kept on
# purpose is a dated row of an exception table instead: test/resources/quality-exceptions.tsv for a method or source past a
# complexity or length limit (held to its row's limit by the engine: baseline_ratchet.Spec.exceptions),
# scala-mixed-exceptions.tsv for the rest. (QUALITY_EXCEPTIONS below; its rows' date, why and trailer are
# scripts/design-rules/quality_exception_rows.py's check.) A fall needs no trailer: `update` writes the measured rows, every fall included.
#
#   quality_ratchet.py check --current <rows> [--ratchet NAME ...] [--range A..B ...]
#       violations: measured rows past a baseline (exit 1), and, for each range, a baseline grown between A and B by a
#       commit of the range not carrying its trailer (exit 1), and falls not yet recorded (exit 1: THE FALL LOCK,
#       baseline_ratchet.refused_falls -- `scripts/quality-report --update` records them, no trailer).
#   quality_ratchet.py update --current <rows> [--ratchet NAME ...]
#       each ratchet's baseline rewritten from the measured rows (a rise is then committed with its trailer).
from __future__ import annotations

import argparse
import dataclasses
import os
import subprocess
import sys
from dataclasses import dataclass
from typing import Callable, Dict, List, Optional, Set, Tuple

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))  # baseline_ratchet.py and trailers.py beside it, under `python3 -I` too
import trailers  # noqa: E402
from ratchets import baseline_ratchet  # noqa: E402
import ci_machine  # noqa: E402
from coupling_rows import QUALITY_EXCEPTIONS  # noqa: E402  (the one path: coupling_ratchet reads its ce and module-edge rows)
import tool_git  # noqa: E402  (scripts/lib, put on the path by baseline_ratchet's trailers)
from ratchets.baseline_ratchet import Rows  # noqa: E402

UPDATE_COMMAND = "scripts/quality-report --update"
MIXED_EXCEPTIONS = "test/resources/scala-mixed-exceptions.tsv"
# THE QUALITY EXCEPTIONS (the owner, 2026-12-16: "fix all or exempt with reason" and "make it a rule for new code"): a
# function, file, clone group, module cycle or file's annotation debt past a quality limit kept on purpose, in every ratcheted
# language (Scala, Python, JS/TS, Swift, Kotlin, Nix, Terraform, the Twirl markup), one dated row each
# (`<kind><TAB><key><TAB><added><TAB><role>: <why><TAB><limit>`). Every quality ratchet's spec names the table with
# `owner(<its language>)` (baseline_ratchet.Spec.exceptions): its keys holding a row leave its baseline and are held to the
# row's limit; the rows' date, specific why and kind's trailer are
# scripts/design-rules/quality_exception_rows.py's check. A Scala clone group kept on purpose stays scala-mixed-exceptions.tsv's.
# a key's language, by its first file's extension (a Python tool may have none; a Twirl template is `.scala.html`)
LANGUAGES: Dict[str, str] = {".scala": "scala", ".py": "py", "": "py", ".js": "js", ".mjs": "js", ".ts": "js", ".tsx": "js",
                             ".swift": "swift", ".kt": "kotlin", ".kts": "kotlin", ".nix": "nix", ".tf": "terraform",
                             ".html": "twirl"}


def language_of(key: str) -> str:
    """The language of a quality row's key (`<file>:<function>`, `<file>`, `<file>|<file>...`): its first file's."""
    first = key.split("|", 1)[0].split(":", 1)[0]
    return LANGUAGES.get(os.path.splitext(first)[1], "")


def owner(language: str) -> Callable[[str], bool]:
    """Spec.exception_owns of `language`'s ratchet: the table's keys of that language."""
    return lambda key: language_of(key) == language


SAFETY_KINDS = ("swallowed-error", "partial-call", "boolean-parameter", "parameters")
LIST_KINDS = ("list-empty", "list-append")  # ratchets.quality.ListEmpties / ListAppends, every Scala source: limit 0, no exception row admits one
ID_KINDS = ("string-id",)
JSON_KINDS = ("hand-json",)
POINT_KINDS = ("point-marker",)  # ratchets.quality.PointMarkers, every test source: a misplaced marker (limit 0, never kept)
VALUE_CLASS_KINDS = ("value-class-lambda",)  # ratchets.quality.ValueClassLambdas, every Scala source: a lambda that crashes, per source
PORT_KINDS = ("port-bare-impl", "private-transport", "port-subclass-client")  # ratchets.quality.PortDecorators, per source
# ratchets.quality.SourceRules (the library's v0.44.0), per production source, limit 0 (CLAUDE.md, "Sources say what they mean")
SOURCE_RULE_KINDS = ("catch-all", "impl-suffix", "magic-duration", "println", "await-unsafe", "raw-sql", "pool-creation", "loop-query")
# the same SourceRules' two default-argument kinds (the library's v0.50.0), frozen in a baseline of their own by their introduction
DEFAULT_ARGUMENT_KINDS = ("default-boolean", "default-collaborator")
FAMILY_COMPONENTS = baseline_ratchet.FAMILY_COMPONENTS
FAMILY_KINDS = baseline_ratchet.FAMILY_KINDS  # ratchets.quality.Families: a family's score, then its smell components
EXCEPTED_KINDS = ("mixed", "clock-reads", "repeat-reads", "construction-io", "copies", "test-clone-lines", "family") + SAFETY_KINDS + ID_KINDS + JSON_KINDS + PORT_KINDS + VALUE_CLASS_KINDS + SOURCE_RULE_KINDS + DEFAULT_ARGUMENT_KINDS


def integer(text: str) -> float:
    """A Scala ratchet's value: a whole number (anything else is an error naming the row), as the engine's float."""
    return float(int(text))


RENAME_NOTE = ("  (A moved source keeps its rows only when git sees a rename -- `git mv`, the content mostly unchanged --"
               " and no value rises in the move.)")


@dataclass(frozen=True)
class Ratchet:
    name: str
    baseline: str
    trailer: str
    kinds: Tuple[str, ...]
    header: str
    hint: str
    unadmitted: Tuple[str, ...] = ()  # kinds no trailer admits a rise of: the baseline only falls
    whole: bool = False  # THE FAMILY RATCHET's shape: every measured row recorded, keys are root FQNs, a new family within its score admitted
    table_kept: bool = False  # a kept key is a dated row of test/resources/quality-exceptions.tsv (2026-12-16)

    @property
    def spec(self) -> baseline_ratchet.Spec:
        """The ratchet as the engine's spec: its kinds under its trailer, every row held."""
        common = baseline_ratchet.Spec(
            title=self.name.upper(), tool=self.name, baseline=self.baseline, header=self.header,
            hint=f"{self.hint}\n{RENAME_NOTE}", update_command=UPDATE_COMMAND, held_rows="rows past a limit",
            trailers={self.trailer: self.kinds}, held=lambda _: True, number=integer, unadmitted=self.unadmitted,
            exceptions=QUALITY_EXCEPTIONS if self.table_kept else "", exception_owns=owner("scala"))
        if not self.whole:
            return common
        return dataclasses.replace(common, held_rows="family rows", follows=RootRenames, fresh=baseline_ratchet.new_family_within_limit,
                                   records_every_row=baseline_ratchet.FAMILY_KINDS)


def fqn_of(path: str) -> Optional[str]:
    """The FQN a Scala source's path names: its directories below `scala/` and its file name (`a/src/main/scala/tools/
    Fetch.scala` -> `tools.Fetch`); None for a path that is no Scala source under a `scala/` directory."""
    head, sep, tail = path.rpartition("/scala/")
    return tail[:-len(".scala")].replace("/", ".") if sep and head and tail.endswith(".scala") else None


class RootRenames:
    """Where git's rename detection says a family's ROOT went (the owner, 2026-12-15: families reshape, roots get renamed): a
    root FQN is read as its source `*/scala/<package path>/<Name>.scala`; a root whose source is gone from the tree is followed
    from the commit that deleted it by git's renames (baseline_ratchet.Renames), and the source it landed in names the new FQN.
    A root still in its source stays itself; one declared in a source of another name, or deleted with no rename, has no
    target. A path key (no family's) is followed as a path."""

    def __init__(self) -> None:
        self.paths = baseline_ratchet.Renames()

    def follow(self, key: str) -> Optional[str]:
        return self.paths.follow(key) if "/" in key else self.root(key)

    def root(self, key: str) -> Optional[str]:
        """Read: the root's source in the tree, the one git last deleted and where git renamed that; then decide (landed_root)."""
        pattern = f"*/scala/{key.replace('.', '/')}.scala"
        git = tool_git.Git.here()
        in_tree = git.text("ls-files", "--", pattern).split()
        deleted = git.text("log", "-1", "--no-renames", "--diff-filter=D", "--format=", "--name-only", "--", pattern).split()
        return landed_root(key, in_tree, [self.paths.follow(path) for path in deleted[:1]])


def landed_root(key: str, in_tree: List[str], landed: List[Optional[str]]) -> Optional[str]:
    """Where the root `key` is now: itself while its source is in the tree, else the FQN of the source git renamed its
    deleted one to; None when it was deleted with no rename."""
    if in_tree:
        return key
    return next((fqn_of(path) for path in landed if path), None)


RATCHETS: Dict[str, Ratchet] = {r.name: r for r in (
    Ratchet("complexity", "test/resources/complexity-baseline.tsv", "Complexity", ("cognitive", "cyclomatic", "inner-defs"),
            """# THE COMPLEXITY BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production method (*/src/main of a deployed module, ratchets.quality.MethodMeasures) past a limit, frozen at its value:
#   limit       cognitive / cyclomatic / inner-defs: a method without a row stays at or below it
#   cognitive   <path>:<Owner.method>, its cognitive complexity (SonarSource's, nesting increments included)
#   cyclomatic  <path>:<Owner.method>, its cyclomatic complexity (McCabe)
#   inner-defs  <path>:<Owner.method>, the defs nested in it (CLAUDE.md: refactor past two inner methods)
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one, nor a limit (the owner, 2026-12-16:
# "fix all or exempt with reason"): a method kept on purpose is a dated row of test/resources/quality-exceptions.tsv.""",
            "Split the method (extract the branches, name the inner defs as methods), or keep it as a dated, specific row of"
            " test/resources/quality-exceptions.tsv (`Complexity: <why>`): no trailer admits a baseline row.",
            unadmitted=("cognitive", "cyclomatic", "inner-defs"), table_kept=True),
    Ratchet("duplication", "test/resources/duplication-baseline.tsv", "Duplication", ("copies", "clone-tokens"),
            """# THE DUPLICATION BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every clone group in the production sources (*/src/main of a deployed module; PMD CPD, `package`/`import` lines blanked),
# frozen:
#   limit   copies 0: a file set without a row holds no clone; clone-tokens: the shortest token run counted as a clone
#           (raising it hides clones, so it is held like any limit)
#   copies  <path>|<path>..., the files a clone group spans (sorted), and the copies of every group spanning exactly
#           them: a new group adds a row or raises one, a group gaining a copy too; an edit moving a clone's lines
#           leaves its row
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one (2026-12-16): a group kept on purpose is a
# dated `copies` row of scala-mixed-exceptions.tsv (CLAUDE.md, "Code quality ratchets").""",
            "Extract the copied block (CLAUDE.md: extract at two uses; scripts/quality-report lists every group and its"
            " lines), or keep it as a dated, specific `copies` row of scala-mixed-exceptions.tsv (`Design: <why>`): no"
            " trailer admits a baseline row.",
            unadmitted=("copies", "clone-tokens")),
    Ratchet("test-duplication", "test/resources/test-duplication-baseline.tsv", "Duplication", ("test-clone-lines", "test-clone-tokens"),
            """# THE TEST DUPLICATION BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every Scala TEST file with a clone (`<module>/src/{test,it,page}/scala`, testkit, itkit; PMD CPD, `package`/`import` lines
# blanked: ratchets.quality.TestClones; the owner, 2026-12-09), frozen at its introduction to be fixed:
#   limit            test-clone-lines 0: a file without a row holds no clone; test-clone-tokens: the shortest token run counted
#   test-clone-lines <path>, the lines of that test file inside a clone copy: a new file adds a row, a file gaining clone lines raises one
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: extract the shared shape (a shared base,
# a testkit helper, an existing fake) or keep the group as a dated, specific `test-clone-lines` row of scala-mixed-exceptions.tsv.""",
            "Extract the copied block where most callers already see it (a shared spec base, testkit, an existing fake or"
            " builder; CLAUDE.md, \"Extract repeated patterns at two uses\"), named for its concept, the inline copies deleted -- or keep it as a"
            " dated, specific `test-clone-lines` row of scala-mixed-exceptions.tsv (`Design: <why>`).",
            unadmitted=("test-clone-lines",)),
    Ratchet("mixed", "test/resources/scala-mixed-baseline.tsv", "Design", ("mixed", "clock-reads", "repeat-reads"),
            """# THE SCALA MIXED BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production method (*/src/main of a deployed module) that performs an effect AND decides, frozen at its counted
# decisions (CLAUDE.md, "Side effects live at the leaves"; docs/design/compute-then-commit.md):
#   limit  mixed 0: a method without a row performs no effect, or stays under the design rules' `mixed-cyclomatic`
#   mixed  <path>:<Owner.method>, its counted decisions: it holds an effect site (`sbt effectSites`,
#          vendor/ratchets/.../bytecode/MixedEffects.scala -- a call reaching IO outside an adapter or composition root) and reaches the limit
#   limit  clock-reads 1: a method without a row reads the wall clock on one line at most (CLAUDE.md, "Read once")
#   clock-reads  <path>:<Owner.method>, how many of its effect sites end in a wall-clock read (ratchets.quality.MixedMethods)
#   limit  repeat-reads 1: a call chain reads one source (an adapter's read entry point) on one source line at most
#   repeat-reads  <path>:<Owner.method>, the chain's root, and how many of its reads repeat one (`// reread: <why>` marks a deliberate one)
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one (the owner, 2026-12-16: new code meets
# every limit or takes a dated exception row): a method or call chain kept on purpose is a row of scala-mixed-exceptions.tsv.""",
            "Split it -- compute, then commit: a pure decision returning a value, a thin orchestrator doing read, decide,"
            " write (docs/design/compute-then-commit.md) -- or keep it as a dated, specific row of scala-mixed-exceptions.tsv"
            " (`Design: <why>`): no trailer admits a baseline row.",
            unadmitted=("mixed", "clock-reads", "repeat-reads")),
    Ratchet("safety", "test/resources/scala-safety-baseline.tsv", "Design", SAFETY_KINDS + LIST_KINDS,
            """# THE SCALA SAFETY BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# What the four safety rules found in the production Scala on 2026-12-09 (ratchets.quality.Safety; CLAUDE.md, "Errors are seen,
# calls are total, signatures are small"), frozen to be fixed:
#   swallowed-error    <path>:<Owner.method>, the errors it swallows (a catch-all arm or recover that neither logs, counts,
#                      rethrows nor carries the error; a `Try(...).toOption` / `.getOrElse`)
#   partial-call       <path>, the source's `Option.get`, `.head`, `.last`, `.tail`, `.reduce`, `asInstanceOf`,
#                      `isInstanceOf` and `null`
#   boolean-parameter  <path>:<Owner.method> (a constructor `<Owner.Class>.this`), its Boolean parameters switching behaviour
#   parameters         <path>:<Owner.method|.this>, its explicit parameters past the limit 6
#   list-empty         <path> of ANY Scala source (tests and project/ too), its `List.empty` / `List()` (write `Nil`)
#   list-append        <path> of any Scala source, its appends to a certain List (`:+`, `:+=`, `++ List(...)`): prepend and
#                      reverse, or grow a Vector (ratchets.quality.ListAppends; the owner, 2026-12-13: none, and no exception row)
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: a new instance is fixed, or kept as a
# dated, specific row of scala-mixed-exceptions.tsv (a wire codec's null, ...), added under `Design: <why>`.""",
            "Fix it: make the error seen (log it at its level, count it, or return an outcome carrying it), make the call"
            " total (a match, a fold, `headOption`, `Option(...)`), turn the flag into an enum or two methods, group the"
            " parameters into the value they make -- or keep it as a dated row of scala-mixed-exceptions.tsv (`Design: <why>`)."
            " A List: write `Nil` for `List.empty`, and prepend (`x :: acc`) then `.reverse` once, or grow a Vector, for an append.",
            unadmitted=SAFETY_KINDS + LIST_KINDS),
    Ratchet("typed-ids", "test/resources/scala-typed-ids-baseline.tsv", "Design", ID_KINDS,
            """# THE SCALA TYPED-IDS BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production source declaring an entity's id a bare String / Int / Long on 2026-12-09 (ratchets.quality.TypedIds; CLAUDE.md,
# "Typed ids, not strings"), frozen to be fixed:
#   string-id  <path>, its parameters and fields named `...Id` / `...Ids` (or a city's or venue's slug) declared a bare
#              String, Int or Long, or a collection of one
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: a new instance takes the id's type
# (models.FilmId, ...), or a wire shape is kept as a dated, specific row of scala-mixed-exceptions.tsv under `Design: <why>`.""",
            "Type it: the id's own type (`final case class XId(value: String) extends AnyVal`, models.FilmId, ...), converted"
            " only at the wire edge (a codec, a controller's path, a repository's BSON) -- or keep a wire shape as a dated row of"
            " scala-mixed-exceptions.tsv (`Design: <why>`).",
            unadmitted=ID_KINDS),
    Ratchet("hand-json", "test/resources/scala-hand-json-baseline.tsv", "Design", JSON_KINDS,
            """# THE SCALA HAND-JSON BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production source reading JSON by hand on 2026-12-13 (ratchets.quality.HandJson; CLAUDE.md, "JSON is decoded into classes";
# the owner: "I want all json to be mapped to classes and then used"), frozen to be converted:
#   limit      hand-json 0: a source without a row reads no JSON by hand
#   hand-json  <path>, its lookups on a value (`js \\ "x"`, `js \\\\ "x"`, `js \\ 0`), node matches (`case JsObject(...)`,
#              `x: JsArray`) and raw decodes (`.as[JsObject]`, `.asOpt[Seq[JsValue]]`) outside a Reads, and parses not
#              decoded at once (`Json.parse(s)` kept as a JsValue); `(__ \\ "x").read[T]`, `Json.reads[T]` and a lenient
#              scalar Reads' node match are the mapping and never count
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: decode the input into a case class
# (a wire DTO, `Json.reads` or a `(__ \\ "x")` Reads) and use that value. The two exceptions: the JSON-LD flattening and
# TmdbStore's JSON-to-BSON conversion, named rows of scala-mixed-exceptions.tsv (the owner, 2026-12-14); every other source stays at limit 0.""",
            "Decode it: a wire case class with `Json.reads` (or a `(__ \\ \"x\").read[T]` Reads where a field is renamed or"
            " loosely typed; Option fields and defaults for what the source may leave out), `.as` / `.validate` into it, and a pure"
            " function mapping it to the domain (CLAUDE.md, \"JSON is decoded into classes\").",
            unadmitted=JSON_KINDS),
    Ratchet("value-class", "test/resources/scala-value-class-baseline.tsv", "Design", VALUE_CLASS_KINDS,
            """# THE SCALA VALUE-CLASS BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every Scala source holding a lambda `x => f(x.value)` over a value class, `f` a function value, which Scala 3.10.1 eta-reduces
# into a ClassCastException (ratchets.quality.ValueClassLambdas; the owner, 2026-12-17), frozen and only falling; no trailer admits a rise:
#   limit value-class-lambda 0; value-class-lambda <path>, its crashing lambdas (a parameter typed opaque is none)""",
            "Make the value class an opaque type (models.FilmId's ONE FORM), or write the working shape at the site (a pattern,"
            " `xs.map(_.value).map(f)`, a parameter typed with its opaque type) -- or keep a dated scala-mixed-exceptions.tsv row.",
            unadmitted=VALUE_CLASS_KINDS),
    Ratchet("point-markers", "test/resources/scala-point-markers-baseline.tsv", "Design", POINT_KINDS,
            """# THE SCALA POINT-MARKERS BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every Scala TEST source's test cases (ratchets.quality.PointMarkers; the owner, 2026-12-17): `thePoint { }` (testkit's tools.ThePoint) wraps
# the assertions a test exists to make, once, as its last statement. `point-marker <path>`: misplaced markers, limit 0, never a row.
# A marker is optional (the owner, 2026-12-17): a test without one has every assertion essential.""",
            "Wrap the assertion(s) the test exists to make in `thePoint { ... }` (`import tools.ThePoint.thePoint`) as its last"
            " statement, once; a marker in a helper is no test's point.",
            unadmitted=POINT_KINDS),
    Ratchet("ports", "test/resources/scala-ports-baseline.tsv", "Design", PORT_KINDS,
            """# THE SCALA PORTS BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every Scala source -- production, test, it, fixtures and the kits -- holding a link of a registered port's chain that
# bypasses its forwarding base, a transport built by hand, or a client subclassing the port on 2026-12-14 (ratchets.quality.PortDecorators;
# the ports are the `port` rows of test/resources/design-rules.tsv; CLAUDE.md, "A port's cross-cutting concerns are decorators";
# the owner: "add a rule that would do the HttpFetch refactoring generically in the future"), frozen to be folded:
#   limit                 each kind 0: a source without a row holds none
#   port-bare-impl        <path>, its classes, objects, traits and anonymous instances extending the port's trait (HttpFetch,
#                         GetOnlyHttpFetch) and not its forwarding base (ForwardingHttpFetch); the port's own types, its named
#                         transports and its named pure fakes are none
#   private-transport     <path>, its transports built by hand (`HttpClient.newBuilder` / `newHttpClient`) outside a named transport
#   port-subclass-client  <path>, its `...Client` types extending the port or its base
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: reuse (or write once) the decorator on
# the forwarding base, a named fake, the injected port -- or keep it as a dated, specific row of scala-mixed-exceptions.tsv
# under `Design: <why>`.""",
            "Fold it into the chain: a decorator extends the port's forwarding base (ForwardingHttpFetch) -- find the existing"
            " one for the concern first (RetryingHttpFetch, PacedHttpFetch, MemoizedHttpFetch, CountingHttpFetch, ...) -- a stub is"
            " one of the named fakes (ConstantHttpFetch, ScriptedByUrlHttpFetch, FailingHttpFetch, ...), and a client takes the"
            " port injected instead of building a transport or subclassing it (CLAUDE.md, \"A port's cross-cutting concerns are"
            " decorators\") -- or keep it as a dated row of scala-mixed-exceptions.tsv (`Design: <why>`).",
            unadmitted=PORT_KINDS),
    Ratchet("construction", "test/resources/scala-construction-baseline.tsv", "Design", ("construction-io",),
            """# THE SCALA CONSTRUCTION BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production type (*/src/main of a deployed module) that reaches IO while it is built -- its constructor, an object's
# static initialiser, a trait's body -- frozen at its sites (CLAUDE.md, "No IO at construction"; the owner, 2026-12-09):
#   limit  construction-io 0: a type without a row reaches no IO while it is built
#   construction-io  <path>:<Type> (`Foo$` an object), the source lines of its body reaching IO (`sbt effectSites`' second
#          output, vendor/ratchets/.../bytecode/MixedEffects.scala's constructionSites: the clock, files, the network, a database, the
#          environment, a process, a thread pool, a warning or error logged -- directly or through any production
#          method, a forced lazy val included; the adapters and composition roots left out)
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one (the owner, 2026-12-16): a type kept on
# purpose is a dated `construction-io` row of scala-mixed-exceptions.tsv.""",
            "Move the IO out of the body: a `start()` or a factory the composition root calls, a value read once at the root"
            " and passed in, or a lazy val where reading it later is the honest meaning (CLAUDE.md, \"No IO at"
            " construction\") -- or keep the type as a dated, specific `construction-io` row of scala-mixed-exceptions.tsv"
            " (`Design: <why>`): no trailer admits a baseline row.",
            unadmitted=("construction-io",)),
    Ratchet("source-rules", "test/resources/scala-source-rules-baseline.tsv", "Design", SOURCE_RULE_KINDS,
            """# THE SCALA SOURCE-RULES BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# What the eight per-source rules found in the production Scala on 2026-12-25 (ratchets.quality.SourceRules, the library's v0.44.0;
# CLAUDE.md, "Sources say what they mean"), frozen by their introduction to be cut. Each kind's limit is 0, one row a source:
#   catch-all       <path>, its catch / recover arms catching every error (`case _`, `case e`, `case _: Throwable`): NonFatal or a named type
#   impl-suffix     <path>, its classes, traits, objects and enums named `...Impl`
#   magic-duration  <path>, its number-built durations (`30.seconds`, `Duration.ofMillis(250)`) outside the `val` naming one
#   println         <path>, its `println` / `print` / `printf` / `System.out` / `System.err`: log it
#   await-unsafe    <path>, its `Await.result` / `Await.ready` / `Unsafe` / `unsafeRun*`
#   raw-sql         <path>, its `sql` / `infix` interpolators and string-argument `executeQuery` / `prepareStatement`
#   pool-creation   <path>, its `Executors.new*` / `new ThreadPoolExecutor` / `new ScheduledThreadPoolExecutor` / `new Thread`
#   loop-query      <path>, its calls on a `...Repo` / `...Repository` / `...Dao` value inside a loop's lambda (an N+1 heuristic)
#   scanned source-rule-sources: how many production sources the rules read (the vacuity floor)
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: a new instance is fixed, or kept as a
# dated, specific row of scala-mixed-exceptions.tsv (a pool whose shutdown path is verified, a CLI's println, a loop-query false
# positive), added under `Design: <why>`.""",
            "Cut it: a catch-all arm becomes `NonFatal` or the named error; an `...Impl` takes the name of what makes it distinct;"
            " a duration literal becomes a named `val`; a println a log line at its level; an `Await` or `unsafeRun` moves to the"
            " composition root; a repository call inside a loop becomes one batched read (CLAUDE.md, \"Batch reads\"); a pool is"
            " the existing one, or has a verified shutdown path -- or keep it as a dated row of scala-mixed-exceptions.tsv"
            " (`Design: <why>`): no trailer admits a baseline row.",
            unadmitted=SOURCE_RULE_KINDS),
    Ratchet("default-arguments", "test/resources/scala-default-arguments-baseline.tsv", "Design", DEFAULT_ARGUMENT_KINDS,
            """# THE SCALA DEFAULT-ARGUMENTS BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# What the two default-argument rules found in the production Scala on 2026-12-25 (ratchets.quality.SourceRules, the library's
# v0.50.0, replacing WartRemover's DefaultArguments, which counted every default: the owner's decision 2a; CLAUDE.md, "Sources say
# what they mean"), frozen by their introduction to be cut. Each kind's limit is 0, one row a source; a data default never counts:
#   default-boolean       <path>, its defaults on a `Boolean` parameter: an enum, or two methods
#   default-collaborator  <path>, its defaults whose type or expression names a role (`...Clock`, `...Client`, `...Repository`,
#                         `...Executor`, `...Store`, ...), a world call (`now`, `randomUUID`, `getenv`, ...) or `new` of a non-data class
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: a new instance is fixed, or kept as a
# dated, specific row of scala-mixed-exceptions.tsv (a data case class whose name ends in a role), added under `Design: <why>`.""",
            "Cut it: a Boolean default becomes an enum or two methods; a collaborator default is passed in by the composition"
            " root (CLAUDE.md, \"SOLID\") -- or keep it as a dated row of scala-mixed-exceptions.tsv (`Design: <why>`): no trailer"
            " admits a baseline row.",
            unadmitted=DEFAULT_ARGUMENT_KINDS),
    Ratchet("family", "test/resources/scala-family-baseline.tsv", "Design", FAMILY_KINDS,
            """# THE SCALA FAMILY BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every family of implementations -- an open trait or abstract class and every class, object and anonymous instance reaching it,
# production and test (ratchets.quality.Families; CLAUDE.md, "A family of implementations is reviewed as one"; the owner, 2026-12-14) --
# EVERY one, past the design rules' `family-score` or not (the owner, 2026-12-15), frozen with its smells:
#   limit             family: a NEW family is recorded only at or below it (and its components with it); each component 0
#   family            <root FQN>, its score: round(100 x smell / max(judged members, 10) + 20 x bypassing / wrapping members), smell =
#                     3 x drift + 2 x (clones + concepts) + over-limit (judged: every member but the test stubs holding no logic)
#   family-clones     <root FQN>, CPD over the family's members only (30 tokens), copies holding logic: each member set once
#   family-concepts   <root FQN>, a helper holding logic, of one normalised name with similar bodies in several members: each name once
#   family-bypass     <root FQN>, members wrapping a family member that extend the bare abstraction past its forwarding base
#   family-over-limit <root FQN>, the members' methods past a method limit
#   family-drift      <root FQN>, the clones and concepts a test member shares with a production one (a fake re-implementing it)
# A row may only fall, and every family is recorded (--update records a fall, a new family within the limit, a family gone);
# NO trailer and no --update admits a rise or a new family past the limit; a family kept on purpose is a dated `family` row of
# scala-mixed-exceptions.tsv instead, under `Design: <why>` (scripts/ratchet-explain family <root> lists what lies behind a row).""",
            "Each refused `family <root>` row comes with its component rows (family-bypass / -clones / -concepts /"
            " -over-limit / -drift: the smell to fix), and the measure prints, per family past the limit, its dominant"
            " component and the members to fix first; `scripts/ratchet-explain family <root>` lists every one."
            " Review the family as one (scripts/family-report): one shared base or decorator"
            " for a cross-cutting concern, one classifier, fakes sharing the real logic (the writing-fakes skill), each repeated concept"
            " folded into one place -- or keep it on purpose as a dated, specific `family` row of scala-mixed-exceptions.tsv"
            " (`Design: <why>`): no trailer and no `--update` admits a rise.",
            unadmitted=FAMILY_KINDS, whole=True),
    Ratchet("test-length", "test/resources/test-length-baseline.tsv", "Length", ("test-method-lines",),
            """# THE TEST LENGTH BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every Scala TEST method (`<module>/src/{test,it,page}/scala`, testkit, itkit: ratchets.quality.TestClones) past the production method
# limit, frozen at its length at its introduction (the owner, 2026-12-16: "make it a rule for new code (add ratchets where missing)"):
#   limit              test-method-lines 50: a test method without a row stays at or below it
#   test-method-lines  <path>:<Owner.method>, the lines from its `def` (or member `val`) to its body's end
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one: split the test (a fixture builder, a shared
# spec base, one `it` per behaviour) or keep it as a dated, specific row of test/resources/quality-exceptions.tsv (`Length:`).""",
            "Split the test method (a fixture or builder in testkit, a helper on the spec, one test a behaviour), or keep it as a"
            " dated, specific `test-method-lines` row of test/resources/quality-exceptions.tsv (`Length: <why>`): no trailer"
            " admits a baseline row.",
            unadmitted=("test-method-lines",), table_kept=True),
    Ratchet("length", "test/resources/length-baseline.tsv", "Length", ("method-lines", "file-lines"),
            """# THE LENGTH BASELINE (scripts/quality-report --update writes it; scripts/ci/quality_ratchet.py holds every push to it).
# Every production method and source (*/src/main of a deployed module) past its length limit, frozen at its length:
#   limit         method-lines / file-lines: a method or source without a row stays at or below it
#   method-lines  <path>:<Owner.method>, the lines from its `def` (or member `val`/`var`/given alias) to its body's end
#   file-lines    <path>, the source's lines
# A row may only fall (--update records it, no trailer); NO trailer adds or raises one, nor a limit (2026-12-16): a method or
# source kept on purpose is a dated row of test/resources/quality-exceptions.tsv (a hand-written data table: quality/baselines/quality-data-tables.tsv).""",
            "Split the method or the source (a class, an object, a file of its own), or keep it as a dated, specific row of"
            " test/resources/quality-exceptions.tsv (`Length: <why>`): no trailer admits a baseline row.",
            unadmitted=("method-lines", "file-lines"), table_kept=True),
)}


def _parse_args(argv: List[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    for name in ("check", "update"):
        c = sub.add_parser(name)
        c.add_argument("--current", required=True)
        c.add_argument("--ratchet", action="append", choices=sorted(RATCHETS), default=[])
        if name == "check":
            c.add_argument("--range", action="append", default=[])
    return parser.parse_args(argv)


def excepted(table_text: str) -> Set[Tuple[str, str]]:
    """The keys the mixed exceptions table holds (`<kind><TAB><key><TAB>...`, a row of a kind the measure holds as an exception): its own, not the baseline's."""
    cells = [line.split("\t") for line in table_text.splitlines() if line.strip() and not line.startswith("#")]
    held = {(c[0], c[1]) for c in cells if len(c) > 1 and c[0] in EXCEPTED_KINDS}
    # a family kept on purpose is kept whole: its smell components too
    return held | {(kind, key) for (k, key) in held if k == "family" for kind in FAMILY_COMPONENTS}


def chosen(names: List[str], measured: Rows, exceptions: Set[Tuple[str, str]]) -> List[Tuple[Ratchet, Rows]]:
    """Each chosen ratchet (every one when none is named) with the measured rows it holds, without the keys its exceptions
    table holds (the mixed ratchet's and the duplication one's), the test duplication's shrunk groups folded into their
    baseline ancestors."""
    held = [(r, {key: value for key, value in measured.items() if key not in exceptions})
            for r in (RATCHETS[name] for name in (names or sorted(RATCHETS)))]
    return held


def _check_chosen(ratchets: List[Tuple[Ratchet, Rows]], ranges: List[str]) -> int:
    """Each chosen ratchet checked by the engine: 0 when all hold, else 1."""
    return 0 if all([baseline_ratchet.check(ratchet.spec, rows, ranges, trailers.checkout()) for ratchet, rows in ratchets]) else 1


def _run(args: argparse.Namespace, rows_text: str, exceptions_text: str) -> int:
    ratchets = chosen(args.ratchet, baseline_ratchet.parse_rows(rows_text, integer), excepted(exceptions_text))
    if args.command == "update":
        return int(not all([baseline_ratchet.update_saying_rises(ratchet.spec, rows, trailers.checkout().files) for ratchet, rows in ratchets]))
    return _check_chosen(ratchets, args.range)


def _read_or_empty(path: str) -> str:
    """A file's text, "" when there is none (a checkout before the exceptions table)."""
    try:
        return ci_machine.read_text(path)
    except FileNotFoundError:
        return ""


def main(argv: List[str]) -> int:
    args = _parse_args(argv)
    try:
        return _run(args, ci_machine.read_text(args.current), _read_or_empty(MIXED_EXCEPTIONS))
    except (OSError, ValueError, subprocess.CalledProcessError) as e:
        print(f"quality_ratchet: {e}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
