# Design rules: the full text

`CLAUDE.md`, "Design rules", states each rule in short; this is each one whole: what is measured and how, its limits, tables and
trailers, the frozen baselines, and the examples. A rule changed here is changed in `CLAUDE.md` too, in the same commit.
Moved out of `CLAUDE.md` on 2026-12-30, which had outgrown what an agent's context loads.

## Pure and simple

**Pure and simple** (the owner, 2026-12-04: "testability and ease of reasoning about is still paramount"; "I don't want to
revert any pure functions, just simplify the code"; "so pure and simple code is the rule"; "no reverts or mixed logic unless
it saves a lot of complexity"; every language, every change): **testability and ease of reasoning are paramount**, and pure
AND simple code is how we get there. Decisions stay pure functions with effects at the edges; the code around them is made as
simple to reason about as possible, measured by what a reader must hold (concepts, places to look, hops of indirection,
hidden state, orderings), not by line count. Never revert a pure function and never add mixed decide-and-IO logic, unless
that saves a lot of complexity -- then the commit says what it saves: an exception to justify, never a default trade. When
the two seem to conflict, find the shape that gives both; when none exists, simplicity wins over purity (the owner, 2026-12-04:
"simple is more important than pure"). A change adding layers, passes, indirection or concepts a reader
must hold is redesigned. A report says what a reader no longer has to hold.

## Batch reads; parallelise only when measured faster

**Batch reads; parallelise only when measured faster** (the owner, 2026-12-04: "parallel fetch only if it's faster -- measure in
real-ish conditions ideally"; every language and layer: store, network, files): always one batched read per kind of key,
never N single reads in a loop. Independent kinds run concurrently only when a measurement under real-ish conditions (the
prod mirror, real latency, normal load) shows it is faster; otherwise keep the simpler serial-batched form. A dependent
read waits for its input. Reuse the existing pool, never add one. External services keep their rate-limit budgets ("Scripts
that hit external services" below, the `external-api-rate-limits` skill).

## Checkable estimates

**Checkable estimates** (the owner, 2026-12-03; every design doc): a cost or benefit estimate ("expect", "~N MB", "saves",
"N% faster") names three things beside the figure: `probe:` the command that measures it, `base:` its measured base (date,
sha, figure), and the stage that lands it records the measured `after:` in the doc. No recorded measurement reads
`probe: <command>, base: not yet measured`; a figure is never invented. `scripts/ci/estimate_lint.py` REFUSES (the owner,
2026-12-06) an estimate line of `docs/design/*.md` with no `probe:` within 3 lines (pre-push `estimates`): today's are frozen in
`test/resources/estimate-baseline.tsv`, keyed by doc and the line's text hash (a move churns nothing), a row only falls, adding a
probe is a fall recorded in the push (`scripts/ci/estimate_lint.py --update`, no trailer), and no trailer admits a new one.

## Every rule below holds for every language

**Every rule below holds for every language** -- Scala, the Python tools and the production JS/TS (the owner,
2026-11-26: "same rules as for scala"): written once here, with ONE limits and rules table,
`test/resources/design-rules.tsv` (limits, forbidden suffixes, abbreviations and allowed idioms,
the directories whose D is measured, the Python and JS directories' layers), which every language's measure reads.
Where each is enforced: Scala's coupling, data guard, quality and `mixed` rows by the shared ratchets library's JVM measures
(`vendor/ratchets/jvm`, run through `coupling.sbt` and the `quality` module; pre-push `sbt`); the Python and JS/TS measures of complexity, length, clones and cycles by `pyquality` / `jsquality`;
and the GENERAL rule core, `scripts/design-rules/` (one implementation over every language's extractor: Python `ast`,
`vendor/ratchets/node/js-quality/facts.js`, the Scala text), in all three checks -- the naming lint (permutations block, action
names warn), frozen rows of `test/resources/design-baseline.tsv` for forbidden suffixes and abbreviations (every
language), and for Python and JS/TS collaborator-only fan-out, distance D (V2), layers and directory cycles, the data
guard (`databag`, `datafanout`) and THE DESIGN LINT (`effect`: the clock, a process or the environment touched outside
an `adapter` row's module -- inject it; `state`: module-level names a function writes -- no stateful singletons;
`import-io`: IO when a module loads). Its exemptions (`test/resources/design-exemptions.tsv`) take the coupling
exemptions' dated, specific why and their limit (the value exempted: a rise past it refused, a fall recorded by
lowering it); a row added carries `Naming:`, `Design:` or `Coupling:`, and no trailer adds a baseline row (only a
`Coupling: split of` commit's split credit raises one). The pinned pyright is the library's (`vendor/ratchets/node/pyright`, nothing of it copied to agentctl any more); the design rules and the ratchet engine are the shared library's. **The split credit for importers** (the owner, 2026-11-27; `vendor/ratchets/python/ratchets/splits.py`,
every language): a commit whose final trailer block says `Coupling: split of <X> into <A>[, <B>]` may raise an
importer's `fanout` row by at most the pieces it newly imports, only where its reads of each piece were reads of X's
own names at the base and it gained no other collaborator; the row is re-frozen there and falls as callers move to
parameters, and every other rise of that commit is refused. The rest of this section
(SOLID, DI, reuse, fakes sharing logic, simplicity) is review-enforced in every language. The agreed adaptations:
D is measured only where abstractions exist (Scala, TypeScript, Python `Protocol`/ABC in `scripts/lib` and `scripts/ci`;
plain browser JS has none: cycles and layers hold it); a JS callback passed inline is no inner def; a Python tool's
`main()` and a page's `init()` are the composition root (module-level code does no IO), and web JS's one page-state
object made in `init()` and passed on is no singleton; `args` / `kwargs` (and `self`, `e`, `i`, `j`, which never
name a module, type or top-level function) are allowed idioms; Python is typed by strict pyright (agentctl's too, same pin and rules:
`docs/type-checker-choice.md`), JS gets no typing lane; identity stamps, zinc/TASTy and point-free `map` are Scala-only, and shell (being migrated) only takes
shellcheck and bash 3.2.

## No optional booleans; a three-state value is an enum

**No optional booleans; a three-state value is an enum** (the owner, 2026-12-05: "no optional booleans if possible (unless
for serialization / wire format) - use enums"; every language). A value with three states (yes / no / unknown) is a named
enum whose cases say what they mean, never `Option[Boolean]` (Scala), `Optional[bool]` / `bool | None` (Python),
`boolean | null | undefined` or `flag?: boolean` (TS) or `Bool?` (Swift) / `Boolean?` (Kotlin). The one exception is a
serialization or wire format -- a JSON or BSON field, a codec, an external API's shape --, where the enum is converted at
the adapter edge. Good: `enum PosterLoadResult { case Succeeded, Failed, NotAttempted }`, a reader matches the three cases.
Bad: `Option[Boolean]` where `Some(true)` is "succeeded", `Some(false)` "failed" and `None` "not attempted", which every reader
must know by heart. Ratcheted (`vendor/ratchets/python/ratchets/optional_booleans.py`; Scala by text, Python by `ast`, TS by
`facts.js`, Swift and Kotlin by text): rows `optional-boolean <file>` of `design-baseline.tsv`, frozen and only
falling; no trailer admits a new one (2026-12-16): a wire case, a codec or DTO file whose whole job is the wire shape, takes
a dated row of `design-exemptions.tsv`. `scripts/ratchet-diff` shows them as `design optional-boolean`.

## Errors are seen, calls are total, signatures are small

**Errors are seen, calls are total, signatures are small** (the owner, 2026-12-09: "add ratchets and start fixing the
code"; "keep going until all is fixed or exempted"; production Scala, `ratchets.quality.Safety`). Four rules, each counted by the
pre-push `sbt` quality step into `test/resources/scala-safety-baseline.tsv`, which only falls -- no trailer adds or raises a
row: a new instance is fixed, or kept as a dated, specific row of `scala-mixed-exceptions.tsv` (a wire codec, or a case where
the alternative is genuinely worse) under `Design: <why>`. (1) **No swallowed errors** (`swallowed-error`, per method): a
catch-all arm (`case _`, `case NonFatal(_)`, `case e: Throwable`) of a `catch` or `.recover` must log at its level ("Log
levels" below), count, rethrow, or return a value carrying the error; `Try(...).toOption` / `.getOrElse` drop it by
construction -- use a total parse (`toIntOption`) or keep the `Try`/`Either`. (2) **No partial or unsafe calls**
(`partial-call`, per source): `Option.get`, `.head` / `.last` / `.tail` / `.reduce`, `asInstanceOf`, `isInstanceOf`, a
`null` literal -- match or fold, `headOption`, `Option(javaValue)`, a typed match ("callers never need isInstanceOf").
(3) **No boolean parameters** (`boolean-parameter`, per def or constructor): a `Boolean` of a public or protected def or a
class constructor (a case class field its own class never reads is data) becomes an enum or two methods, as "No optional
booleans" says. (4) **At most 6 parameters** (`parameters`, per def or constructor, `using` clauses aside; a case-class record's fields
are none, the data-bag rule holding a record -- the owner, 2026-12-09; nor is a class constructor whose every parameter is a collaborator, the injected list the fan-out limit already holds -- the owner, 2026-12-10; one data parameter and it counts them all): group the ones
that travel together into the value the domain already names. Good: `Try(text.toInt).toEither.left.map(Unparsable(text, _))`,
`rows.headOption.fold(Empty)(Ranked(_))`, `def refresh(mode: RefreshMode)`. Bad: `Try(text.toInt).toOption`, `rows.head`,
`def refresh(force: Boolean)`, a constructor of nine loose strings. `scripts/ratchet-explain <kind> <key>` lists each
instance a row counts; a false positive gets its pair in the measures' negative fixtures first.

## Sources say what they mean

**Sources say what they mean** (2026-12-25, the shared library's v0.44.0; production Scala, `ratchets.quality.SourceRules`). Ten
per-source rules, each limit 0, counted by the pre-push `sbt` quality step into `test/resources/scala-source-rules-baseline.tsv`
(frozen once by their introduction, 2026-12-25), which only falls -- no trailer adds or raises a row: (1) `catch-all`, a catch or
`.recover` arm catching every error (`case _`, `case e`, `case _: Throwable`; `swallowed-error` asks whether it drops it, one arm can
be both): `NonFatal` or the named error; (2) `impl-suffix`, a type named `...Impl` ("Never suffix a class with `Impl`" below);
(3) `magic-duration`, a number-built duration (`30.seconds`, `Duration.ofMillis(250)`) anywhere but as the whole right-hand side of
the `val` naming it; (4) `println`, `print` / `printf` / `System.out` / `System.err`: log it at its level; (5) `await-unsafe`,
`Await.result` / `.ready`, `Unsafe`, `unsafeRun*`; (6) `raw-sql`, the `sql` / `infix` interpolators and a string-argument
`executeQuery` / `prepareStatement`; (7) `pool-creation`, `Executors.new*`, `new ThreadPoolExecutor` /
`ScheduledThreadPoolExecutor`, `new Thread`: reuse the existing pool; (8) `loop-query`, a call on a `...Repo` / `...Repository` /
`...Dao` value inside a `foreach` / `traverse` / collection `map` lambda, an N+1 heuristic read from the text alone (it flags an
Option a method call returns, a lookalike name and a batch call in a loop -- a visibly single value, `Option(..)`, `.headOption`, `.find`, a
`Try` or a val so initialised, is no loop since v0.46.2 --; it misses `for` comprehensions): one batched read ("Batch reads"); (9) `default-boolean`, a default on a `Boolean` parameter, and
(10) `default-collaborator`, a default naming a role (`...Clock`, `...Client`, `...Repository`, `...Executor`, ...), a world call
(`now`, `getenv`) or `new` of a non-data class: an enum, or the root injects it (v0.50.0, frozen by their introduction in the
same baseline since v0.51.1; data defaults never count, nor, since v0.51.1, a constant or enum case off a role-named object).
A site that must stay -- a pool whose shutdown path (stop taking work, `shutdown`, a bounded `awaitTermination`) is verified, a
command-line main's println, a composition root's `Await`, a confirmed `loop-query` false positive, a data case class named `...Service` -- is a dated, specific row of
`scala-mixed-exceptions.tsv` under `Design: <why>`, keyed by its source, its limit its count. `scripts/ratchet-explain <kind> <path>`
lists each instance a row counts.

## Scala warnings are frozen and only fall

**Scala warnings are frozen and only fall** (2026-12-25, the shared library's v0.45.0 warnings gate, `ratchets.scala_warnings`; production
Scala). `project/LintCompile.scala` compiles every module's main sources once more, in a `Lint` configuration of their own (no -Werror,
-Wunused:all / -Wvalue-discard / -Wnonunit-statement / -Wsafe-init, twelve WartRemover warts warn-only; left out as duplicates: `NonUnitStatements` of
-Wnonunit-statement, `Null` / `AsInstanceOf` of `partial-call`, `DefaultArguments` of the `default-*` source rules), and `Lint/ratchetsWarnings` writes what it reported to `target/ratchets/<module>.lint.warnings.tsv`. The
gate counts them per kind (`wart-<name>`, `unused-<choice>`, `value-discard`, `nonunit-statement`, `safe-init`, `scalac-other`) and file
into `test/resources/scala-warnings-baseline.tsv`, frozen once by its introduction (the new baseline file, 2026-12-25), each limit 0: a
row only falls (`PYTHONPATH=vendor/ratchets/python python3 -m ratchets.scala_warnings update` records it), a file without one gains none,
and NO trailer admits a rise (ratchets.tsv names no `scala-warnings-trailer`). The pre-push `sbt` quality step runs it on a production
Scala change, from the lint compile's export (`Lint/ratchetsWarnings`, incremental: the library's `distinctWarnings` writes one warning per source, line, offset and message however many Zinc cycles reported it); `python3 -m ratchets.scala_warnings warnings` lists each warning with its kind. Never write the
warnings file by hand.

## Warnings are fixed, not silenced

**Warnings are fixed, not silenced** (2026-12-25, the shared library's v0.53.0 `suppress-warnings` kind, `ratchets.quality.WarningSuppressions`;
every Scala source, main and test). Every `@SuppressWarnings(...)` and `@nowarn` annotation (bare or qualified, on a class, def, val or
expression) counts per source into `test/resources/scala-safety-baseline.tsv` (`suppress-warnings`, limit 0): the 32 the sources held in 21
files were frozen once by the bump's first `--update` (THE INTRODUCTION), a row only falls and no trailer admits a rise. Fix the warning, or keep
one as a dated, specific row of `scala-warnings-exceptions.tsv` under `Design:`. **The annotations `-Werror` needs are DATED exception rows**
(the owner, 2026-12-25; the library's v0.56.0 `suppress-warnings-exceptions`): the 30 that remained (AnyThrowable's two E235 catches and the 28 in the old-ref
compatibility files, where one of two imports is always unused) are `suppress-warnings` rows of `test/resources/suppress-warnings-exceptions.tsv`, each its
file's annotation count, the baseline holding none; a new one is fixed or takes a row there under `Design: suppress-warnings`. `scripts/ratchet-explain suppress-warnings <path>` lists each.

## A resource opened in a method is released by a closure

**A `finally` that releases by hand what its method opened** (the owner, 2027-01-02: "resources opened in a method are
released by a closure"; every Scala source, main and test, `ratchets.quality.HandReleases`, the library's v0.75.0, opted
in by `quality/baselines/measure-rules.tsv`) is counted per source into `test/resources/scala-hand-release-baseline.tsv`
(`hand-release`, limit 0, only falling, no trailer admits a rise; a block that must stay is a dated
`scala-mixed-exceptions.tsv` row). Use `scala.util.Using.resource` / `Using.Manager`, or a loan helper built on them. An
`ExecutorService` is `AutoCloseable` since JDK 19 and its `close()` waits up to a day, so it takes a loan that shuts it
down with a bounded, logged wait, never `Using.resource`. Release order and exceptions are behaviour: `Using` releases in
reverse order of acquisition and keeps the body's exception, suppressing the release's.

## Scala implicits are explicit by default

**Scala implicits are explicit by default** (every Scala source, limit 0; `implicit-use`): no `using` / `implicit` parameter
clause or context bound of our own (pass the value), no `Ordering` given (name it at the sort), no implicit conversion, context
function or `implicit class` (an `extension`). JSON codec and `CanEqual` givens are allowed.

The owner's word of 2027-01-02; the shared library's `implicit-use`, opted in by `quality/baselines/measure-rules.tsv` (the library's README has what is and is not
counted), frozen at introduction into `test/resources/scala-implicit-use-baseline.tsv`: it only falls, no trailer admits a rise, and a site that
stays is a dated `scala-mixed-exceptions.tsv` row.

## No mutable sinks

**No mutable sinks** (production Scala, limit 0; `mutable-sink`): a callee returns what it finds (failures beside the result),
never writes into a callback or collection handed down for it.

The owner's word of 2027-01-02; the shared library's `mutable-sink`, opted in by `quality/baselines/measure-rules.tsv` (the library's README has what is and is not
counted), frozen at introduction into `test/resources/scala-mutable-sink-baseline.tsv`: it only falls, no trailer admits a rise, and a site that
stays is a dated `scala-mixed-exceptions.tsv` row.

## No pass-through values

**No pass-through values** (production Scala; `pass-through-type` / `-context` / `-chain`, limit 0): a value goes to the function
that reads it, never through functions that only forward it. Compute what the deep callee needs where the value is read and pass
the result; never read the clock again further down.

The owner's word of 2027-01-02; the shared library's `pass-through`, opted in by `quality/baselines/measure-rules.tsv` (the library's README has what is and is not
counted), frozen at introduction into `test/resources/scala-pass-through-baseline.tsv`: it only falls, no trailer admits a rise, and a site that
stays is a dated `scala-mixed-exceptions.tsv` row.

## No mutable state in a singleton `object`

**No mutable state in a singleton `object`** (production Scala, limit 0; `object-state`): no `var`, reachable or written mutable
value or cache shared by the whole JVM; a class the composition root builds holds it.

The owner's word of 2027-01-02; the shared library's `object-state`, opted in by `quality/baselines/measure-rules.tsv` (the library's README has what is and is not
counted), frozen at introduction into `test/resources/scala-object-state-baseline.tsv`: it only falls, no trailer admits a rise, and a site that
stays is a dated `scala-mixed-exceptions.tsv` row.

## No mutable collection in a signature

**No mutable collection in a signature** (production Scala, limit 0; `mutable-signature`): take and answer an immutable one and
keep the mutable one inside the method. The Mongo driver's BSON types are `mutable-allowed`.

The owner's word of 2027-01-02; the shared library's `mutable-signature`, opted in by `quality/baselines/measure-rules.tsv` (the library's README has what is and is not
counted), frozen at introduction into `test/resources/scala-mutable-signature-baseline.tsv`: it only falls, no trailer admits a rise, and a site that
stays is a dated `scala-mixed-exceptions.tsv` row.

## Coverage only falls; surviving mutants go to zero

**Coverage only falls; surviving mutants go to zero** (the owner, 2026-12-25; production Scala, the shared library's v0.46.0 report
gates). The weekly `.github/workflows/code-reports.yml` writes every production module's scoverage and stryker4s reports
(`scripts/coverage-report`, `scripts/mutation-report`) and then judges them, per FILE: `ratchets.uncovered_gate` (statements no test
ran, `test/resources/uncovered-baseline.tsv`) and `ratchets.mutants_gate` (Survived + NoCoverage mutants,
`test/resources/mutants-baseline.tsv`). COVERAGE is a falling-only ratchet with no zero target. SURVIVING
MUTANTS are frozen per module, then cut to ZERO module by module (the owner's 5a/6a): a test kills them. **No exception rows, no excluded
files** (the owner, 2026-12-26): `test/resources/mutants-exceptions.tsv` stays empty (`scripts/code_reports_test.py` refuses a row) -- an
equivalent mutant is made catchable: inject the clock or randomness so a test hits the exact boundary, delete the redundant code (verified
from every caller, in its own commit), or rewrite it; behaviour is pinned by a test first and never changes. **A log call BELOW ERROR is
Ignored and untested** (the owner, 2026-12-28 "1b": ERROR and alert texts stay mutated and asserted -- someone acts on them; it narrowed 2026-12-27's all-levels rule, which had widened 2026-12-26's below-ERROR rule): the mutation job's fork overlay sets `strykerMacroCalls := Seq("trace", "debug", "info", "warn")`, matched by
method NAME alone, so no production method of ours carries one of those names (a test holds it). A rise needs a test, or its baseline row raised under `Coverage:` / `Mutation:` -- the weekly run records its own falls (2027-01-01: no push
measures either report, so the library's fall lock had turned every lane's improvement into the next weekly red, Code reports 52976613528):
each gate's step first runs `scripts/ci/report_gate_falls.py <gate>`, applying every measured fall and no rise to the run's baseline,
so the gate fails only on a rise, a new or unmeasured file, or a thin measure; recording them is downloading the
`<gate>-baseline-recorded` artifact over `test/resources/` and committing it. THE MUTANTS INTRODUCTION (2027-01-01): a production
module's FIRST full mutation measurement is frozen as its rows, once; the modules already introduced are the `module` rows of
`test/resources/mutants-introductions.tsv` (a row at 0: measured to zero, not never measured), and the step adds the row and the rows of
a module measured in full for the first time to the same artifact (committed under `Mutation:`). A module or shard no report names is
could not measure (exit 2), never introduced at zero. A local run records with `PYTHONPATH=vendor/ratchets/python
python3 -m ratchets.<gate> update` over its reports (the gate reads them at their repository paths). Both go highest-value code first -- movies has no money path, so: the identity
resolver, the scrapers' parsing, the read-model projection. Never on a push: the reports take hours, so a red is the weekly run's issue, not THE GATE.

## Lists: `Nil`, and prepend

**Lists: `Nil`, and prepend** (the owner, 2026-12-13: "don't use List.empty, use Nil, it's idiomatic Scala, also don't append
to List, prepend then reverse (if reversed is not okay), drop this to zero"; every Scala source -- production, tests, it,
page, the kits, `project/`). An empty List is `Nil` (typed where inference needs it: `var seen: List[String] = Nil`,
`foldLeft[List[T]](Nil)`), never `List.empty` or `List()`; a List grows at its head -- `x :: acc`, then one `.reverse` where
order matters -- never `acc :+ x`, `acc :+= x` or `acc ++ List(x)`; a sequence that must grow at its end is a `Vector`,
`ListBuffer` or builder. Good: `rows.foldLeft[List[Row]](Nil)((acc, r) => r :: acc).reverse`. Bad: `rows.foldLeft(List.empty[Row])(_ :+ _)`.
Counted per source by the pre-push `sbt` quality step (`ratchets.quality.ListEmpties` and `ListAppends`, scalameta) into `test/resources/scala-safety-baseline.tsv`,
`list-empty` and `list-append`, limit 0 and no row: no trailer and no exception row admits one. The append measure reads
each source tree's compiled TASTy, typed (`coupling.sbt`'s `qualityTastyInputs` lists every tree, `ListAppendInputsSpec`
holds it so). The build's own `project/` sources -- Scala 2.12 under sbt 1, no TASTy, outside the library's `src/` walk -- are
held by `repochecks`' `BuildListIdiomsSpec` from their text: it counts a left side whose text proves it a List (a literal,
`Nil`, `.toList`, a cons, a name the source declares a List, a fold seeded with one).
Vector, Seq and Array appends are fine.

## Typed ids, not strings

**Typed ids, not strings** (the owner, 2026-12-09: "add ratchets and start fixing the code"; "keep going until all is fixed or
exempted"; production Scala, `ratchets.quality.TypedIds`). A parameter or field naming an entity's id -- `filmId`, `tmdbId`, `cinemaIds`,
`citySlug`, anything ending in `Id` / `Ids` -- is never a bare `String`, `Int` or `Long` (or a collection of one): a film id and
a venue id must not be silently swappable. THE ONE FORM is a Scala 3 opaque type with its companion, as `models.FilmId` is:
`opaque type TmdbId = Int; object TmdbId { def apply(value: Int): TmdbId = value; extension (id: TmdbId) def value: Int = id;
given CanEqual[TmdbId, TmdbId] = CanEqual.derived }` (plus `given Ordering` where ids are sorted). Not a value class
(`final case class X(value: String) extends AnyVal`): Scala 3.10 eta-reduces `id => f(id.value)` to `f` and the boxed id then
fails `f`'s String cast at run time (2026-12-09, `TypedIdsSpec`); an opaque id IS its String at run time, so a BSON or JSON
macro codec, a Twirl `@id`, a log line and a hash map treat it exactly as the String it replaced -- wire formats stay
byte-identical with no codec of its own -- while the compiler refuses it where another id or a raw String is meant, `==`
included (the `CanEqual`). One type per id kind, in `models` (or the package owning the entity), reused, never a parallel one;
`.value` only at the wire edge (a hand-built BSON document or filter, a path or payload parsed, a log of the raw form). Good:
`def afterRender(filmId: FilmId)`. Bad: `def afterRender(filmId: String)`, or a `.value` unwrap in the middle of domain code.
Counted per source by the pre-push `sbt` quality step into `test/resources/scala-typed-ids-baseline.tsv` (`string-id`), which
only falls -- no trailer raises it: a new id takes its type, or a file whose whole job is a wire shape (a scraped site's JSON
DTO, a codec) is a dated `string-id` row of `scala-mixed-exceptions.tsv`, keyed by its source, under `Design: <why>`. Typing a
parameter types its callers and callees in the same change. `scripts/ratchet-explain string-id <path>` lists each id a row counts. **The crash itself is ratcheted too** (the owner, 2026-12-17, adopted from a sibling repository: "start working on
reducing it to zero not exempted"; every Scala source, `ratchets.quality.ValueClassLambdas`): a lambda `x => f(x.value)` over a value class,
`f` a function VALUE (a parameter or a local val), is eta-reduced and throws ClassCastException -- `quality`'s
`ValueClassShapes` runs each shape on the compiler and `ValueClassLambdasSpec` holds the measure to it. Counted per source into
`test/resources/scala-value-class-baseline.tsv` (`value-class-lambda`, frozen 2026-12-17, only falling, no trailer admits a rise);
the fix is the ONE FORM above or the working shape at the site (a pattern, `xs.map(_.value).map(f)`, a parameter typed with its
opaque type), a kept one a dated row of `scala-mixed-exceptions.tsv` under `Design: <why>`.

## JSON is decoded into classes

**JSON is decoded into classes** (the owner, 2026-12-13: "I want all json to be mapped to classes and then used"; "make it a
rule and convert"; production Scala, `ratchets.quality.HandJson`). Every JSON input is decoded with play-json into a case class and used as
that value; nothing walks it by hand. **Always a transition step:** the JSON decodes into WIRE case classes (DTOs) mirroring the
response (`Json.reads`, or a `(__ \ "x").read[T]` combinator `Reads` where a field is renamed or loosely typed), and a separate
pure function maps the DTOs to domain objects. The one exception: a domain type may be decoded straight into when that bends it
to nothing -- no extra field, wire name, wrapper level or loosened type on it to fit the input, its `Reads` doing the renaming and
flattening itself; that case is left to review, not measured. Messy third-party JSON is tolerated by the DTO: `Option` fields and
defaults, never by reading it by hand. Good: `final case class FilmDto(title: String, year: Option[Int] = None)` with
`Json.reads[FilmDto]`, `Json.parse(body).as[Seq[FilmDto]].map(FilmDto.toFilm)`. Bad: `(js \ "title").as[String]`,
`case JsObject(fields) =>`, `js.as[JsArray].value.map(...)`, a `Json.parse(body)` kept as a `JsValue`. **Add tests if needed
when migrating** (the owner, 2026-12-13): a converted reader has (1) a spec replaying its recorded fixture, written against the
old code first when none exists; (2) an equivalence proof that the decoded domain values are unchanged; (3) a decode test for
each new `Reads` -- a real fixture decodes, and one with an optional field absent still decodes. COUNTED per source by the
pre-push `sbt` quality step into `test/resources/scala-hand-json-baseline.tsv` (`hand-json`), by the syntax: a lookup on a value
(`js \ "x"`, `js \\ "x"`, `js \ 0`; a path rooted at `__` / `JsPath` is a `Reads` and never counts), a node match (`case
JsObject(..)` / `JsArray` / `JsString` / `JsNumber` / `JsBoolean`, `x: JsObject`) or a raw decode (`.as` / `.asOpt` / `.validate`
into `JsValue`, `JsObject`, `Seq[JsValue]`, ...) outside a `Reads` (inside one it is a lenient scalar's), and a `Json.parse`
not decoded at once into a class. `.fields` / `.value` are not JSON by their syntax and count at the raw decode or match
reaching them; writes (`Json.obj`, `JsObject(...)` built) are not measured. Frozen 2026-12-13, only falling, a new source's
limit 0; the two exceptions: the JSON-LD flattening and TmdbStore's JSON-to-BSON conversion (`bsonOf`, the stored format kept
stable), named rows of `scala-mixed-exceptions.tsv` (the owner, 2026-12-14); every
other source stays at limit 0, no trailer admits a rise. `scripts/ratchet-explain hand-json <path>` lists each instance a row counts.

## A port's cross-cutting concerns are decorators

**A port's cross-cutting concerns are decorators** (the owner, 2026-12-14: "add a rule that would do the HttpFetch refactoring
generically in the future"; every Scala tree -- production, test, it, fixtures, the kits; `ratchets.quality.PortDecorators`). A PORT is a
trait whose implementations stack as a chain -- `HttpFetch` today -- registered by a `port` row of `test/resources/design-rules.tsv`
(its trait and variants, its forwarding base, its transports, its pure fakes, the calls that build a transport): adding a port's
row brings it every rule here. (1) Each cross-cutting concern -- retry, pacing or throttling, caching or memoizing, a request
journal, a reply tap, telemetry, failure classification, gap or miss handling, a header policy, fixture replay -- is ONE generic
decorator on the port's forwarding base (`ForwardingHttpFetch`), the same one in production and in tests, found before a new one is
written (`RetryingHttpFetch`, `PacedHttpFetch`, `MemoizedHttpFetch`, `CountingHttpFetch`, ...). (2) A wrapper extends the
forwarding base, never the bare trait, so no contract member (`getBytes`, the header `get`, `getReply`, a note) is dropped. (3) Only
the named TRANSPORTS perform the IO and build a transport (`RealHttpFetch` over `HttpTransport`, `ZyteFetch`); a stub is one of the
named pure FAKES (`ConstantHttpFetch`, `ScriptedByUrlHttpFetch`, `FailingHttpFetch`, ...). (4) A client takes the port injected: it
never subclasses it nor builds its own `HttpClient`. (5) "Is this failure X" (overload, not found, retryable) is decided by ONE
shared classifier per port, never re-derived in a layer. Good: `final class RequestJournal(next: HttpFetch) extends
ForwardingHttpFetch`, `new ZyteClient(http: HttpFetch, key)`, `new ScriptedByUrlHttpFetch(url => body)`. Bad: `class
RequestLog(inner: HttpFetch) extends HttpFetch` (drops `getBytes` and the POST headers), `new GetOnlyHttpFetch { def get(url:
String) = body }` inline in a spec, a client's own `HttpClient.newBuilder()`. COUNTED per source by the pre-push `sbt` quality step
into `test/resources/scala-ports-baseline.tsv`: `port-bare-impl` (a class, object, trait or anonymous instance extending the port's
trait or a variant and not its base; the port's own types, transports and fakes aside), `private-transport` (a transport
constructor called outside a named transport) and `port-subclass-client` (a `...Client` extending the port or its base). Frozen
2026-12-14 and only falling (the fall lock): NO trailer raises it -- a new link is folded onto the base, a fake or the injected
port, or kept as a dated, specific row of `scala-mixed-exceptions.tsv` under `Design: <why>`. Rules (1) and (5) are review-enforced.
`scripts/ratchet-explain port-bare-impl <path>` lists each instance a row counts.

## Extract repeated patterns at two uses, not three

**Extract repeated patterns at two uses, not three.** A multi-line shape written a second time — a fake repository
inside every spec, a regex + `replaceAll` chain in two parsers, a "load fixture and feed through this client" helper,
a worker-pool scaffold, a `NFD → strip diacritics → ł→l → lowercase` chain, a JSON-LD-block idiom — gets extracted
(a `private[services]` helper, a shared `*/src/test/scala/...` base, a method on the most relevant class). Trivial
inline statements are exempt ("three similar lines beat a premature abstraction"). Put the shared piece where most
callers already see it without new cross-package imports; delete the inline copies in the same commit; name it
after the concept (`InMemoryMovieRepository`, `ProductionLineRegex` — not `FakeRepository`, `parseHelper`).

## SOLID, with Dependency Inversion as the load-bearing one

**SOLID, with Dependency Inversion as the load-bearing one.**

- Every non-trivial collaboration is wired in `AppLoader` (the composition root); everything else receives
  abstractions through constructor parameters — `class FilmwebRatings(tmdb: TmdbClient, filmweb: FilmwebClient)`,
  never constructing collaborators inside. Constructors and parameters take the abstraction, never a concrete class;
  production code never references a test subclass.
- Reaching for a feature flag to toggle behaviour usually means a missing abstraction: a trait with two
  implementations, picked at the composition root.
- Single responsibility: one reason to change per class (`ImdbIdResolver` vs `ImdbRatings`); treat
  `Manager`/`Handler`/`Util`/`Helper`/`Processor` names as a smell.
- Open/closed: a new cinema is a new `CinemaXClient` on the scrape contract (`ScrapeReaper` unchanged); a new rating
  site is a `*Ratings` class on the rating-site port (`SiteRatings.Site`: its find and read; `SiteRatings` unchanged),
  its row columns in `RatingColumns`, plus one `RatingSource` entry in `RatingSources`.
- Liskov: an `InMemoryMovieRepository` honours `MovieRepository`'s write-through contract; callers never need
  `isInstanceOf`.
- Interface segregation: `MovieRepository` stays the persistence contract (`findAll`, `upsert`, `updateIfPresent`,
  `delete`, `enabled`, `close`); a read-only caller gets a `MovieRepositoryReader` sub-trait.
- **Never suffix a class with `Impl`.** Name what makes the implementation distinct (`MongoMovieRepository`,
  `InMemoryMovieRepository`, `HttpFilmwebClient`). With only one implementation and no good name, you don't need the
  trait yet — collapse it until a second appears. Test: would a reader guess from the name what it does?

## Coupling is reviewed on every change, and only falls unless a commit says why

**Coupling is reviewed on every change, and only falls unless a commit says why.** `scripts/coupling-report` measures
the production code from Zinc's own class-dependency record and, between the classes of one source file (which Zinc
does not record), their class files -- which also take off the file's imports Zinc charges to its last class (`sbt
couplingReport`, the library's `ratchets.bytecode.CouplingReport`): the
module matrix, each package's Ca/Ce/instability/abstractness/distance, the package cycles with the class references
behind every edge (`--out DIR` keeps every reference, `edges.tsv`), the top fan-in/fan-out classes and god hubs, split
packages. **The package graph has no cycle** (0 since 2026-11-18, the owner's decision): the pre-push `sbt` check
(`scripts/ci/coupling_ratchet.py`) refuses any package cycle edge, naming the class references behind it, and no
`Coupling:` trailer or baseline row excuses one. `test/resources/coupling-layers.tsv` gives every package its layer
(tools < models < settings < clients/services < controllers < modules/diagnostics) and, inside the services and
composition-root layers, its RANK: a package uses only its own layer and rank or lower ones, so an edge that would close
a cycle is refused first as an upward edge, saying which direction is allowed; a new package takes its row (and rank) in
the commit adding it, and an `allow` row, a moved layer or a changed rank needs the same trailer as a baseline rise. A
package is its top two segments, unless a deeper one has a row of its own there (`services.identity.agreement`): that one is
measured as a package of its own -- its cycles, rank, Ca/Ce/D and rows (the owner's "do b", 2026-11-20; `limit
distance-measure 2`, which re-took the distance rows and kept their ceilings). The
ratchet also holds the code to `test/resources/coupling-baseline.tsv`: no new cross-module edge kind, no package's Ce
past its row. **Two limits** (the owner, 2026-11-18): a class's fan-out ≤ 9 and, for a package of 8+ types, its
distance D ≤ 0.20. **Fan-out counts only COLLABORATORS** (the owner, 2026-11-19: "ignore data types and other
non-collaborators"; `Collaborators`, read from the class files; every type's verdict and why in `--out`'s
`collaborators.tsv`). A type is a COLLABORATOR when it holds state (a field written after construction -- a `var`, a
hand-rolled cache --, or a field of a mutable or effectful library type: a mutable collection, cache, clock, stream,
logger, client), carries a function in an instance field (`ProjectionDraft`'s closures), does IO or reads the world
(clock, environment, files, network, database, randomness, threads, logging, metrics), is a trait with no
implementation or a collaborator implementing it (an interface), or holds or extends a collaborator, or reads an
object that reads the world (`TitleNormalizer`: its memo caches; `LatestTitleYear`: its clock). Calling an object
that only keeps private state (a memo of a pure function) passes nothing on to the caller's type; a class calling it
counts it. Everything else is DATA: immutable, effect-free and
holding only data -- case classes and objects, enums, hierarchies of such, value classes, record-like final classes of
vals, objects of constants and pure functions (a string helper), pure strategy objects; a lazy val is data (computed
once from its owner's fields, never written again). A nested type is judged by itself: using `StageRelays.Relay`
(data) is no coupling, calling `StageRelays`' own functions is. A data type's method may take a collaborator as a
parameter: the caller holds it, and counts it. A class's own supertypes are no collaborator of it, and a collaborator
and an interface it implements are ONE (handing a `TitleNormalizer` on as its `TitleForms` costs nothing: segregating an
interface never raises a fan-out). Cycles, layers, module edges and a package's Ca/Ce/D still read every
dependency (a data type's users do make its package harder to change). **A package's abstractness A counts collaborator types only** (the owner, 2026-11-26): A = abstract collaborators ÷ collaborators, like fan-out, so
data types (case classes, enums, constants) no longer dilute it; a package with no collaborator type has A = 0; I (Ce, Ca) is unchanged. **INFRASTRUCTURE packages** (the owner, 2026-12-02; `infrastructure` rows of `coupling-layers.tsv`, today `tools.concurrent`: SerialRunner, AtomicState, ExpiringSnapshot, KeyedSerial) are read as the JDK's `java.util.concurrent` is: their types are never collaborators (no fan-out, no A), a field of one is state (its holder is a collaborator), and cycles, layers, module edges, Ca and Ce still see them. **Logic does not hide in data** (the owner, 2026-11-26: "protection against logic / complexity being hidden in data types"): a data type counts in no fan-out and no A, so it stays data-sized. (1) A type the classifier calls data that holds more than 4 non-trivial methods or more than 9 decisions in all (`DataCoupling.withLogic` over `WrittenCode.logic`, read from the class files: accessors, the compiler's `copy`/`apply`/`equals`/... and lazy-val machinery do not count, a lambda's decisions count as its method's; the cut is the 95th percentile of the 4812 data types, three quarters of which hold none) is a COLLABORATOR for fan-out and A, `collaborators.tsv` saying `data type with logic: N methods, total cognitive C` (C is a bytecode count of decisions, not the source's nesting-weighted cognitive complexity); it does not spread to the types holding it. The 275 such types at its 2026-11-26 introduction were mostly objects of "pure" helper functions. (2) A data type referencing more than 9 other types of any kind is a BAG: a frozen `databag` row (only falls; a new one fails -- split it or hand its shapes on as one value; one whose width is its job, a venue registry or a wire codec, is kept instead as a dated `databag <type>` row of `test/resources/quality-exceptions.tsv` under `Coupling: <why>`, held to its limit there and never a baseline row, 2026-12-17). A bag is a data type the logic rule does not already count as a collaborator (the owner, 2026-12-17; `DataCoupling.withLogic`: its class or its object past the cut): such a type is held by its users' fan-out and its own `datafanout` row instead. (3) A collaborator class using more than 15 distinct DATA types (about the 95th percentile) has a frozen `datafanout` row on the same terms: a class drowning in domain shapes; one whose width is its job (a registry, a composition root, a configuration resolver) is kept instead as a dated `datafanout <class>` row of `test/resources/quality-exceptions.tsv` under `Coupling: <why>`, held to its limit there and never a baseline row, like a `databag`. (5) The library's two other data rules (2026-12-20) are FROZEN kinds on the same terms (2026-12-21): `logic-fanout` <class> (its collaborators as `fanout` counts them plus every data type past the logic cut, limit 9) and `collaborator-distance` <package> (D with A over its collaborators alone, limit 0.20); a new row is refused, a frozen one only falls, and one whose width is its role (a composition root, a registry, a class whose fan-out is already exempt by its role) is a dated `logic-fanout <class>` / `collaborator-distance <package>` row of `test/resources/quality-exceptions.tsv` under `Coupling: <why>`, never a baseline row. **A typed id counts as the primitive it is** (the owner, 2026-12-10: "count ids as primitives"): an opaque type aliasing a `String`, `Int` or `Long` (`DataCoupling`) adds nothing to a `datafanout` or `databag`, since it replaces a String that never counted; an opaque alias of any other type, and a case class, still do. (4) `test/resources/coupling-collaborators.tsv` records every top-level type's verdict (`--update` writes it): a type that the file has as a collaborator and the code now measures as data is refused until recorded, and the commit recording it carries `Coupling: <why it is data>`; flips to a collaborator are listed in the ratchet's output, and a type new, gone or turned collaborator is refused until recorded (no trailer: the file never lags the code, so `--update` writes only what the change moved; likewise the baseline holds a `module-edge` pair alone, at 1, never its count). The Python ratchets (`py-quality`, agentctl's `quality/`) count every import alike and treat no module as data, so nothing is added there. What was past the limits then is frozen (`fanout` / `distance` rows, which only fall); a class or package
NEWLY past a limit fails, and neither `--update` nor a trailer admits it -- cut it (a trait at the seam, a leaf value type
down to `models`, a generic helper to `tools`), or add an exemption row to `test/resources/coupling-exemptions.tsv` with a
`Coupling: <why>` trailer. **An agent may exempt a genuinely new class** (the owner, 2026-11-19) with a `class` row: a
SPECIFIC why naming its role and the collaborators it needs (`pipeline stage: clusters a family's members; needs the
evidence, edges and solver it sequences` -- linted: 40+ characters besides the class name, no generic `complex` /
`needed` / `for now`), its `added` date column, and `Coupling: exempt <Class> — <reason>` in the commit's FINAL trailer
block; every fan-out row added (root, registry, config, class) is held so. `coupling-exemptions.yml` runs `scripts/design-rules/weekly_exceptions.py
--since 7d` every Monday, ONE list over the registry of every exception table (`scripts/design-rules/exception_tables.py`; a new
table is registered there) and the `Design:` escapes: the week's new rows (date, commit, trailer, row) go to its summary and to an
owner-assigned issue, and he strikes any he does not accept. Its categories: the composition roots (`modules.*`, `diagnostics.*`), registries (venue
rosters, scraper catalogues) and the foundation packages (`models`, `tools`, `settings`, `services.titles`: stable and
concrete on purpose). Prefer cutting the dependency (a trait at the seam, the class
moved to the package that owns it or one rank down); when a Ce rise or a new module edge kind is right, keep it as a dated
`ce <package>` / `module-edge <a->b>` row of `test/resources/quality-exceptions.tsv` (its limit the value kept, its commit
carrying `Coupling: <why>`): no trailer raises those baseline rows (2026-12-16); a kept `ce` row is held there and is no baseline row, like a `databag` (2026-12-20). A fall needs no trailer: `--update` records it, so the ratchet
tightens. **A frozen class may be split stepwise** (the owner, 2026-11-18): a commit carrying `Coupling: split of <X>`
(`... into <A>, <B>` when the pieces are ambiguous) with the `--update`d baseline freezes each piece at its own value
when every piece takes over X's code (git sees its file as a rename or copy of X's, or 2+ of X's members moved into it:
an unrelated class claims nothing), each is strictly below X's row, and the UNION of what the pieces and X's remainder
reference (their references to each other aside) lies within X's frozen reference set at the base
(`test/resources/coupling-fanout-refs.tsv`, written by `--update`): the split adds no dependency, though pieces sharing
X's types may sum past its row. The pieces' rows then only fall, and a piece at 9 or less needs none. In that commit
the frozen distance row of a package holding X or a piece, or one their references reach, may rise by 0.02 at most,
re-frozen there; elsewhere D never rises. **That 0.02 is cumulative, not per split** (the owner, 2026-11-19): each
`distance` row carries a fixed ceiling, its `distance-cap` row (its 2026-11-19 value + 0.02); a split stops there, a fall
lowers the ceiling with the row (min(ceiling, row + 0.02)), and nothing raises it -- `--update` keeps it, and over a
conflicted baseline (agentctl's regen) takes the least of every side's. A package at its ceiling frees D before the next
split (a leaf value type down to `models` / `tools`, as 84a5db6d1 did for `services.movies`); `scripts/coupling-report
--check-split` says the headroom left. **A rename keeps its row** (the owner, 2026-11-19): a frozen `fanout` (or
`distance`) row carries over to the class's (package's) new name, the old row gone, when git sees the source renamed
(`git diff -M` over the pushed range) or `scripts/pure-move-check` calls the commit PURE, and the new value is at or below
the old row; no trailer. A rise, one name gone to two, or another class taking over the old one's code is no rename --
a split goes through the split rule.

## Tools for a split or a cut

**Tools for a split or a cut** (the owner, 2026-11-20; each reads the coupling report's own graph, no code changed):
`scripts/class-cycles <package> [--order 'a<b<c' | --order FILE]` -- the strongly connected components of the classes
inside a package (and its sub-packages), and every class edge pointing up a proposed order of groups of them (`a<b<c`,
each a comma list of names or `*` patterns, or a `<class><TAB><group>` table): what a split must cut first.
`scripts/coupling-report --simulate <moves.tsv>` -- `<class or pattern><TAB><package>` moves, `<class><TAB>into <class>`
folds (the union rule) and added `layer`/`rank`/`allow` rows, measured as the report would after them: each changed
package's A, I, D and Ce, the baseline rows that change (cycles, layer and rank violations, Ce, distance, fan-out) and
every affected class's fan-out (it reproduced 8b559c495's `services.movies` 0.27 -> 0.18 exactly). `scripts/coupling-report
--exemption-slack` -- every `class` exemption row's collaborators read from its class files' methods: pass-through
(only forwarded into a constructor), builder (used only while built), co-used (the same methods use them all), reached
through another that hands it out, each with the suggested cut and its fan-out after; a class within the limit after it
is a stale exemption, raised weekly by `coupling-exemptions.yml`. A refactor's equivalence phase uses the library's
`ratchets.testsupport.Equivalence.assertEquivalent` (frozen copy vs rewrite over recorded inputs, byte-identical lines, a deliberately
broken reading must be caught first; `test-layers` skill).

## Code quality ratchets

**Code quality ratchets**, the same model over the production Scala's text (the `quality` module, scalameta;
`scripts/quality-report`, held by `scripts/ci/quality_ratchet.py` in the pre-push `sbt` check on a production Scala
change): every method's cognitive complexity (Sonar's) ≤ 10, cyclomatic ≤ 10, inner defs ≤ 2
(`test/resources/complexity-baseline.tsv`); method ≤ 50 lines, file ≤ 500
(`length-baseline.tsv`); no new clone group of 50+ tokens (PMD CPD, `package`/`import` lines not
counted) and no group gaining a copy (`duplication-baseline.tsv`; since 2026-12-09 a group kept on purpose is a `copies` row of `scala-mixed-exceptions.tsv`, keyed by its sorted file pair, its limit its copies, the same table and terms as the mixed methods'). Cognitive complexity skips a partial-function literal of one unguarded case with an irrefutable pattern (`{ case (a, b) => ... }`: no increment, no nesting), as the `mixed` measure does (the owner, 2026-12-15). Tightened 2026-11-20 (from
cognitive 15, file 800, clones 100 tokens) once every row was within the old limits: what was past the new ones is
frozen, the next work list. **Hand-written data tables stay Scala literals** (the owner, 2026-11-22: never moved to a
TSV to shrink them) and are an exemption category, not frozen rows: each is declared in
`quality/baselines/quality-data-tables.tsv` (a specific why and an `added` date, linted as the coupling exemptions; a row
added carries `Length: <why>`), and the measure (`ratchets.quality.DataTables`) reads from the code that it is DATA -- a member
`val` of an `object` of literals, constructors and collections, no def, branch, lambda or block, or the push fails
naming the line. A declared table counts as no method and its lines not toward its source's file length. Move a table
out of an object holding logic only when it pushes that object's or source's measures past a limit. Each baseline freezes what is over a limit today; a new method or file over
one, or a frozen row rising, fails until split, or kept as a dated row of `test/resources/quality-exceptions.tsv` (THE
NEW-CODE RULE below; its row under `Complexity:` / `Length:`); no trailer adds a baseline row; a fall needs none. A moved source keeps its rows only when git sees the rename (`git diff -M`) and no value
rises in the move. `scripts/hotspots` (a report, not a gate; monthly as the `quality-hotspots` release's
assets) ranks sources by 90-day relative churn × cognitive complexity and names change-coupled pairs across packages.
`scripts/ratchet-explain <kind> <key>` says why a Scala `mixed`, `clock-reads`, `repeat-reads`, `fanout`, `datafanout`, `databag` or `ce` row counts (its sites and decisions, a chain's reads and frames, the types counted with their verdicts, the exception covering it), read from the measures' own output; a confirmed false positive is fixed by first adding its pair -- the shape that must not count and its twin that must -- to `common/src/test/scala/tools/measurefixture/FalsePositives.scala`.
A lane's report pastes `scripts/ratchet-diff <base>..<head>` (every changed row, fell / rose / new, `--measure` for
unrecorded falls), never hand-written numbers; a split is checked with `scripts/coupling-report --check-split <X> <piece>...`.
**The Scala TEST code's clone ratchet** (the owner, 2026-12-09: "add ratchets and start fixing the code"; the `test-duplication` ratchet of
`scripts/ci/quality_ratchet.py`, run by the pre-push `sbt` check's quality step whenever a `*/src/{test,it,page}/scala`, testkit or itkit source
changes, beside the production measure, its own thread, no added wall time there): the same PMD CPD measure as the production sources' (50 tokens,
`package`/`import` lines blanked; `ratchets.quality.TestClones` over every module's `src/test`, `src/it` and `src/page` Scala and the testkit and itkit
sources) holds the test code's clone groups to `test/resources/test-duplication-baseline.tsv` (`test-clone-lines <path>`, the lines of a test
file inside a clone copy, one row a file; frozen 2026-12-09 as clone groups, 0 since 2026-12-10 (686b60fb95), a row only falling, NO trailer admits a rise): a new file with clones, or one gaining clone lines, is
extracted (a shared spec base, testkit, an existing fake or builder, "Extract repeated patterns at two uses") or kept as a dated, specific
`test-clone-lines` row of `scala-mixed-exceptions.tsv` under `Design: <why>`. **Test method length is held too** (the owner, 2026-12-16: "make it a
rule for new code"; the `test-length` ratchet, same step and trees, `ratchets.quality.TestClones`): a test method past the production 50-line limit is a
`test-method-lines <path>:<Owner.method>` row of `test/resources/test-length-baseline.tsv` (75 methods in 64 files frozen 2026-12-16, only
falling; probe: `quality/runMain ratchets.quality.QualityReport`'s ms line, base: 2026-12-16 0030163dbb 26.4 / 31.3 s, after: 28.8 / 27.2 s --
the test sources are parsed once for the families and the lengths); a new one is split, or kept as a dated `test-method-lines` row of
`quality-exceptions.tsv` under `Length: <why>`; no trailer adds a baseline row.
**The concept duplication ratchet** (the owner, 2026-12-23: "ratchet concept / code duplication"; pre-push `concepts`, `scripts/concept-gate`,
the shared library's `ratchets.concept_gate`, a few seconds): the same concept written twice -- other names, other literals, a few tokens
more or less, or one run of statements inside two different functions -- in the held Python, the production JS/TS, Scala, Swift and Kotlin (`ratchets.tsv`'s
`concept-*` rows; self-tests, fixtures and vendored code are not read), which the 50-token clone groups cannot see. Scala is read through
scalameta (`ratchets.quality.ConceptUnits`, whose units file `scripts/concept-gate` writes through `sbt-warm` only when a tracked production source
changed since it was; Swift and Kotlin have readers of their own; the gate refuses, exit 2, a units file whose sources are missing, extra, stale or unread; the pre-push `concepts` check
thus also runs on a production Scala change). THE ONE VERDICT is the per-language `concepts-total py` / `js` / `scala` / `swift` / `kotlin` rows of `test/resources/concept-baseline.tsv`: each it only
holds or falls (`scripts/concept-gate update` records a fall), and NO trailer admits a rise -- extract the concept into one function both
call; a refusal names the files whose `concepts <file>` rows rose (those rows say where the members are, re-recorded by every update, never
judged). A pair right as it stands is a dated `concepts <file>` row of `test/resources/concept-exceptions.tsv` under `Duplication: <why>`.
`scripts/concept-gate groups` lists every group ranked by tokens x members, both places and why they match: the work list.
**The JS/TS quality ratchet** (the owner, 2026-11-21; pre-push `jsquality`, ~2-3 s) holds the production JS/TS
(`web/src/main/assets/js/`, `infra/version-dashboard/src/`: `scripts/js-quality/ratchet-areas.tsv`) to
`test/resources/js-quality-baseline.tsv` on the same limits -- cognitive / cyclomatic 10, inner defs 2, function 50 lines,
file 500, clone sets of 50+ tokens, fan-out 9, directory D 0.20, no module or directory cycle -- a key kept past one a
dated `quality-exceptions.tsv` row, no trailer adding a baseline row (THE NEW-CODE RULE); `scripts/js-quality-report --update`
(the library's `ratchets.js_quality`, configured by the `quality-language js` row of `ratchets.tsv`; its measure is the library's node package, `vendor/ratchets/node/js-quality`; the families and the Twirl templates' inline scripts, which only movies measures, are its `extra-rows` command, `scripts/js-quality-report --extra-rows`)
records falls, and `scripts/ratchet-diff` lists its rows as `js <kind>`. Tests, page tests, Playwright and scripts are
reported (`scripts/js-quality-report`), never gated. No rename credit: a moved file's rows are new rows.
**The Python quality ratchet** (the owner, 2026-11-22, with the shell-to-Python migration; pre-push `pyquality`; the shared library's `ratchets.py_quality` and `ratchets.py_types`, run through `scripts/py_quality_report.py`, with this repository's families, strict files and Python environment given as `ratchets.tsv` settings) holds every
Python tool (`scripts/`, `.github/scripts/`, `infra/bin/`, `infra/nix/files/`, `android/` / `ios/scripts/`) to
`test/resources/py-quality-baseline.tsv` on the same limits and trailers, plus strict pyright (its own `test/resources/py-types-baseline.tsv`) in two kinds (the Unknown{Variable,Argument,Member,Lambda}Type cascade rules and reportMissingImports are warnings, not counted: `docs/pyright-rules-review.md`):
**annotation debt** (`pyright <file>`: reportUnknown*, reportMissingParameterType, reportMissingTypeArgument), frozen per-file rows that only fall (a file kept past it: a dated `pyright` row of `quality-exceptions.tsv` under `Typing:`; no trailer raises a row), and **every other error rule** (`pyright-other`: an argument, a return, an attribute, an unused name, ...), limit 0 and NO row, ever -- refused outright like nosync's `sync-use`: no `Typing:` trailer, exemption or `--update` admits one (the owner, 2026-12-07: "don't allow these to raise for any reason in the future"; agentctl's `quality/` holds the same split); `scripts/py-quality-report --update` records falls. **A migrated tool has no row** (the owner, 2026-11-23): a
tool of `scripts/shell-py-progress/migrate-tools.tsv` and every `.py` file new since the migration's base that it reaches
(`scripts/ratchets_lib/migrated.py`) past a limit is refused even with a trailer -- "migrated tools stay under the bar --
split it". A migrated tool keeps its path, CLI and output, and its
black-box `<tool>_test.py` (`scripts/lib/harness/cli_harness.py`) passes byte-unchanged on the shell tool and on the Python one.
**Every reduction is locked in; every language but bash is ratcheted** (the owner, 2026-11-28: "all complexity that you
reduce -- add ratchets for it, make it a rule"). THE FALL LOCK: every ratchet -- Scala quality and coupling, `pyquality`
(pyright too), `jsquality`, `mobilequality`, the design rules, `shellgate` -- REFUSES a push whose measure is below its
baseline unrecorded, naming the update command (`baseline_ratchet.refused_falls`, vendored to agentctl): record the fall
(or a rename's re-key) in the push making it, no trailer needed.
**THE NEW-CODE RULE: fix all or exempt with reason** (the owner, 2026-12-16: "fix all or exempt with reason"; "make it a rule for
new code"). New code meets every limit, or its key takes a DATED row of an exception table -- a specific `<role>: <why>`
(linted), its limit the value measured (a rise refused, a fall lowering it), listed weekly (`exception_tables.TABLES`):
`quality-exceptions.tsv` (complexity, length, clones and cycles in Scala, Python, JS/TS, Swift and Kotlin -- Nix, Terraform
and the Twirl markup are never exempt --, Python's annotation debt, a package's Ce and module edges, a Scala data bag), `design-exemptions.tsv`, `scala-mixed-exceptions.tsv`, `concurrency-exceptions.tsv`, `coupling-exemptions.tsv`,
`family-exceptions.tsv`, `sleep-exceptions.tsv`. No trailer (`Complexity:`, `Length:`, `Duplication:`, `Typing:`, `Naming:`,
`Design:`, `Coupling:`) adds or raises a frozen baseline row any more: a trailer goes on the commit adding the table row, and
`Coupling: split of` keeps its split credit. Existing frozen rows stay and only fall. **THE INTRODUCTION**: when a rule first
reads code it did not (a new scope, a new language), today's findings there are frozen once as baseline rows: the push adds a
dated `scope <path prefix>` row (its limit the rows it freezes, `Design:`) to `test/resources/design-introductions.tsv`, and in
that push alone the design baseline takes up to that many new rows under it (`design_check.py`'s `fresh_under`); the row stays,
so no later push re-freezes the scope. A wholly new measure freezes into its own new baseline file. Swift (every file under `ios/`) and Kotlin (every
file under `android/`), production and test trees alike since 2026-12-25 (the owner's 4a: mobile tests are held as the Scala tests are), are held on the one limits table by `scripts/mobile-quality-report` (the library's `ratchets.file_quality` under the pinned lizard, configured by `ratchets.tsv`'s `quality-language` rows;
`test/resources/{swift,kotlin}-quality-baseline.tsv`, kept keys in `quality-exceptions.tsv`), and the DESIGN rules hold
them too (2026-12-16; `vendor/ratchets/python/ratchets/mobile_facts.py`, read from the text: naming, effects outside an `adapter` row --
the platform seams' rows: the disk caches, preferences and cookie stores --, state, import-time IO, `mixed` with `switch` /
`when` dispatch, and fan-out; no data guard, packages or layers): 64 findings frozen by THE INTRODUCTION (40 Swift, 24 Kotlin:
30 effects, 29 mixed functions, 4 fan-outs, 1 import-time IO). Bash is MEASURED, never ratcheted:
`scripts/design-rules/shell_gate.py` (pre-push `shellgate`; design-rules.tsv's `shell-*` limits: 150 code lines, 10
decisions a body, a 50-line function, nesting 4) refuses a new shell tool past a limit or a frozen one growing --
migrate it to Python (`scripts/shell-py-progress/migrate-tools.tsv`, same path, CLI and output, plus a black-box
`<tool>_test.py`); `test/resources/shell-baseline.tsv` only falls (no trailer raises it), its keeps are dated rows of
`test/resources/shell-keeps.tsv`, and `shell_gate.py queue` lists the migration queue.
**Fix ratcheted code in the area you touch** (the owner, 2026-12-07: "make it a general rule - fixing ratcheted code when in
the area"; every ratchet, every language -- coupling, quality, the design rules, effects, `mixed`, thread locals, types,
estimates, shell). A change touching a file or method that has frozen rows fixes them while there: all of them when cheap,
otherwise at least those in the code it changed, the fall recorded in the same push (the ratchet's `--update`). Leaving one
takes a reason in the lane's report. A new row is never the shortcut when the fix is in reach; a trailer is for a real
exception. The pre-push `frozenrows` check WARNS (never refuses; `scripts/ci/frozen_rows_warn.py`) with the frozen rows, per
ratchet, of the files the push touches that did not fall.
**The last gaps, closed** (the owner, 2026-11-28; every one decided, none left unratcheted): (1) **a workflow's or composite
action's `run:` block is shell** -- `ratchets.workflow_runs` (the vendored shared library) reads each step's `run:` (keyed
`<file>#<job>/<step>`) into the shell gate, held to the shell limits and to `run-lines` 15 (design-rules.tsv); a block past
one moves to a script (Python), 16 were frozen 2026-11-28 and `shell-baseline.tsv` holds none since 2026-12-10 (35d3d3095d), a row only falling. (2) **A Twirl template's
inline `<script>` is production JS** -- `scripts/lib/web_templates/twirl_scripts.py` extracts each as a virtual
`<template>.scriptN.js` (Twirl neutralised) and `jsquality` measures them beside `web/src/main/assets/js` (area `twirl-inline`
of `ratchet-areas.tsv`; 27 rows frozen 2026-11-28, none in `js-quality-baseline.tsv` since 2026-11-29 (17bcd97036), the cognitive, cyclomatic, length and clone kinds held
as the JS/TS ratchet's); and the design rules read the same virtual files (`extractors.js_modules`, 2026-12-16: naming,
effects, state, import-time IO, `mixed`, fan-out and layers, the `views` directories a layer row each; 63 findings in 11 of the 51 scripts frozen (36 mixed functions, 16 effects, 6 state, 5 import-time IO)
in `design-baseline.tsv` by THE INTRODUCTION below, only falling).
(3) **Gradle `.kts`** is held in the Kotlin ratchet (`mobilequality`; `android/**/*.kts` rows in `kotlin-quality-baseline.tsv`).
(4) **Nix, Terraform and the Twirl templates' markup are declarative** -- no function to be complex, so they are held to what a
declarative file can grow past, a file of at most 500 lines and no clone group of 50+ tokens, never exempt:
`scripts/config-quality-report` (the library's `ratchets.file_quality`, pure python3, pre-push `configquality`; no trailer or exception row admits a rise;
`test/resources/{nix,terraform,twirl}-quality-baseline.tsv`: frozen 2026-11-28: Nix 8 files and 2 clone sets, Terraform none, Twirl 5 files and 14 clone sets; the baselines now hold Nix none (6c338ece74), Terraform none, Twirl 1 file and 11 clone sets -- read the files, not this figure). `scripts/ratchet-diff` (through the ratchet registry, `scripts/ci/ratchet_specs.py`: a ratchet is registered there once) and the Grafana code-quality series read all of them.
**The naming lint** (`scripts/design-rules/naming_lint.py`, the same step and `pyquality` / `jsquality` for their languages; the owner's "names must match behaviour", 2026-11-19):
two top-level types of one package named with the same words in another order (`PruneSweep` / `SweepPrune`) refuse the
push -- rename one after what makes it distinct (a pair mid-rename sits in its `ALLOWED_PERMUTATIONS` with an owner); a
NEW type named for an action (`...Apart`, `...Stages`, `...Read(s)`, `...Reading(s)`, `...Builds`, `...Rereads`,
`...Drafts`, `...Traces`, `...Denials`, `...Plans`) with at most one public def is warned about: fold it into the class
whose data it reads, or name the one thing it is.

**The source rules in JS/TS, Swift and Kotlin** (2027-01-01, the shared library's v0.69.0; its README, "The JS/TS, Swift and
Kotlin source rules"): `swallowed-error`, `partial-call`, `string-id`, `boolean-parameter`, `default-boolean`, `magic-duration`,
`suppress-warnings`, `hand-json` (JS/TS, Kotlin) and `loop-query` (JS/TS), limit 0 each, and `parameters` at 6, as rows of each
language's quality baseline (the Twirl templates' inline scripts among the JS). Swift and Kotlin hold production sources, except
`suppress-warnings` (tests too). What they found was frozen once by the bump's `--update` (THE INTRODUCTION: 41 JS/TS, 81 Kotlin
and 62 Swift keys); a row only falls and no trailer admits a rise. One kept on purpose is a dated row of `quality-exceptions.tsv`
under `Design:` (`parameters`: `Complexity:`).

## Injected effects

**Injected effects** (the owner, 2026-11-27; every language): the clock, processes, the environment, FILES, STORAGE
(a database, a key-value or state file) and the NETWORK reach a function through its parameters, never directly; only a
module with an `adapter` row of `test/resources/design-rules.tsv` touches one (the design lint's `effect` rows,
`scripts/design-rules/`: the clock, a process and the environment one `effect <file>` row, files, storage and the
network an `effect <file>:<kind>` row each counting its direct uses, frozen 2026-11-27 and only falling; a new direct use
outside an adapter takes a dated `design-exemptions.tsv` row (its commit carrying `Design: <why>`; no trailer adds a baseline row), and every `Design:` trailer is listed weekly with its reason and the rows it
added, in the same weekly list as the exemptions: `coupling-exemptions.yml`, `scripts/design-rules/weekly_exceptions.py`). The Python seams
are `scripts/lib`'s `tool_files` (`Files`), `tool_state` (JSON/TSV state, `KeyValue` over SQLite), `tool_http`
(`Http`; GitHub stays `tool_github`'s `gh`) and `tool_locks` (named cross-process locks), each one real
and one in-memory implementation sharing the rules, held by one contract suite run against both. Migrate a function
when you touch it ("Fix ratcheted code in the area you touch"), and move its unit tests to the in-memory implementations; keep real-filesystem INTEGRATION tests
where the filesystem IS the behaviour (atomic writes and temporary-file races, lock files, SQLite locking, the CLI
black-box harness).

## Side effects live at the leaves: compute, then commit

**Side effects live at the leaves: compute, then commit** (the owner, 2026-11-27: "move side effects to leaves, with
fake implementations for testing"; the rule APPROVED 2026-11-30; every language; the shape and three worked examples:
`docs/design/compute-then-commit.md`):
1. **Effects only in adapter classes.** IO -- storage and network (Mongo, HTTP, files), the clock, randomness,
   processes, logging and metrics, mutable shared state -- lives only in LEAF classes behind a trait / Protocol: a
   repository, client, clock, sink, store or process runner. A class either performs effects or decides, never both.
2. **Business logic is pure**: functions over values already read (no IO, no injected-clock call inside) returning a
   VALUE that describes what should happen (an outcome, a plan, the changes), not the doing of it.
3. **Orchestrators run read everything -> decide (pure) -> write or mutate**, thin, no business branches, only dispatch
   on the decision; a multi-round process (paging, streaming, chunking) does that per round. Never interleave effects
   inside a decision.
4. **Conditional writes are part of the decision's output**: a compare-and-set, an update-if-present or an expected
   version is data the pure function returns, executed atomically by the adapter; the orchestrator dispatches on its
   answer. No re-read in the middle of deciding.
5. **Tests follow the split**: pure decisions plain unit tests, no fakes; orchestrators the shared in-memory fakes
   (`writing-fakes`); adapters contract and `it` tests against the real thing. Each adapter has a fake or in-memory
   implementation that SHARES its logic, one contract suite holding both: `tool_git`'s `GitRepo`
   (`SubprocessGitRepo` against temp repositories, `InMemoryGitRepo` a commit graph), `tool_github`'s `GitHub` over the
   `gh` binary or `InMemoryGh`, `tool_files`, `tool_state`, `tool_http`. Real resources (temporary git repositories,
   real files, real SQLite) are for integration and e2e tests only -- and stay where the filesystem IS the behaviour
   (atomic writes, lock files, SQLite locking, the CLI black-box harness).
6. **Measured and ratcheted in every language**: a method or function outside an adapter that performs an effect
   (directly, or by calling an effect collaborator) AND has cyclomatic complexity >= 3 (`mixed-cyclomatic`; a partial-function literal of ONE unguarded case with an irrefutable pattern, `{ case (a, b) => ... }`, destructures and adds no decision, 2026-12-09; for Scala's `mixed` a `for ... yield` sequencing an effect -- its first generator no collection the text proves, `ratchets.quality.MixedDecisions` -- adds none and a two-arm `match` adds 1, as an if/else, while a `for ... do`, a `for` over a collection and a guard in any `for` still count, the owner 2026-12-17, "2B"; the complexity measures count both as before) is a
   `mixed` row, frozen and only falling. **A branch that only DISPATCHES on a pure decision's result does not count**
   (the owner, 2026-12-04): a `match` / `if` / `switch` whose scrutinee is a call into a non-adapter (or a val bound to
   one, or a parameter taken apart by our own types, or a constructor val typed by its source's own data enum, 2026-12-20) and whose every arm is straight -- values and calls over values, at
   most one effect, no guard, no lambda, no computation. Inline deciding, guards, fat arms, a decision on an effect's
   result and IO between two decisions still count (`docs/design/compute-then-commit.md`, "The measure": an example and a
   counterexample). One rule in every language (Scala's 2026-12-01 "whole thin dispatch" exemption, which hid arms with several effects, IO lambdas and effect-result scrutinees like `Try { }`, was retired 2026-12-04). The row's number is the decisions that count; a NEW one fails the push whatever the commit says: fixed, or a dated exception row (`design-exemptions.tsv`, Scala's `scala-mixed-exceptions.tsv`) under `Design: <why>`. Python and
   JS/TS: `vendor/ratchets/python/ratchets/design_lint.py`, `mixed <file>:<function>` rows of `design-baseline.tsv` (an effect is
   an injected one used directly, a call into an `adapter` row's module, or -- since 2026-12-11, as Scala follows calls --
   a call to a same-file function reaching either, transitively: IO tucked into a same-file helper still counts; since
   2026-12-19 also a call into another measured file's function reaching one -- a classic script's global, an import
   naming it -- and, in Swift and Kotlin, a call through a value declared as a type reaching one: an injected store,
   client or transport, or the protocol it implements). SCALA (2026-11-30): `sbt effectSites`
   (the library's `ratchets.bytecode.EffectSites`, rules in `quality/baselines/effect-rules.tsv`) reads from the class files every call that reaches IO -- directly (the coupling
   report's effect calls, an injected `java.time.Clock`, a driver call that runs a request) or through any production
   method that does, virtual dispatch included -- outside an ADAPTER (a type implementing a production trait and doing
   IO itself, a `clients` type, or an `adapter<TAB>scala<TAB><path>` row of `design-rules.tsv`) and a composition root;
   `ratchets.quality.MixedMethods` joins those sites with each method's cyclomatic number: `mixed <path>:<Owner.method>` rows of
   `test/resources/scala-mixed-baseline.tsv` (`scripts/quality-report --update`; `--out DIR`'s `explain.tsv`, each mixed
   row with the path by which it reaches IO, is the work list). **No method stays frozen** (the owner, 2026-12-09): a mixed method is fixed, or kept as a REVIEWED
   EXCEPTION, a dated row of `test/resources/scala-mixed-exceptions.tsv` (`mixed <path>:<Owner.method> <added>
   <role>: <specific why> <limit>`, linted like the other exception tables, its limit the value it measured: a rise refused, a
   fall lowering it; a row added or loosened needs `Design: <why>`; listed weekly and every standing row monthly), and the
   baseline holds no `mixed` or `clock-reads` row (`scripts/design-rules/mixed_exceptions.py`; the quality ratchet leaves an
   excepted key to the table). A site whose path only runs into a task it arms is no effect of the arming method (the task
   is charged at its body). Logging and metrics never make a method mixed. Neither does handing a task to an executor (`execute`, `submit`, `schedule*`, `supplyAsync`, `Future { }`; a `SerialRunner` or `ExpiringSnapshot` holds no IO call): the task's body is the effect, charged once, at its lambda in the method defining it.
Allowed: logging and metrics in the orchestrator after the decision; a composition root (`AppLoader`, `modules.*`, a
tool's `main`, a page's `init`); streaming too large to hold, each chunk its own read -> decide -> write. A function
mixing decisions with IO that you change is split, decision up and IO down ("Fix ratcheted code in the area you touch"):
```scala
object RatingRefresh { def decide(movie: Movie, fetched: Option[Rating], now: Instant): Outcome = ... } // pure
class RatingRefresher(movies: MovieRepository, imdb: ImdbRatingsSource, clock: Clock) {
  def refresh(id: MovieId): Unit = for movie <- movies.find(id); imdbId <- movie.imdbId do          // read
    val outcome = RatingRefresh.decide(movie, imdb.rating(imdbId), clock.instant())                 // decide
    RatingRefresh.applied(movie, outcome).foreach(movies.updateIfPresent)                           // write
}
```
**Read once** (the owner, 2026-11-30): a value from the world -- the clock, today's date or year, configuration, the
environment, a store's state -- is read ONCE per unit of work (a request, a resolve, a tick, a task, a command run), at
its start, and passed down as a value; never re-read mid-execution, above all where it can change meanwhile (midnight
or New Year passing, a config reload, a concurrent write): two reads give one unit of work two answers. Not frozen at
boot: the next unit reads afresh. Example: `val now = clock.instant(); Sweep.plan(rows, now)`, never a
`clock.instant()` inside `plan` and another in its caller (`docs/design/compute-then-commit.md`, "Read once"). The Scala `clock-reads` measure takes the call chain as the unit: a method's reads are its own plus those of everything it calls (virtual dispatch, by-name bodies), a read reached twice, by two call lines or through a frame with no read of its own, or in a cycle counted once; a task handed to a scheduler or executor (a `Runnable` or `Callable` lambda, a `run` or `call`, and since 2026-12-09 the function value handed to `PeriodicLoop.repeating` / `rereading`, and since 2026-12-20 a callback handed to the change feed's watches, the named `MixedEffects.TaskArmers`) is a unit of work of its own, never part of the chain that arms it: its reads are charged at its lambda (`<method>#task`); a chain of 2+ reads is one row at its root, the topmost method with no caller of 2+. A change that touches a call chain reading the clock (or another world value) more than once fixes the WHOLE chain: read once at the chain's root and pass the value down every frame to each former read -- moving a read within the chain is no fix, the chain's row must fall. **Not only the clock** (the owner, 2026-12-02: "anything stateful fetched twice in a call chain without a good reason is a smell"): the same stateful source -- a repository or store read, configuration, the environment, a network fetch -- fetched twice in one unit of work's call chain is the same smell; the Scala `repeat-reads` measure takes the chain a `find`/`get`/`read`/`load`/`fetch`/`list`/`count` entry point of an adapter reached on two source lines (a loop's one line is one read) as a row at its root, unless the two calls' receivers or arguments are resolved from the bytecode (a local by name inside one source method, a field, a constant) and differ -- an unresolved operand stays a repeat, frozen like `clock-reads`. A good reason is explicit in code -- a read-your-write check after our own write, a compare-and-set retry's refetch, a paging or streaming round, monotonic stopwatch timing -- and the line says `// reread: <why>`; a frozen row otherwise needs `Design: <the reason>`. A `clock-reads` call chain is fixed or
kept as a reviewed exception, a `clock-reads` row of `test/resources/scala-mixed-exceptions.tsv` (the same table and terms as
the mixed methods' above): the baseline freezes none (the owner, 2026-12-09). A `repeat-reads` chain takes the same kind of row (2026-12-09).

## No IO at construction

**No IO at construction** (the owner, 2026-12-09: "add ratchets and start fixing the code"; "keep going until all is fixed
or exempted"; every JVM language, the Scala twin of the Python design lint's `import-io`): building an object -- a class's
constructor, an object's body (its static initialiser, run at first touch), a trait's body -- reaches no IO: the clock, files,
the network, a database, the environment, a process, a thread pool, a warning or error logged. A body that does hides a
stateful singleton and a boot-order surprise. Move it to an explicit `start()` or a factory the composition root calls, read
the value once at the root and pass it in, or make it a `lazy val` where reading it later is the honest meaning (a lazy val
the body forces counts). Exempt: the composition roots (`AppLoader`, `modules.*`, a tool's `main`) and the ADAPTERS of
"Side effects live at the leaves" -- a leaf may build its own resource (a Mongo index, a pool), and building one is no IO of
its builder's. Measured from the class files (`sbt effectSites <sites> <construction>`, the library's `EffectSites`
construction sites, held by the library's own fixtures): `construction-io <path>:<Type>` rows (`Foo$` an
object) of `test/resources/scala-construction-baseline.tsv`, the type's sites, frozen 2026-12-09 and only falling; no trailer
admits a new one, a type kept on purpose is a dated `construction-io` row of `scala-mixed-exceptions.tsv` (`Design: <why>`)
(`scripts/ratchet-explain construction-io <Type>` lists its sites). A lambda the body keeps (a field, a production
constructor's or method's argument, a registered callback) is not run there: an undercount, never a false row.
```scala
final class Stamps(clock: Clock) { private val last = AtomicReference(clock.instant()) }   // bad: the clock read at birth
final class Stamps(born: Instant) { private val last = AtomicReference(born) }              // good: the root reads it once
```

## No `synchronized`, and few locks

**No `synchronized`, and few locks** (the owner, 2026-12-01: "never use synchronized, at best use ReentrantLock, ideally
java.concurrent structures"; "a lot of straight synchronized / reentrant lock can be replaced with atomic contract on
Atomic*, ConcurrentHashMap or other atomic structures like Queues, minimize direct usage of ReentrantLocks as well"; every
JVM language, `scripts/nosync-report`, pre-push `nosync`). Prefer an ATOMIC CONTRACT, a `java.util.concurrent` structure
picked for the invariant: **atomic values** (`Atomic*` incl. the arrays; `LongAdder` / `LongAccumulator` for hot counters;
`updateAndGet` / `compareAndSet` over an immutable value); **maps and sets** (`ConcurrentHashMap` `compute` / `merge`,
`ConcurrentSkipListMap` / `Set`, `CopyOnWriteArrayList` / `Set` for rarely-written listener lists); **queues**
(`ConcurrentLinkedQueue` / `Deque`, `LinkedBlockingQueue` / `ArrayBlockingQueue`, `SynchronousQueue`,
`PriorityBlockingQueue`, `DelayQueue`, `LinkedTransferQueue`); **coordination** (`Semaphore`, `CountDownLatch`,
`CyclicBarrier` / `Phaser`, `Exchanger`, `CompletableFuture`); **execution** (`ExecutorService` /
`ScheduledExecutorService`, not hand-managed threads). Single-writer state goes through a queue one writer drains;
notifications and hand-offs through concurrent queues, never `wait` / `notify`. A `ReentrantLock` (or `ReadWriteLock`,
`StampedLock`, a lock helper) when none of those makes sense for the invariant, with a one-line why in the code -- never a
mechanical `synchronized` -> `ReentrantLock` swap. Never hold any lock across IO: compute under it, write outside. JDK 27
(JEP 491) no longer pins on `synchronized`, so pinning is no reason either way; the rule is about shape. The ratchet
counts per file, comments and strings ignored, kinds in `test/resources/synchronized-baseline.tsv`, all only falling
(a fall is recorded in its push: `scripts/nosync-report --update`): `sync-use` (`synchronized`, `@Synchronized`, `wait` /
`notify`), a rise refused whatever the commit says, no trailer; and, each refused too (2026-12-16) -- one kept on purpose is a
dated row of `test/resources/concurrency-exceptions.tsv` under `Design: <why>` (for a lock, why an atomic structure doesn't
fit) -- `lock-use` (locks constructed), `volatile-use`, `thread-new` (`new Thread(`) and `thread-local` (`ThreadLocal`, `DynamicVariable`; Python's `threading.local` and
`ContextVar` are `design-baseline.tsv` rows). **No thread locals** (the owner, 2026-12-06): a hidden per-thread argument
is passed down as a value (a parameter, or a field of the request or round value).
**THE ONE SLEEP RULE** (2026-12-02; the same `nosync` check): every JVM source that sleeps -- `Thread.sleep` called or
passed, `TimeUnit.X.sleep(…)`, in ANY tree, tests and programs too -- has a row in `test/resources/sleep-exceptions.tsv`
(`sleep-use`, its `added` date, a SPECIFIC `<role>: <why>` linted as the exemptions are, its uses as its limit). Production
takes the root's `sleep` (`tools.Sleep`, the one adapter) or waits on an event (a scheduler's tick, a latch, a queue); a
pacer facing a queue task turns a long wait back (`tools.HostWait`) so the task defers. A new sleep with no row or past
its row fails the push; a row added or loosened needs `Design: <why>`; a fall lowers its row.
**Unused code fails the build, and a silenced warning says why** (the owner, 2026-12-09: "add ratchets and start fixing the code"):
`-Wunused:all` with `-Werror` (`build.sbt`) already refuses any unused import, local, private, parameter or implicit, 0 today; the
one way around it is an `@unused` or `@nowarn`, so every one in production Scala (`*/src/main/scala`) carries a why of 3+ words as a
comment on its line or the line above, or the `nosync` check refuses it (`unexplained-suppression`, limit 0, no row, no trailer):
`def stopWithin(@unused budget: FiniteDuration): Unit = stop() // default ignores the budget: only overriders bound a drain`.
Twirl views and `-Wconf` rules in `build.sbt` are not measured.
**Avoid**, beside it: `@volatile` as hand-rolled coordination (use `Atomic*`); hand-rolled `Thread.sleep` loops and
`new Thread` (a `ScheduledExecutorService`, a `DelayQueue`, a blocking poll with a timeout); a shared mutable `var` or
mutable collection reachable from two threads; check-then-act on a concurrent map (`putIfAbsent` / `compute` / `merge`);
side effects inside an update function (`compute` / `merge` / `computeIfAbsent` / `updateAndGet` may re-run or hold a bin
lock: compute the value, do the effect after); an executor or scheduler with no shutdown path (and a `shutdown` without
`awaitTermination`); a scheduled task that swallows errors or dies on one (catch, log and count inside the task). A "race"
claim names both call paths.
```scala
val state = AtomicReference(Snapshot.empty)
def record(event: Event): Unit = state.updateAndGet(Snapshot.withEvent(_, event))   // pure swap, retried on contention
```

## Share business logic between real and fake implementations

**Share business logic between real and fake implementations.** They differ only at the infrastructure boundary
(storage, HTTP backend, clock), never in the rules; a fake that re-implements logic lets tests pass while real code
is broken. Read the `writing-fakes` skill (global, the principles) and `writing-fakes-movies` (movies' fakes) before writing any `Fake*` / `Stub*` / `InMemory*`.

## A family of implementations is reviewed as one

**A family of implementations is reviewed as one** (the owner, 2026-12-14: "whenever a class is complex enough, its
implementations are messy and smelly and numerous etc (come up with the right rule)"; every language). A FAMILY is an open
trait or abstract class (not sealed, declaring an abstract member) with every class, object, anonymous instance and spec-local
stub reaching it, production and test (`*/src/{main,test,it,page}`, testkit, itkit). A sub-abstraction folds into the topmost
one. One member set under several roots is one family. A registry is no family: most of its members hold no def (a venue
roster, a source's cases). The smell lives in the family, not the file: HttpFetch's ~160 implementations held five failure
classifiers, six request journals, four gap leaves and four outcome memories while every file passed every per-file measure.
Its measures (`ratchets.quality.Families`), each counting DISTINCT shapes that hold LOGIC (a branch, a loop, a computation):
- its MEMBERS, JUDGED all but the scenario-data stubs (a test member of canned answers, data literals or `???` is no smell);
- CLONES: CPD over its members only, at 30 tokens, a member set once (a shared constructor header is the family's shape, no clone);
- repeated CONCEPTS: a helper of one normalised name with similar bodies in several members, once per name (`isOverload` in five);
- BYPASS: a member wrapping the family's type that extends the bare abstraction while a forwarding base exists;
- OVER-LIMIT methods;
- DRIFT: a clone or concept a test member shares with a production one (a fake re-implementing the real logic).

## A family is judged by its smell DENSITY, not its size

**A family is judged by its smell DENSITY, not its size** (the owner, 2026-12-14: "do you distinguish between healthy family
hierarchies and unhealthy ones? large number of impls doesn't need to mean its bad"): SMELL = 3 x drift + 2 x (clones + concepts)
+ over-limit, and SCORE = round(100 x SMELL / max(judged members, 10) + 20 x bypassing / wrapping members), smell points per 100
judged members -- a family doubled with the same mix keeps its score, a big one repeating one harmless shape stays low
(CinemaScraper's 245 members score 3), a small one with one copied predicate and a fake copying it scores high. Bypass counts as a
SHARE of the wrappers, at most 20, so a family migrating onto a forwarding base it just gained never passes the limit on bypass
alone; its `family-bypass` row holds the count while the migration finishes. A refused row is printed with its component rows,
dominant component and the members to fix first. `scripts/family-report` and `scripts/ratchet-explain
family <root>` name each family's dominant component, why, its top contributing members and its branches (the family under each
base). Fix it as a family: one shared base or decorator per cross-cutting concern (for a registered port, "A port's cross-cutting
concerns are decorators" holds each link), one classifier, fakes sharing the real logic (`writing-fakes`), each repeated concept
folded into one place. Good: `final class Counting(delegate: HttpFetch) extends ForwardingHttpFetch(delegate)` over the one
request journal, and one failure classifier every layer reads. Bad: a spec-local `class Counting(d: HttpFetch) extends HttpFetch`
with its own `isOverload` copied from `RetryingHttpFetch`. Enforced (the owner, 2026-12-15: a rise is a HARD REFUSAL, and
EVERY family is frozen -- a `Design:` trailer had let AnswerSource's clone through, and a clean family could drift up to 20
unseen): every family of `family-min` members (5), or `family-min-cloned` (3) when two share a clone (`design-rules.tsv`), is a
`family <root FQN>` row of `test/resources/scala-family-baseline.tsv` beside its `family-clones` / `-concepts` / `-bypass` /
`-over-limit` / `-drift` rows, each only falling (the fall lock). A row rising, or a NEW family past `family-score` (20), is
refused outright, like the port rule's counts: no trailer and no `--update` admits it. A new family at or below the limit is
recorded, components and all (`scripts/quality-report --update`; unrecorded, the push is refused as a fall is), and a family
gone is recorded gone; a root git renames (`git mv`, to another package or name) carries its rows at or below their values.
The ONLY way in for a family kept on purpose is a dated `family` row of `scala-mixed-exceptions.tsv` with its own `Design:
<why>`, which keeps its components too and shows on the weekly list. `family-score` stays the line of the work list:
`scripts/family-report` ranks the families (a review lane per top family) and the weekly `coupling-exemptions.yml` issue lists
the ones past it (`weekly_exceptions.py --families`). `scripts/ratchet-explain family <root>` lists the members,
clones, concepts, bypasses and drift behind a row. **Python and JS/TS too** (the owner, 2026-12-15: "measure families in Python
and TypeScript/JS too ... with the same density score"): one measure, the library's `ratchets.families` (`family_python_run`, `family_js_run`), over two extractors --
the library's `ratchets.family_python` (`ast`: a `Protocol` or ABC, its members the classes naming it AND, Protocols being structural, every concrete
class defining all its defs in a source that sees it; where a value is passed in its place is not read) and
the library's `family_facts.js` (an `interface` declaring a method, or an abstract class; its members by `implements` /
`extends` and every object literal typed as it: `const x: I = {..}`, `satisfies` / `as I`, a function returning `I`) -- with the
same components, formula and `family-*` limits, the self-tests and `infra/version-dashboard/test` read for drift. EVERY family of
`family-min` members (`family-min-cloned` when two share a clone), past `family-score` or not (the owner, 2026-12-15, "6a"), is a
`family <path>:<Root>` row of `py-quality-baseline.tsv` / `js-quality-baseline.tsv` with its components, held by `pyquality` /
`jsquality` as Scala's are: a rise, or a NEW family past the limit, is REFUSED OUTRIGHT (no trailer, no `--update`), a new family at
or below it, a fall and a family gone are unrecorded until `--update` writes them (the fall lock); one kept on purpose is a dated `family` row
of `test/resources/family-exceptions.tsv` under `Design:`. `scripts/family-report --language py|js` ranks them;
`scripts/ratchet-explain family <path>:<Root>` explains one.
