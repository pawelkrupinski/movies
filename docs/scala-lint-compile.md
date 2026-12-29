# The Scala quality compile and the dependency checks

## The `lint` configuration (project/LintCompile.scala)

Every module's MAIN sources (all but `quality`, the vendored ratchets library) compiled once more, in a configuration of
their own (`lint`: classes in `<module>/target/scala-<version>/lint-classes`, its own Zinc state, both incremental),
with every finding a WARNING -- the wiring the shared ratchets library's Scala warnings gate reads (its README, "Scala
warnings", from v0.45.0):

- WartRemover (sbt-wartremover 3.6.3), as `only-warn-traverser`s: OptionPartial, IterableOps, TryPartial, Var,
  Return, Throw, IsInstanceOf, StringPlusAny, Any, ToString, PlatformDefault, Equals. Left out as duplicates of another
  check: NonUnitStatements (-Wnonunit-statement), Null and AsInstanceOf (the `partial-call` rule) and, since the
  library's v0.50.0, DefaultArguments (the `default-boolean` / `default-collaborator` source rules, which count only a
  Boolean or a collaborator default; the owner's 2026-12-25 decisions 3a and 2a);
- the Scala 3 flags `-Wunused:all`, `-Wvalue-discard`, `-Wnonunit-statement`, `-Wsafe-init` (frozen by `test/resources/scala-warnings-introductions.tsv`, 2026-12-27; `-Winfer-union` reached 0 on main sources the same day and on the test sources 2026-12-28, and moved to the shared `-Werror` options of build.sbt for every compile configuration, held by CompilerFlagsSpec; `-Wunreasonable-catch` was dropped 2026-12-27: 181 of its 182 warnings were Scala 3.10.1 false positives on the last case of enums whose cases take no parameters, and it comes back after a compiler upgrade fixes that) -- with no `-Werror`, no
  `-Wconf` silence of the unused / discarded values (the normal build keeps those two on only for ScanOutcome,
  ReadOutcome and GuardedWrite), and no cap on the warnings reported (`-Xmaxwarns`). The other `-Wconf` rules (Twirl
  views, Play's router, the play-json ArrowAssoc deprecation) still apply.

```
scripts/sbt-warm Lint/compile                # the compile, today
scripts/sbt-warm Lint/ratchetsWarnings       # from the ratchets v0.45.0 bump: target/ratchets/<module>.lint.warnings.tsv
```

The export, `RatchetsExport.warningsIn(Lint)`, comes with the library's v0.45.0; LintCompile's `warningsExport` is the
one place the bump fills in (it is empty before). The bump also freezes the gate's baseline; movies holds none before it.

Nothing else changes: the normal Compile / Test / it / page compiles keep their options (-Werror, the silences) and
never load WartRemover -- the plugin's compiler-plugin entry is taken off every module's `libraryDependencies` and its
jar resolved in a hidden configuration only the `lint` compile names. Test sources are not linted (-Wsafe-init crashes
on them, project/MainSourceInitChecks.scala).

Cost on a warm sbt-warm server (2026-12-25, 2143 main sources): 24 s cold (no lint classes), 9 s when nothing changed.
First count (by a throwaway per-file tally of Zinc's recorded warnings): 5104 warnings in 1230 files -- wart Equals 2377,
DefaultArguments 889, Var 434, Throw 378, Any 278, ToString 105, Null 80, IterableOps 68, Return 50, AsInstanceOf 15,
OptionPartial 6, StringPlusAny 5, IsInstanceOf 1, NonUnitStatements 0; -Wnonunit-statement 242, -Wvalue-discard 176;
-Wunused and -Wsafe-init 0 (the normal build already refuses both).

## `-source:future` (project/LintCompile.scala `SourceFuture`, build.sbt's shared `ThisBuild / scalacOptions`)

The owner's stricter-scalac plan, step 3: every compile of every module (main, test, it, page, fixtures; the lint compile reads
the Compile options, so it follows) runs under `-source:future`, from the one entry in the shared options. Only the vendored
library sources, held byte-equal to the library and written in the old syntax, take it off: `ratchetsTestSupport` and `quality`
(`CompilerFlagsSpec` holds both). Twirl's `(implicit ...)` parameter lists become `(using ...)`, so a spec that passes them by hand writes `(using city, messages)`.

**Test sources** (step 3b, converted module by module, then moved into the shared options): a `return` in a spec is `scala.util.boundary`. Conversions beyond the rewrite: an `implicit class` is an `extension`, a class a test double's users extend is `open` (the http fixtures' fakes), a `case x: T` over an `Any` is `x.asMatchable`, a `matchPattern` over a non-Matchable is a plain `match`. A meta-build source a spec compiles in (`project/*.scala`, Scala 2.12 syntax for sbt) is copied as a managed source in the new syntax (`buildSourcesForTests`), never an unmanaged one: the rewrite would turn the file sbt loads into syntax sbt cannot read.

How a source tree is converted (before it joins): `set <module> / Test / scalacOptions ++= Seq("-source:future-migration", "-rewrite")` and `... -= "-Werror"` (the rewrite warns), then
`<module>/Test/compile` rewrites the syntax in place (`if (c)` -> `if c then`, ...), then the flag goes on and what remains is
fixed by hand: a `case x: T` over an `Any` selector (E165) is `x.asMatchable` (`import scala.compiletime.asMatchable`);
a class extended from another file on purpose is `open` (the adhocExtensions feature warning); `implicit object` is a
`given` (`given [A] => (a: T[A]) => T[Option[A]]` for one with a using clause; a ScalaTest `implicit override val` becomes
an `override val` beside a `given` alias). Keep `vendor/` out of a rewrite (`git checkout vendor`). Measured 2026-12-28 (files / lines the rewrite changed, then
what it left): geodata 1/1 clean; base 13/50 clean; http 28/71 clean; common 179/581, 7 E165 + 2 adhocExtensions + 1 implicit
object; identity 189/879, ~20 E165 + 1 adhocExtensions, and 13 `implicit val` the rewrite leaves (-> `given name: T = ...`; done); testkit 36/110, ~10 adhocExtensions + 3 E165; itkit 12/35, ~10 warnings;
scrapers 258/973, an indentation error (MsiScraper: a nested `for ... yield` takes braces), 4 `implicit val` (CinemaMovieJson), and `open` on HttpStatusException, EgressProviderException, VistaParser, SpektrixClient (extended on purpose); web 120/354, CspFilter and AppLoader errors; worker 268/936.

## `undeclaredCompileDependencies` / `unusedCompileDependencies` (sbt-explicit-dependencies 0.3.1)

```
scripts/sbt-warm undeclaredCompileDependencies unusedCompileDependencies
```

Every library a module's main code names directly is declared by that module (project/Dependencies.scala's "Declared
where used" block, pinned at the version its parent library brings), and none it never names. A library loaded but
never named (Sentry's logback appender, the webp ImageReader, the Play server modules, PMD's Scala module) is kept with
an `unusedCompileDependenciesFilter` exclusion saying why. The plugin reads the Compile configuration only: test scopes
are not checked.

### web and Play's generated routes (2026-12-28)

The routes compiler's and Twirl's generated sources (`Routes.scala`, `ReverseRoutes.scala`, every `*.template.scala`: `if(c) a else b`, `import a._`,
`(implicit ...)` parameter lists, an `implicit lazy val`) are old syntax and regenerate on every build, so `-source:future` refused them. Each
generating task's own output is rewritten after it runs (`project/GeneratedNewSyntax.scala`, held by `GeneratedNewSyntaxSpec`), the one place a generated
file is touched. Chosen over a module of the routes alone, which cannot be one: the router names every controller, so it would need all of `web`
below it. A new construct the generator emits fails the build naming the line; add its rewrite there. Check a conversion from a cold `twirl/` and
`routes/` directory under `web/target/scala-3.10.1/`: an incremental build keeps the generated files of the last run. A template's own `@import x._` is
written `@import x.*` (Twirl copies it as it is).

Hand-written web code: CspFilter takes plain parameters plus a private `given ExecutionContext` (a constructor `using` list cannot follow
`@Inject()`); `withCity(...) { implicit c => ...` is `{ c => given City = c ...`; every `implicit val` is a `given`; Play's `Html` and
`DefaultHttpErrorHandler`, which we cannot mark `open`, take `import scala.language.adhocExtensions`.

worker: `[A: Reads: ClassTag]` is `[A: {Reads, ClassTag}]`, `given [W: Reads]: Reads[X]` is `given [W: Reads] => Reads[X]`, 6 Any matches take
asMatchable, ClaimedPeriodicTask and ClaimedEnqueueReaper are `open`.
