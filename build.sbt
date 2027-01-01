// ── Multi-module layout ─────────────────────────────────────────────────────
//
//   geodata — the GENERATED roster and geography tables: tab-separated resources under
//             src/main/resources/generated/, written by the data/ generators (generate_*.py) and read through
//             `models.GeneratedTable` by small hand-written adapters (`*RosterData`, `CitySlugIndexData`,
//             `VenueTowns`), only ever via common's typed rosters. dependsOn nothing.
//   base    — the dependency-free helpers (package `tools`): the text folds (TextNormalization, Slugify,
//             EditDistance, LatinScript, PersonName, ...), Stopwatch, BoundedCache, Digest. Read by
//             the resolver and by the HTTP family alike. dependsOn nothing.
//   http    — the HTTP-fetch family (`tools.HttpFetch`, its decorators, `RealHttpFetch`, `HostPolicies`, `HttpRead`,
//             the fallback and proxy chains, TLS trust, redirect guard). dependsOn(base). No identity-resolver
//             source is in it (none is in an identity `*-sources.txt`), so an edit here runs no identity test.
//   common  — shared domain + data layer (models, MovieRepository/MovieCache, Mongo,
//             UptimeMonitor, the HTTP fetchers that read the configuration or Mongo): what more than one module
//             builds on. Code only one app uses lives in that app. Plain Scala lib. dependsOn(geodata, base, http).
//   testkit — shared test fakes/helpers (not deployed). dependsOn(common).
//   repochecks — the repository-text checks (package `deploy`: workflows, scripts, nix and monitoring config read as
//             text; not deployed). dependsOn(testkit). Its `fixtures` config holds their helpers (RepoFile, WorkflowText),
//             which the worker's few deploy specs that also read a worker class reuse via "test->fixtures".
//   scrapers — the cinema scrapers (`services.cinemas`): every venue client, its catalogues and the
//             scrape contract the worker drives them by. dependsOn(common, identity). A library, not
//             an app: the worker depends on it and ships its classes. Its `fixtures` config
//             (src/fixtures/scala) holds the doubles and recording tools the worker's specs reuse;
//             the worker depends on it via "test->fixtures", never on the scraper specs.
//   web     — content-serving Play app (controllers, Twirl views). The k3s web tier.
//   worker  — scrape + enrich background app (plain `def main`). The per-country k3s worker pods.
//             worker's `fixtures` sbt config (src/fixtures/scala) holds the fixture
//             pipeline harness (TestWiring/FixtureTestWiring/ReadModelSnapshot).
//             e2e and web/PageTest depend on it via "test->fixtures" / "page->fixtures"
//             so they compile only those 5 sources, not worker's full ~320-spec test tree.
//   e2e     — cross-app end-to-end specs (not deployed). dependsOn(web, worker).
//   quality — the shared ratchets library's measures (not deployed; dependsOn nothing): it reads the production sources
//             as text -- scalameta for method complexity and length, PMD CPD for duplication -- and writes the rows
//             scripts/ci/quality_ratchet.py holds to their baselines (scripts/quality-report); coupling.sbt runs its bytecode
//             measures over the build's export.
//
// `root` is a pure aggregator — no sources of its own. web and worker each
// depend on common, and their Compile classpaths never see each other: the two
// deployed apps share the Mongo database, not in-process state. The one cross
// edge is test-only — web's PageTest config depends on worker's `fixtures`
// config ("page->fixtures", below) for the fixture pipeline harness. testkit
// and e2e are libraries — only web and worker are ever staged/deployed, so the
// build still ships exactly two apps.

// Every third-party artifact + its version lives in project/Dependencies.scala;
// the modules below reference those vals so no version string is repeated here.
import Dependencies._
import ImageInputs.{imageInputs, imageRepoFiles}

ThisBuild / organization := "com.example"
ThisBuild / version      := "1.0-SNAPSHOT"
// Each deployable's image inputs, which its publish gate in main.yml must cover (project/ImageInputs.scala)
ImageInputs.buildSettings
ThisBuild / scalaVersion := "3.10.1"

// Compiler options shared by every module. Play's sbt plugin adds -unchecked on top
// of these for the web project (and -deprecation a second time, harmlessly).
ThisBuild / scalacOptions ++= Seq(
  "-feature",
  // Scala 3's `-source:future` on every compile of every module (main, test, it, page, fixtures; the owner's stricter-scalac plan,
  // step 3): the syntax and checks the language is moving to (`if cond then`, `?` wildcard types, `Matchable` pattern selectors,
  // `open` classes for cross-file extension, `given`s and `extension`s). Left off only where a source is held byte-equal to its
  // library (`ratchetsTestSupport`, `quality`). The routes and Twirl output and the meta-build sources copied into test trees
  // are rewritten to match: project/GeneratedNewSyntax.scala.
  LintCompile.SourceFuture,
  // Every module, not only web (Play's default). Without it a deprecated API use outside
  // web still failed -Werror, but only as "there was 1 deprecation warning; re-run with
  // -deprecation for details" -- no file, no line. With it the error names the call site.
  "-deprecation",
  // Unused imports, locals, privates, parameters, implicits and pattern variables: dead code fails the build. An
  // intentionally unread parameter (a trait default meant to be overridden, a hook) is `@unused`.
  "-Wunused:all",
  // `-Wsafe-init` (initialization order) is added for main sources only: project/MainSourceInitChecks.scala.
  // A type parameter shadowing an outer one, and a constructor parameter shadowing a field the class inherits (a
  // subclass passing `cache` to its parent's `cache` and then reading its own copy): rename the parameter.
  "-Wshadow:all",
  // A union inferred for a type argument (`getOrElse("—")` over an `Option[Int]`, `shouldBe Some(1)` of an `Option[Long]`): ascribe the type.
  "-Winfer-union",
  // Warnings are errors: a warning must be fixed (or explicitly silenced via a
  // `-Wconf` rule below), never merged. Keeps the build warning-clean over time.
  "-Werror",
  // Scala 3.9.0 capped `-java-output-version` at 21 (higher values were rejected); kept at 21 since.
  // JRE 27 loads Java 21 class files unchanged: build on JDK 27, emit 21, run 27.
  "-java-output-version", "21",
  // Twirl-generated warnings come out without a parseable category — filter by
  // path. `app/views/` only holds Twirl templates. (No-op outside web.)
  "-Wconf:src=.*views/.*:silent",
  // Play's generated router binds every route's parameters in patterns it never reads; its warnings point at the
  // `routes` file but come from the generated `routes/main/router` sources. (No-op outside web.)
  "-Wconf:src=.*/routes/main/.*:silent",
  // An outcome that says a read failed, saw only part of a collection, or lost its write to
  // another writer must not be dropped unread: an unused value of one of these types is an error. The warning is on
  // for every type and silenced for all others — dropping an `Int` or a `Future` is
  // not what this guards. See `tools.ScanOutcome`, `tools.ReadOutcome` and `tools.GuardedWrite`.
  // `-Wvalue-discard` is the same rule where the value lands in a Unit-typed position instead of
  // a statement — a `def f(): Unit = repo.scan(...)`, a lambda handed to `foreach` or `boot.step`.
  "-Wnonunit-statement",
  "-Wvalue-discard",
  // A pattern no value of the scrutinee's type can match (a case for a class the sealed parent never extends) is dead
  // code the compiler can prove; clean on every module's main and test sources when measured (2026-12-26).
  "-Wimplausible-patterns",
  // A recursive call that leaves a parameter to its default (`go(n - 1)` where `go(n, acc = 0)` meant to carry `acc`)
  // silently restarts the accumulator; clean on every module's main and test sources when measured (2026-12-26).
  "-Wrecurse-with-default",
  "-Wconf:msg=(?s)^(?!.*\\b(ScanOutcome|ReadOutcome|GuardedWrite)\\b).*(unused value|[dD]iscarded non-Unit value).*:silent",
  // Scala 3.10.0 deprecates `Predef.ArrowAssoc` (a source `a -> b` now resolves to an extension method, unflagged), but
  // a library macro compiled before 3.10 still splices the old conversion into our code: play-json 3.0.6's
  // `Json.format` (JsMacroImpl.scala:713, `nme -> writes`), reported at the `Json.format[...]` call site. No source of
  // ours names `ArrowAssoc`; drop this rule once play-json ships a build compiled with 3.10.
  "-Wconf:cat=deprecation&msg=ArrowAssoc:silent"
  // Scala 3.10.1's E235 ("Catching Throwable can lead to unexpected behavior") is an error like any warning: a handler
  // catches `NonFatal(e)` or the exception it means. The two shapes that mean to catch fatal errors too -- clean-up
  // before a rethrow, a failure handed to another thread -- are `tools.AnyThrowable`'s, its two `@nowarn`s the only ones.
)
ThisBuild / javacOptions ++= Seq("--release", "21")

// Nobody reads this build's Scaladoc — there is no published API and no docs
// site — but `stage` built it anyway: Play's dist ships `share/doc/api`, and
// native-packager pulls the same for worker, so a deploy generated docs for
// FOUR modules (web, common, testkit, worker) including a test-support one.
// That put dotty's scaladoc on the deploy critical path, and it fell off it:
// CI's JDK-25 runner NPE'd inside `SignatureBuilder` rendering common's search
// index, on a commit whose only diff was a workflow file. An unread artefact
// must not be able to fail a deploy, so don't build it — emptying `doc`'s
// sources is enough to drop `share/doc` from both dists. To generate docs on
// demand, hand the sources back for one run:
//
//   sbt 'set common/Compile/doc/sources := (common/Compile/sources).value' common/doc
//
// A CI step in ci.yml re-checks that neither staged dist carries a `doc` tree.
lazy val noApiDocs = Seq(
  Compile / doc / sources := Nil,
)

// The heap-dump budget script, shipped in BOTH deployable dists as `bin/heap-dumps.sh`. The
// Dockerfile CMD runs it before the JVM starts (prune this pod's dump directory, then name a
// unique -XX:HeapDumpPath file for this start). It lives under infra/ because the node's
// systemd timer runs the SAME file and the Nix flake root is infra/ -- one copy, two callers.
lazy val heapDumpScriptFile = Def.setting((LocalRootProject / baseDirectory).value / "infra" / "nix" / "files" / "heap-dumps.sh")
lazy val heapDumpScript = Seq(
  imageRepoFiles += heapDumpScriptFile.value,
  Universal / mappings += heapDumpScriptFile.value -> "bin/heap-dumps.sh",
)

// JVM options baked into each dist's conf/application.ini. The start script puts them AFTER the
// overlay's JAVA_OPTS on the java command line, so for a flag both name these win: each tier's
// collector and JIT shape (worker.options, web.options), which the image's AOT cache is trained under.
// LauncherJvmFlagsSpec reads back the flags a JVM runs under them.
def launcherOptionFiles(files: Seq[String]) = Def.setting(files.map((LocalRootProject / baseDirectory).value / "infra" / "jvm" / _))
def launcherOptions(files: String*) = Seq(
  imageRepoFiles ++= launcherOptionFiles(files).value,
  Universal / javaOptions ++= launcherOptionFiles(files).value.flatMap { file =>
    IO.readLines(file)
      .map(_.trim)
      .filterNot(line => line.isEmpty || line.startsWith("#"))
      .map("-J" + _)
  },
)

// Integration tests (it/scala) and page-regression tests (page/scala) run under
// their own sbt configurations so CI can dispatch them as separate jobs. Both
// `extend Test` to reuse helpers from test/scala. Defined here because both the
// worker and web modules attach the `it` config.
lazy val IntegrationTest = config("it") extend Test
lazy val PageTest = config("page") extend Test

// What a module's `it` classpath takes beside its dependencies' and Test's own. A key of its own because stryker4s' mutation run
// adds the integration suites to Test (scripts/code_reports.py integration_widening) and cannot read the whole
// `IntegrationTest / unmanagedClasspath`, which holds Test's: an entry added there alone is missing from that run.
lazy val integrationOnlyClasspath = taskKey[Classpath]("Entries of the it classpath that neither its dependencies nor Test's classpath give")
Global / integrationOnlyClasspath := Nil

// The handful of classes (TestWiring, FixtureTestWiring, ReadModelSnapshot, the
// SameThread* determinism helpers) that e2e and web's PageTest need from worker's
// test tree to boot the fixture pipeline — but NOT worker's other ~320 unit specs.
// `extend Compile` (not Test) so this config sees only worker's main code, never
// worker's own specs; that's also what breaks the cycle e2e/web would otherwise
// hit by depending on worker's full Test config (which depends on this one too).
lazy val Fixtures = config("fixtures") extend Compile

// Every module writes its JUnit XML into ONE root-level dir per layer, so each
// CI job's single action-junit-report step (`target/test-reports/<layer>/**`)
// annotates failures from every module. Without this, per-module
// `<module>/target/test-reports/...` dirs would escape the root-relative glob
// and the check-run would miss most modules.
lazy val unitReportSettings = Seq(
  Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-o", "-u",
    ((LocalRootProject / baseDirectory).value / "target" / "test-reports" / "unit").toString)
)
// ORDER INDEPENDENCE. Unit specs share one JVM per module, so a spec that only passes
// because another ran first — or never ran first — passes forever in discovery order.
// `TEST_ORDER_SEED=<n>` runs every module's unit suites one at a time in an order shuffled
// by that seed (`reverse` for plain reversed order); unset, nothing changes. The nightly
// order-independence workflow sets it; reproduce a failure with the seed it prints:
//     TEST_ORDER_SEED=<n> sbt testUnitNoE2e
lazy val testOrderSettings: Seq[Setting[?]] = sys.env.get("TEST_ORDER_SEED").toSeq.flatMap { seed =>
  Seq(
    Test / parallelExecution := false,
    Test / definedTests := {
      val suites = (Test / definedTests).value.sortBy(_.name)
      val ordered =
        if (seed == "reverse") suites.reverse
        else new scala.util.Random(seed.toLong).shuffle(suites)
      streams.value.log.info(s"TEST_ORDER_SEED=$seed: ${thisProject.value.id} runs ${ordered.size} suites in that order")
      ordered
    }
  )
}

// PLAY'S ROUTES PREFIX IS A PROCESS-WIDE GLOBAL. The generated `withPrefix` writes `router.RoutesPrefix` and every generated
// reverse route reads it, so a mounted country (`AppLoader.mountedAt`) booted in a JVM other suites share changes their URLs
// (six web suites failed on 2027-01-01 until the UK-mounted boot test ran alone). A suite that boots one is listed here and
// gets a test JVM to itself. STOPGAP: the honest shape is a prefix value passed to the ~27 templates and 8 controllers
// that build URLs, which the generated `controllers.routes` object does not allow.
lazy val GlobalRoutesPrefixSuites = Set("modules.MountedAppComponentsSpec")

// CI ROWS. A layer too CPU-heavy for one 4-core runner runs on several, each selecting its suites through a
// filter named by an environment variable: every row runs the same command, so `all` still keeps going past a
// failing module (it takes no `testOnly` arguments). The LAST row of each is "every suite no other row selects",
// so a new suite always lands in exactly one row. Unset or empty, nothing is filtered (local runs).
def rowSettings(variable: String, config: Configuration, rows: Seq[(String, String => Boolean)]): Seq[Setting[?]] =
  sys.env.get(variable).filter(_.nonEmpty).toSeq.map { row =>
    val selected: String => Boolean = rows.toMap.get(row) match {
      case Some(select) => select
      case None if row == "rest" => suite => !rows.exists(_._2(suite))
      case None => sys.error(s"$variable=$row: expected one of ${(rows.map(_._1) :+ "rest").mkString(", ")}")
    }
    config / testOptions += Tests.Filter(selected)
  }

/** `rowSettings`' rows as forked test JVMs when no row is selected: each row's suites (and `rest`, the suites no row
 *  selects) one fork group, so a run of the whole module holds one row's suites in the heap at a time, as CI's rows do. */
def rowForks(variable: String, config: Configuration, rows: Seq[(String, String => Boolean)]): Seq[Setting[?]] =
  if (sys.env.get(variable).exists(_.nonEmpty)) Nil
  else Seq(config / testGrouping := {
    val subProcess = Tests.SubProcess((config / forkOptions).value)
    def rowOf(suite: String): String = rows.collectFirst { case (row, selects) if selects(suite) => row }.getOrElse("rest")
    (config / definedTests).value.groupBy(test => rowOf(test.name)).toSeq.sortBy(_._1)
      .map { case (row, tests) => Tests.Group(row, tests, subProcess) }
  })

// `itAll` on one runner was CPU-bound (828 s of suites on 4 cores, 2026-10-15): `IT_ROW=identity` runs the hard-cluster
// convergence, whose parallel boots fill a runner's cores; `IT_ROW=rest` every other integration spec.
lazy val IdentityIntegrationSuites = Set(
  "integration.HardClusterConvergenceIntegrationSpec")
lazy val itRowSettings = rowSettings("IT_ROW", IntegrationTest, Seq("identity" -> IdentityIntegrationSuites))

// LIVE SITES (the owner, 2026-11-25): a spec that talks to a real third-party site (Metacritic, Rotten Tomatoes, IMDb,
// TMDB, Filmweb) is a canary for that site's contract, never a check of our code: Metacritic began answering 200 for
// any slug and blocked two landings. Such a spec carries worker's `integration.LiveSites` tag (LiveSites.java), and the
// `it` config EXCLUDES the tag from every run -- `itAll`, so Main's integration rows, the pre-push `itrest` and the
// landing check can never select one. `LIVE_SITES=1` flips the same config to run ONLY the tagged specs (`itLive`: the
// nightly live-sites.yml, which opens an issue and gates nothing). LiveSitesTaggedSpec fails a spec reaching a live
// probe without the tag. Excluding a tag nothing carries (web's `it` tree) is harmless.
lazy val LiveSitesTag = "integration.LiveSites"
// The tag filters TESTS, not suites: ScalaTest still constructs every other suite, and a Mongo-backed one aborts on
// construction where the job has no MONGODB_URI (live-sites.yml failed nightly from 2026-11-26 on that). So the live
// run also selects the tagged suites BY NAME; LiveSitesWorkflowSpec holds this set equal to the `@LiveSites` specs.
lazy val LiveSiteSuites = Set(
  "integration.EnrichmentIntegrationSpec",
  "integration.FilmwebIntegrationSpec",
  "integration.MovieSitesIntegrationSpec")
lazy val liveSitesSettings =
  if (sys.env.get("LIVE_SITES").exists(_.nonEmpty)) Seq(
    IntegrationTest / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-n", LiveSitesTag),
    IntegrationTest / testOptions += Tests.Filter(LiveSiteSuites))
  else Seq(
    IntegrationTest / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-l", LiveSitesTag))

// The worker's ~6,300 unit tests on one runner were CPU-bound too (409 s of suites at 4 cores, 2026-10-15), split into
// rows. THE HEAVY ROWS (2026-10-28, the owner: the suites that replay whole recordings or captures "don't belong in a
// unit stage", but still run before every deploy): the suites that re-decide a recording's slices or re-resolve the
// checked-in captures, ~610 of the worker's ~1,230 suite-seconds, run on two rows of their own, `heavy1` and `heavy2`,
// cut by measured suite time (Forgejo run 3419, test step at load ~10: each row's longest suite 146 s and 120 s). They
// are rows of ci.yml's `test` job, which main.yml's publish jobs need (`needs: ci`), so they gate every deploy as
// before. The unit rows proper: `identity` (the resolver's other specs, the tools' and the identity tooling's) and
// `rest`, which CI runs beside the web and scrapers modules. Every unit row's suites are mock-only either way
// (NoRealDependenciesInUnitSpecsSpec).
lazy val HeavyRows: Map[String, Set[String]] = Map(
  "heavy1" -> Set(
    "scripts.IdentityDriftSlicesShard1Spec",          // the drift slices' second shard (IdentityDriftSlicesSpec)
    "services.identity.FamilyIndexCompletenessPart2Spec", // a quarter of the slices' family indexes (SliceParts)
    "scripts.IdentityUnifiedFitSpec",                 // the unified model's weights fitted again from every capture's rows
    "services.identity.MatchedTakesLabelSpec",        // every capture's matched takes against the labels
    "tools.UnmatchedClustersGapsSpec",                // a capture replayed for the lookups it lacks
    "scripts.IdentityDriftModelSpec"),                // the incremental identity over random lives (off `identity`, below)
  "heavy2" -> Set(
    "services.identity.FamilyIndexCompletenessPart1Spec",
    "services.identity.FamilyIndexCompletenessPart4Spec",
    "services.identity.UnmatchedClustersRatchetSpec", // the ratchet: the five captures replayed
    "scripts.IdentityRefitCaptureReplaySpec",         // the refit's re-resolve of a capture
    "services.identity.NonFilmEventsFixtureSpec"),    // the non-film events over every capture's unmatched clusters
  "heavy3" -> Set(
    "scripts.IdentityDriftSlicesShard2Spec",          // the drift slices' third shard (IdentityDriftSlicesSpec)
    "services.identity.FamilyIndexCompletenessPart3Spec",
    "scripts.IdentityRefitMeasureAllSpec",            // the refit's whole-vs-sharded measure over two captures
    "services.identity.IdentitySliceCasesSpec",       // every pinned slice of a recording, decided again
    "services.identity.ScopedProjectionEquivalenceSpec")) // a scoped projection tick after tick (off `identity`, below)
// (2026-11-17: the refit measure and the ratchet moved heavy2 -> heavy1, 405 of heavy2's 1,352 suite-seconds against
// heavy1's 587, Main p50 10:23 against 6:01 over 15 runs to 44049933651.) 2026-12-30 (the owner: "optimize build to reduce
// runtime to 10m"): three rows, FamilyIndexCompleteness in four parts. 2026-12-31: A DRIFT SHARD SHARES ITS ROW WITH ONE
// MANY-THREADED WALK AT MOST. The drift shards and the FamilyIndexCompleteness / FamilyConvergenceSlices walks each keep
// several threads busy, so two of them beside a shard slow each other far past their seconds alone: Main 52890603537 cut
// the rows by summed seconds and heavy1 (Shard1 + FIC2 + FIC3) ran 15.2 min, each suite ~757 s, heavy3 (Shard2 + FCS) 15.6,
// while heavy2 (FIC1 + FIC4, no shard) ran 7.1 with its parts at 309-326 s; #4312 (52880927885) had Shard1 + FIC4 + FIC1 at
// 13.3. So each shard row takes one FIC part and the light suites, and the shardless row the other two parts with the
// family convergence walk (probe: VictoriaLogs `source:ci kind:suite run_id:=<id>` and the `test (heavy*)` jobs' minutes;
// base: 52890603537 heavy1 15.2, heavy2 7.1, heavy3 15.6 min; after: 52896614546 heavy1 9.0, heavy2 15.5, heavy3 9.8).
// 2026-12-31 (later): that left heavy2 three walks (FamilyConvergenceSlices + FIC1 + FIC4: 52896614546 14.9 min at 3,212
// busy cpu-s, the worker rows' next heaviest 2,159). FamilyConvergenceSlices (~930 of them) moves to `identity` by its
// prefix, beside drift shard 0 and no other walk: ~2,280 / ~2,740 busy cpu-s on heavy2 / identity, where FIC1 + FIC4 alone
// ran 6.5 min (52890603537) (probe: the `ci-metrics-test-*` artifacts' series cpu_busy per row and the jobs' minutes;
// base: 52896614546 heavy2 14.9 min, identity 9.8; after: 52912645660 heavy2 9.2 min at 1,933 cpu-s, identity 13.2 at
// 2,837, the new pole). So identity's two heaviest suites that are no walk move to the lightest shard rows: the drift model
// (209 s) to heavy1 (1,558 cpu-s), the scoped projection equivalence (123 s) to heavy3 (1,450): ~2,300 cpu-s on identity,
// ~1,900 / ~1,650 on heavy1 / heavy3 (probe and base as above: 52912645660; after: 52933393999-52974276695, 7 runs: `identity`
// still the longest row in 5 of 7, 641-1,119 s at 1,883-4,053 busy cpu-s, the 7763 draw 1,119 s, the next row 563-704 s).
// 2026-12-31 (last): the walk itself (~1,900 busy cpu-s, ~650 suite-s) is split in two halves by SliceParts' measured slice
// cost: `identity` keeps the first beside drift shard 0, `identity2` (1,030-1,630 cpu-s, 364-547 s) takes the second, ~2,000 /
// ~2,200 cpu-s (probe: the `ci-metrics-test-*` artifacts' series cpu_busy; base: the seven runs above, identity median 905 s;
// after: not yet measured).
lazy val HeavySuites: Set[String] = HeavyRows.values.flatten.toSet
// Identity suites the catch-all `rest` row (CI's `worker`) runs instead: a drift-slice shard (IdentityDriftSlicesSpec).
lazy val WorkerRestSuites: Set[String] = Set("scripts.IdentityDriftSlicesShard3Spec")
// THE IDENTITY ROW IN TWO (2026-11-17): `identity` alone was the last job of 83 of 94 Main runs (`test (worker-identity)`
// p50 14:48, its sbt step 853 s, 15 Main runs to 44049933651). `identity2` and `identity3` (ci.yml `worker-identity-2`,
// `worker-identity-3`) run the real-family specs' parts (SliceParts); `identity` keeps the rest, the drift slices' shard 0
// among them. On one row (2026-12-30) the parts were `test (worker-identity-2)`'s 893 s sbt step at 100% of its cores
// (Main 52815338279: PopulationMonotonicity 1-4 588 + 738 + 833 + 275, ReadSetClosure 1-4 105 + 302 + 263 + 137 suite-s):
// cut longest-first in two, ~462 and ~446 runner-s. Each part is named: a part SliceParts adds lands on `identity` until it
// is listed here (UnitTestSplitSpec).
// 2026-12-31: re-cut from Main #4312 (52880927885: identity2 PM3 670 + PM4 548 + RSC2 372 + RSC4 249 + RSC1 184 = 2,023
// suite-s, its sbt step 737 s; identity3 PM2 454 + PM1 411 + RSC3 298 = 1,163, 495 s), the best two-way cut: 1,590 / 1,596,
// ~638 s of sbt each (probe and model as the heavy rows' above; base: 52880927885 737 s / 495 s; after: not yet measured).
lazy val IdentitySecondRowSuites: Set[String] = Set(
  "services.identity.FamilyConvergenceSlicesPart2Spec", // the family convergence walk's second half, the first stays on `identity`
  "services.identity.PopulationMonotonicityPart3Spec", "services.identity.PopulationMonotonicityPart4Spec",
  "services.identity.ReadSetClosurePart2Spec")
lazy val IdentityThirdRowSuites: Set[String] = Set(
  "services.identity.PopulationMonotonicityPart1Spec", "services.identity.PopulationMonotonicityPart2Spec",
  "services.identity.ReadSetClosurePart1Spec", "services.identity.ReadSetClosurePart3Spec",
  "services.identity.ReadSetClosurePart4Spec")
lazy val RealFamilyPartSuites: Set[String] = IdentitySecondRowSuites ++ IdentityThirdRowSuites
lazy val workerRows: Seq[(String, String => Boolean)] = Seq(
  "heavy1"    -> HeavyRows("heavy1"),
  "heavy2"    -> HeavyRows("heavy2"),
  "heavy3"    -> HeavyRows("heavy3"),
  "identity2" -> IdentitySecondRowSuites,
  "identity3" -> IdentityThirdRowSuites,
  "identity"  -> (suite => !HeavySuites(suite) && !WorkerRestSuites(suite) && !RealFamilyPartSuites(suite) &&
    Seq("services.identity.", "scripts.", "tools.").exists(suite.startsWith)))
// A row (`WORKER_ROW`) is the filter CI gives each runner; with none set (a local run, ci-sbt's whole `testUnit`) every row
// still gets a forked test JVM of its own, one after another (rowForks): the whole worker module in ONE 2 GB fork put every
// heavy identity suite in the heap at once (live set 1.95 GB of 2.05, a Full GC every 0.6 s for 50 s; in CI the fork died
// of OutOfMemoryError and sbt hung, runs 47674000217 and 47703085708), where each row alone peaks well under it.
lazy val workerRowSettings = rowSettings("WORKER_ROW", Test, workerRows) ++ rowForks("WORKER_ROW", Test, workerRows)

lazy val itReportSettings = Seq(
  IntegrationTest / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-o", "-u",
    ((LocalRootProject / baseDirectory).value / "target" / "test-reports" / "it").toString)
)

// ── Strict equality, module by module ────────────────────────────────────────
//
// Scala 3's multiversal equality (`-language:strictEquality`) on a module's every compile: a `==`, `!=` or literal
// `match` between two types with no `CanEqual` given fails the build (-Werror), so a comparison of unrelated types --
// always false -- can no longer compile. It replaces WartRemover's `Wart.Equals`, which the lint compile drops for a
// strict module (project/LintCompile.scala). The owner's 1a, 2026-12-25: turned on one module at a time, smallest
// first; a module's case classes and enums take `derives CanEqual`, a cross-type comparison its own `given`. Main
// sources only: the test configurations (Test, and the test doubles' Fixtures, which extends Compile) take the switch
// off again (ScalaTest's `shouldBe` asks a `CanEqual` of every assertion, so the test trees are a lane of their own).
lazy val strictEquality = Seq(
  Compile / scalacOptions += LintCompile.StrictEquality,
  Test / scalacOptions -= LintCompile.StrictEquality,
  Fixtures / scalacOptions -= LintCompile.StrictEquality,
)

// Scala 3's explicit nulls (`-Yexplicit-nulls`) on a module's main sources (the owner's stricter-scalac plan, step 4): `Null` leaves
// every reference type, so a Java call that may return null is a `T | Null` the code handles (`Option(javaCall)`, or a `.nn` with a
// one-line why where the API guarantees it), never a latent NullPointerException. Turned on one module at a time, as strictEquality
// was, once the module compiles clean. Main sources only: the test configurations (Test, and the test doubles' Fixtures) take it off again, a lane of their own.
lazy val explicitNulls = Seq(
  Compile / scalacOptions += LintCompile.ExplicitNulls,
  Test / scalacOptions -= LintCompile.ExplicitNulls,
  Fixtures / scalacOptions -= LintCompile.ExplicitNulls,
)

// The meta-build sources a module's specs compile in as test sources (`project/*.scala`, Scala 2.12 syntax for sbt): copied into the
// module's managed test sources in the new syntax (`GeneratedNewSyntax.projectSources`), so the Test config can stay under `-source:future`.
def buildSourcesForTests(names: Seq[String]) = Def.task {
  kinowo.build.GeneratedNewSyntax.projectSources((LocalRootProject / baseDirectory).value / "project", names, (Test / sourceManaged).value / "build-sources")
}

// ── Generated roster and geography data ──────────────────────────────────────
//
// ~20k lines of generated tables (`data/**/scripts/generate_*.py` write them; never edited by hand) in plain tuples
// and strings, so they need nothing of common: common's typed rosters (`GermanRoster`, `SpanishRoster`, `UsRoster`,
// `City`, `Country`) read them. A module of their own so an edit to common does not recompile them, and a
// regenerated roster recompiles only them and what reads them.
lazy val geodata = (project in file("geodata"))
  .settings(name := "geodata")
  .settings(strictEquality)
  .settings(explicitNulls)
  .settings(noApiDocs)

// ── Base helpers ─────────────────────────────────────────────────────────────
//
// The helpers that need nothing of the repository (package `tools`, as before): text folds, Stopwatch, BoundedCache,
// Digest. The resolver reaches several, so a base/ edit runs the identity tests as a common/ one does.
lazy val base = (project in file("base"))
  .dependsOn(ratchetsTestSupport % Test)
  .settings(
    name := "base",
    libraryDependencies ++= Seq(
      Dependencies.caffeine, // BoundedCache; qualified: Play's autoImport also defines `caffeine`
      jsoup,                 // TextNormalization's HTML-to-text
      scalatestPlay % Test,
    ),
    // testkit's sources for a spec's raw threads and its polling, and the library's point marker (testkit builds on base, so base's specs compile them themselves).
    Test / unmanagedSources ++= Seq("DedicatedThreads", "Eventually").map(name => (LocalRootProject / baseDirectory).value / "testkit" / "src" / "main" / "scala" / "tools" / s"$name.scala"),
  )
  .settings(unitReportSettings, testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "512m"))
  .settings(TreeGuard.settings(Test))
  .settings(UnitClasspathGuard.settings)
  .settings(noApiDocs)
  .settings(strictEquality)
  .settings(explicitNulls)

// ── HTTP module ──────────────────────────────────────────────────────────────
//
// The HTTP-fetch family (package `tools`, as before). Below common so an edit to it recompiles from here up but never
// reaches the identity resolver's digest (`IdentityRulesSources`): the pre-push hook and identity_impact.py read http/
// as outside the identity area, and IdentityRulesVersionSpec holds that no digest lists an http/ source. The fetchers
// that read the process configuration, Mongo or the uptime monitor (PacedHttpFetch, MonitoringHttpFetch, FleetHostPace,
// ThrottledHttpFetch, ...) stay in common.
lazy val http = (project in file("http"))
  .dependsOn(base, ratchetsTestSupport % Test)
  .settings(strictEquality)
  .settings(explicitNulls)
  .configs(Fixtures)
  .settings(
    name := "http",
    libraryDependencies ++= Seq(
      play,                  // play.api.Logging
      playJson,              // HttpRead
      Dependencies.caffeine, // CachingDetailFetch
      scalatestPlay % Test,
      Dependencies.logbackClassic % Test, // ClassLog: the logs of http's own classes, read back
    ),
    // The HTTP test doubles every module's specs share (ConstantHttpFetch, FailingHttpFetch, FakeHttpFetch,
    // RecordingHttpFetch, ScriptedByUrlHttpFetch, RoutingHttpFetch, AnsweringHttpServer, ...), in src/fixtures/scala:
    // http's own specs use them, and testkit re-exports them ("compile->fixtures") so its users import them unchanged.
    inConfig(Fixtures)(Defaults.configSettings),
    Fixtures / scalaSource := baseDirectory.value / "src" / "fixtures" / "scala",
    Test / unmanagedClasspath ++= (Fixtures / exportedProducts).value,
    // The library's point marker (ratchets.testsupport.ThePoint): every test config can mark its tests' points (http's specs cannot reach testkit)
    // Likewise the shared doubles the specs moved here from common and worker use (the hand-moved clock and the stopwatch), compiled in as sources, as common's test config does with `sharedTestDoubles`.
    Test / unmanagedSources ++= Seq("tools/MutableClock", "tools/SpecStopwatch").map(name =>
      (LocalRootProject / baseDirectory).value / "testkit" / "src" / "main" / "scala" / s"$name.scala"),
  )
  .settings(unitReportSettings, testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "512m"))
  .settings(TreeGuard.settings(Test))
  .settings(UnitClasspathGuard.settings)
  .settings(noApiDocs)

// ── Shared module ────────────────────────────────────────────────────────────

lazy val common = (project in file("common"))
  .dependsOn(geodata, base, http % "compile->compile;test->fixtures", ratchetsTestSupport % Test)
  .configs(IntegrationTest)
  .settings(strictEquality)
  .settings(explicitNulls)
  .settings(
    name := "common",
    // standard sbt layout: src/main/scala, src/test/scala, src/test/resources
    libraryDependencies ++= Seq(
      play,             // play.api.Logging (the only Play API the shared code uses)
      Dependencies.caffeine,   // qualified: Play's autoImport also defines `caffeine`
      jsoup,
      slf4jApi,
      jacksonCore,      // tools.JsonText's parse failure
      // Prometheus client. Lives here, not in one app, because BOTH deployed
      // JVMs expose exposition text on their own /metrics: the worker's task
      // pipeline and the web app's uptime/served gauges + JVM resource
      // collectors. `services.metrics.JvmProcessMetrics` /
      // `PrometheusExposition` are the shared pieces they both build on, so the
      // dependency belongs at the shared layer they live in.
      // `-instrumentation-jvm` supplies the standard process/JVM collectors.
      prometheusText,
      prometheusJvm,
      // The log-level counter's appender (services.metrics.LogLevelMetrics) is a logback class. Provided: the
      // worker declares logback itself and the web gets it from Play, so common names the API without shipping a copy.
      logbackClassic % Provided,
      logbackCore % Provided,
      // common's test config covers ONLY its own specs (models, codecs, Mongo,
      // DaemonExecutors, …) — the shared fakes live in `testkit`, not here, so
      // common's test surface stays lean and self-contained.
      scalatestPlay % Test,
      scalatestScalaCheck % Test,
    ) ++ mongoApi ++ playJsonApi ++ prometheusApi,
    // The shared time doubles (`sharedTestDoubles`), the test-impact selection's reader names, which
    // SourceTreeWalksLintSpec reads source-tree declarations with exactly as the build does, and the same-file edges the
    // selection reads (SameFileEdgesSpec).
    Test / unmanagedSources ++= sharedTestDoubles.value,
    Test / sourceGenerators += buildSourcesForTests(Seq("ReaderNames.scala", "StampCarry.scala", "Coupling.scala", "ClassReferences.scala", "SameFileEdges.scala")),
    // The Mongo-backed suites of common's own stores (src/it/scala) run under the same `it` config the worker and web have, so
    // stryker4s' mutation run of this module reaches them too (scripts/code_reports.py INTEGRATION_MODULES). itkit and testkit
    // depend on common, so common cannot depend on them: the `it` config compiles the sources it needs in, as identity's does.
    // The `it` classpath carries Test's own (the shared doubles above).
    inConfig(IntegrationTest)(Defaults.testSettings),
    IntegrationTest / scalaSource       := baseDirectory.value / "src" / "it" / "scala",
    IntegrationTest / resourceDirectory := baseDirectory.value / "src" / "it" / "resources",
    IntegrationTest / parallelExecution := true,
    IntegrationTest / unmanagedSources ++= commonIntegrationKit.value,
    IntegrationTest / unmanagedClasspath ++= (Test / fullClasspath).value
  )
  .settings(unitReportSettings, testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "512m"))
  .settings(TreeGuard.settings(Test))
  .settings(UnitClasspathGuard.settings)
  .settings(itReportSettings, itRowSettings, liveSitesSettings)
  .settings(WriteFailureTripwire.settings(IntegrationTest), TreeGuard.settings(IntegrationTest))
  .settings(noApiDocs)

// The hand-stepped time doubles, the polling helper, the recording tick recorder, the one-country title normalizer, the property specs' base,
// the split booking-URL row shapes, the stored-rows repository, the source-tree declaration and
// the allocation meter with the budgets it is held to (tools.costs) live ONCE, in testkit, beside every other shared fake. common's
// and identity's own specs need them too, but neither can depend on testkit (testkit depends on both), so those sources
// are compiled into their test configs as well. A test classpath is never on another module's, so the compilations
// never meet.
// The library's shared test support (`ratchets.testsupport`: ThePoint and Equivalence): the vendored library's source directory compiled as a
// module of its own, because the library's sources are in the old syntax and a module under `-source:future` refuses them. testkit depends
// on it (so every module that reaches testkit has it), and the modules testkit cannot reach (base, http, common, identity) take it as `% Test`.
// Its project directory only holds target/: sbt would write it into the vendored tree otherwise, which VENDORED.tsv holds byte-equal.
lazy val ratchetsTestSupport = (project in file("ratchets-test-support"))
  // the vendored library is not movies' code: no lint compile (project/LintCompile.scala requires WartRemover), as for `quality`
  .disablePlugins(wartremover.WartRemover)
  .settings(
    name := "ratchets-test-support",
    publish / skip := true,
    Compile / unmanagedSourceDirectories := Seq((LocalRootProject / baseDirectory).value / "vendor" / "ratchets" / "jvm" / "test-support" / "scala"),
    libraryDependencies ++= scalatestApi,
    // vendored and held byte-equal to the library, which is written in the old syntax
    scalacOptions -= LintCompile.SourceFuture,
  )
  .settings(noApiDocs)

lazy val sharedTestDoubles = Def.setting(Seq("tools/MutableClock", "tools/SpecStopwatch", "tools/ManualScheduler", "tools/SpecThreadPools", "tools/Eventually", "tools/SpecClock",
  "tools/SpecTimeouts", "tools/Answered", "tools/LogCapture", "tools/DedicatedThreads", "tools/SpecPool", "tools/SpecCleanup", "tools/costs/CpuMeter", "tools/costs/MeasuresPerformance", "tools/costs/AllocationMeter", "tools/costs/HeapMeter", "tools/costs/PerformanceBudget",
  "tools/costs/PerformanceBudgets", "tools/RecordingTickRecorder", "tools/KeyedStoreContract", "services/movies/SingleCountryNormalizer", "services/IdentityPropertySpec", "services/SerializableFailures", "services/SeededProperties", "services/SpacePaddingGens",
  "services/movies/SplitBookingUrlShapes", "services/movies/StoredRowsRepository", "settings/HarnessConfiguration", "settings/HarnessValues",
  "testsupport/SourceTrees", "testsupport/RepoRoot", "testsupport/RepositoryFiles", "services/readmodel/BareResolvedMovie", "services/readmodel/BareScreening", "services/movies/EnrichedFilm", "models/PosteredFilm").map { name =>
  (LocalRootProject / baseDirectory).value / "testkit" / "src" / "main" / "scala" / s"$name.scala"
})

// What identity's `it` config compiles in because it cannot depend on itkit or testkit (both depend on identity): every itkit source
// (the isolated Mongo databases, the integration suite bases) and testkit's contract-suite registry.
lazy val identityIntegrationKit = Def.setting {
  val root = (LocalRootProject / baseDirectory).value
  ((root / "itkit" / "src" / "main" / "scala") ** "*.scala").get ++
    Seq("tools/contracts/Implementations", "tools/MongoTtlSpecClock", "tools/SuiteConfiguration", "tools/CorpusWrites", "tools/WriteFailureTripwire", "tools/contracts/FailsOnPurpose", "tools/RunScopedDatabaseName", "services/identity/LargeIdentityFamily").map(name => root / "testkit" / "src" / "main" / "scala" / s"$name.scala")
}

// What common's `it` config compiles in because it cannot depend on itkit or testkit (both depend on common): itkit's sources and the
// testkit sources those and the suites need that name nothing above common.
lazy val commonIntegrationKit = Def.setting {
  val root = (LocalRootProject / baseDirectory).value
  ((root / "itkit" / "src" / "main" / "scala") ** "*.scala").get ++
    Seq("tools/contracts/Implementations", "tools/MongoTtlSpecClock", "tools/SuiteConfiguration", "tools/CorpusWrites", "tools/WriteFailureTripwire", "tools/contracts/FailsOnPurpose", "tools/RunScopedDatabaseName").map(name => root / "testkit" / "src" / "main" / "scala" / s"$name.scala")
}

// The identity stores' in-memory fakes and the specs' agreement-stage builder, in testkit beside the rest, compiled into identity's own test config as the
// time doubles are.
lazy val identityTestDoubles = Def.setting(Seq("InMemoryIdentityTraceStore", "InMemoryPinStore", "StubIdentityLookups", "ModelResolution", "KeptListings", "measures/RootsFilm", "agreement/AgreementStageFixture").map { name =>
  (LocalRootProject / baseDirectory).value / "testkit" / "src" / "main" / "scala" / "services" / "identity" / s"$name.scala"
})

// ── Identity resolver ────────────────────────────────────────────────────────
//
// The identity model (`services.identity`): the resolver, its agreement stage, its stores and measures. Built on
// common — its models, titles, Mongo — and nothing in common builds on it (it cannot: common does not depend on it); the
// worker runs it, the web app reads its traces and pins.
lazy val identity = (project in file("identity"))
  .dependsOn(common, ratchetsTestSupport % Test)
  .configs(IntegrationTest)
  .settings(explicitNulls)
  .settings(
    name := "identity",
    // The identity model's rules version (`services.identity.IdentityRules`): a digest of what the resolver is built
    // from — the sources the compiler records the resolver and its store as reaching, here and in common, and the
    // resources none but other code names (`IdentityRulesSources`). A deploy that changes none of them keeps the model's
    // families; one that changes any re-resolves them. The digested paths ship beside it (`identity-rules-sources.txt`).
    // The title-rule table is left out of it (`IdentityRulesSources.RuntimeVersioned`): the model records each country's
    // title rules with its families and re-resolves, on a change to them, only the families that read what moved.
    // The identity projection's venue slot code is versioned the same way (`VenueSlotMemo.codeVersion`), from what builds
    // a slot (`IdentityRulesSources.VenueSlotRoots`, not following the leaves that reach the resolver): a deploy that
    // changes none of it keeps the fingerprints a restarted worker reuses its stored slots by.
    // Both digest a Scala source's code, not its comments or spare whitespace (`project/SourceDigest.scala`): a
    // comment-only edit moves neither. Paths are the repository's (`identity/src/main/...`, `common/src/main/...`).
    // Each stamp (`<name>-version.txt`) is its digest (`<name>-digest.txt`) unless a proven row of the stamp carry table
    // carries that digest to an earlier one's stamp (`project/StampCarry.scala`): a pure move or a refactor proven to move
    // no take keeps every stored family. No table (a tree laid out without test/resources): no carry, every stamp its digest.
    Compile / resourceGenerators += Def.task {
      val repo     = (LocalRootProject / baseDirectory).value
      val table    = repo / kinowo.build.StampCarry.Table
      val carries  = if (table.isFile) kinowo.build.StampCarry.parse(IO.readLines(table)) else Nil
      val modules  = Seq(
        IdentityRulesSources.Module("identity", (Compile / compile).value),
        IdentityRulesSources.Module("common", (common / Compile / compile).value),
        IdentityRulesSources.Module("geodata", (geodata / Compile / compile).value),
        // listed so a resolver source that ever reached an http/ file would be digested (and fail
        // http-outside-identity's check), never silently missed
        IdentityRulesSources.Module("base", (base / Compile / compile).value),
        IdentityRulesSources.Module("http", (http / Compile / compile).value))
      Seq(("identity-rules", IdentityRulesSources.Roots, Set.empty[String]),
          ("venue-slot", IdentityRulesSources.VenueSlotRoots, IdentityRulesSources.VenueSlotLeaves),
          ("agreement-rules", IdentityRulesSources.AgreementRoots, Set.empty[String])).flatMap { case (name, roots, leaves) =>
        val sources   = IdentityRulesSources.of(modules, roots, leaves)
        val resources = IdentityRulesSources.resources(repo, modules.map(_.name), sources.filterNot(leaves))
          .filterNot(path => name == "identity-rules" && IdentityRulesSources.RuntimeVersioned(path))
        val paths     = sources ++ resources
        // under the module's own package (`ClasspathResource.Stamps`): a stale copy elsewhere can never shadow it
        val stamps  = (Compile / resourceManaged).value / "services" / "identity"
        val version = stamps / s"$name-version.txt"
        val digested = stamps / s"$name-digest.txt"
        val listed  = stamps / s"$name-sources.txt"
        val digest  = kinowo.build.SourceDigest.of(paths, kinowo.build.SourceDigest.tracked(repo))
        IO.write(digested, digest)
        IO.write(version, kinowo.build.StampCarry.version(name, digest, carries))
        IO.write(listed, paths.mkString("\n"))
        Seq(version, digested, listed)
      }
    }.taskValue,
    libraryDependencies ++= Seq(
      // ICU's Any-Latin transliteration: the identity measures compare a director credited in
      // another script (TMDB's "毕赣") with a venue's Latin spelling ("Bi Gan"). The JDK has none.
      Dependencies.icu4j,
      play,
      scalatestPlay % Test, scalatestScalaCheck % Test, Dependencies.jol % Test) ++ mongoApi ++ playJsonApi,
    Test / unmanagedSources ++= sharedTestDoubles.value ++ identityTestDoubles.value,
    // The identity stores' Mongo-backed suites (src/it/scala) run under the same `it` config the worker and web have, so
    // stryker4s' mutation run of this module reaches them too (scripts/code_reports.py INTEGRATION_MODULES). itkit and
    // testkit depend on identity, so identity cannot depend on them: the `it` config compiles the sources it needs in, as
    // the Test config does with `sharedTestDoubles`. The `it` classpath carries Test's own (the doubles above).
    inConfig(IntegrationTest)(Defaults.testSettings),
    IntegrationTest / scalaSource       := baseDirectory.value / "src" / "it" / "scala",
    IntegrationTest / resourceDirectory := baseDirectory.value / "src" / "it" / "resources",
    IntegrationTest / parallelExecution := true,
    IntegrationTest / unmanagedSources ++= identityIntegrationKit.value,
    IntegrationTest / unmanagedClasspath ++= (Test / fullClasspath).value,
    // The build's source digest and stamp carry (the identity rules and venue slot versions) and the test-impact selection's reader
    // names, compiled here too so their specs check the very code the build runs.
    Test / sourceGenerators += buildSourcesForTests(Seq("SourceDigest.scala", "StampCarry.scala", "ReaderNames.scala"))
  )
  .settings(unitReportSettings, testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "1g"))
  .settings(TreeGuard.settings(Test))
  // The footprint bounds' JOL reads field offsets its "magic" way: the plain one cannot read a hidden class's (a lambda's),
  // which a corpus's normalizer holds (services.identity.Footprint).
  .settings(Test / javaOptions += "-Djol.magicFieldOffset=true")
  .settings(UnitClasspathGuard.settings)
  .settings(itReportSettings, itRowSettings, liveSitesSettings)
  .settings(WriteFailureTripwire.settings(IntegrationTest), TreeGuard.settings(IntegrationTest))
  .settings(noApiDocs)
  .settings(strictEquality)

// ── Shared test support (not deployed) ───────────────────────────────────────
//
// The fakes/helpers every module's tests reuse — FakeHttpFetch, InMemoryMovieRepository,
// RecordingHttpFetch, RoutingHttpFetch, Eventually, ExecutorProbes. Sources live
// in src/main/scala so consumers pull them with a plain `dependsOn(testkit % Test)`
// rather than the old `common % "test->test"` re-export. That keeps common's test
// surface to its own specs and stops worker-only fakes from being forced into
// common. Depends on common for HttpFetch/MovieRepository/models; carries scalatest on
// the compile classpath because Eventually returns an `org.scalatest.Assertion`.
lazy val testkit = (project in file("testkit"))
  .dependsOn(common, identity, http % "compile->compile;compile->fixtures", ratchetsTestSupport)
  .settings(testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "512m"))
  .settings(TreeGuard.settings(Test))
  .settings(UnitClasspathGuard.settings)
  .settings(
    name := "testkit",
    publish / skip := true,
    // ScalaCheck too: the property specs' base (`services.IdentityPropertySpec`) is one of the shared doubles.
    // (no scalatestplus-play: testkit's own code names scalatest itself; each module's specs declare scalatestPlay % Test)
    libraryDependencies ++= Seq(scalatestScalaCheck, scalacheck, scalatestFlatSpec, scalatestMatchersCore, scalatestShouldMatchers,
      play, Dependencies.caffeine, logbackClassic, logbackCore, slf4jApi, prometheusModel, mongoScalaDriver, mongoScalaBson, mongoBson,
      playJson) ++ scalatestApi,
  )
  .settings(noApiDocs)
  .settings(strictEquality)

// ── Integration test support (not deployed) ──────────────────────────────────
//
// The helpers that reach REAL things -- a Mongo cluster (IntegrationMongo, the isolated and corpus databases, query
// plans, oplog writes, run claims), a child JVM (ChildJvm), a TCP forwarder, git (ScratchGitRepository), the JDK's
// keytool, the repository's scripts (ScriptTests). Only the integration (`it`), page and e2e configs depend on it; no
// unit Test config may (the owner, 2026-10-27: "unit tests have all external deps mocked"), which
// UnitClasspathGuard enforces on every unit Test classpath. testkit keeps the fakes, in-memory implementations and
// pure helpers the unit specs use.
lazy val itkit = (project in file("itkit"))
  .dependsOn(common, identity, testkit)
  .settings(
    name := "itkit",
    publish / skip := true,
    libraryDependencies ++= scalatestApi ++ mongoApi,
  )
  .settings(noApiDocs)
  .settings(strictEquality)

// ── Repository checks (not deployed) ─────────────────────────────────────────
//
// The specs that read the repository as TEXT -- workflows, actions, scripts, the nix and monitoring config, the gitops
// manifests, build.sbt -- and check their wiring (package `deploy`): no app code of their own to exercise, so a module
// of their own, built on testkit alone (SourceTrees, the one way a spec walks a source tree; MetricCatalogue), keeps
// them out of the worker's Test compile and out of its recompiles. Their helpers (RepoFile, WorkflowText,
// ShellCommands, RunnerLabel, ...) live in this module's `fixtures` config (src/fixtures/scala), as the scrapers' and
// the worker's shared doubles do: the worker's own deploy specs -- the ones that read a worker class beside the text
// (WorkerMetrics, ScrapeCadence, WorkerMain) -- use them through "test->fixtures".
lazy val repochecks = (project in file("repochecks"))
  .dependsOn(testkit)
  .configs(Fixtures)
  .settings(
    name := "repochecks",
    publish / skip := true,
    // scalameta: BuildListIdiomsSpec parses the build's own project/ sources, which no library measure reads
    libraryDependencies ++= Seq(scalatestPlay % Test, scalametaParsers % Test),
    inConfig(Fixtures)(Defaults.configSettings),
    Fixtures / scalaSource := baseDirectory.value / "src" / "fixtures" / "scala",
    Test / unmanagedClasspath ++= (Fixtures / exportedProducts).value,
    // the routes rewrite (pure) that GeneratedNewSyntaxSpec holds, copied in the new syntax as the build's other specs' sources are
    Test / sourceGenerators += buildSourcesForTests(Seq("GeneratedNewSyntax.scala")),
  )
  .settings(unitReportSettings, testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "512m"))
  .settings(TreeGuard.settings(Test))
  .settings(UnitClasspathGuard.settings)
  .settings(noApiDocs)
  // the worker's and the web's image inputs, for ImagePathGateSpec
  .settings(ImageInputs.staged(Test, LocalProject("worker"), LocalProject("web")))

// ── Cinema scrapers ──────────────────────────────────────────────────────────
//
// Every venue client (`services.cinemas.{pl,uk,us,de,es,roster}`), the catalogues that list them, and the scrape
// contract the worker drives them through (`services.cinemas.common`). A module of its own so an edit to one scraper
// recompiles the scrapers, not the rest of the worker. Built on common and identity; the worker depends on it.
// `CinemaScraper.fetch` has no default ledger, so a production call site that forgets its ledger does not compile; a
// spec that reads no page outcome imports `services.cinemas.UnreadLedger.unreadLedger` (scrapers' fixtures) itself.

lazy val scrapers = (project in file("scrapers"))
  .dependsOn(common, identity, testkit % "test;fixtures->compile")
  .configs(Fixtures)
  .settings(explicitNulls)
  .settings(
    name := "scrapers",
    libraryDependencies ++= Seq(play, Dependencies.caffeine, jsoup, jacksonCore, jacksonDatabind, scalatestPlay % Test, scalatestScalaCheck % Test) ++
      prometheusApi ++ playJsonApi,
    // The scrapers' doubles and recording tools the worker's specs reuse (StubCinemaScraper, ScriptedCinemaScraper,
    // FakeDetailEnricher, RefusingHttpClient, RecordMissingFetch, RecordUsChains), in src/fixtures/scala, as the
    // worker's own `Fixtures` config does: the worker depends on this narrow config ("test->fixtures"), not on the
    // ~290 scraper specs of the full Test config. The scrapers' own specs see it on their Test classpath.
    inConfig(Fixtures)(Defaults.configSettings),
    Fixtures / scalaSource := baseDirectory.value / "src" / "fixtures" / "scala",
    Test / unmanagedClasspath ++= (Fixtures / exportedProducts).value,
    // The scraper specs read their captured pages off the shared repo-root `test/resources` tree, by path and
    // through `getResourceAsStream("/fixtures/…")` — referenced in place on the test classpath, as the worker does.
    Test / unmanagedClasspath += Attributed.blank((LocalRootProject / baseDirectory).value / "test" / "resources"),
  )
  .settings(unitReportSettings, testOrderSettings)
  .settings(ForkedTests.settings(Test, heap = "512m"))
  .settings(TreeGuard.settings(Test))
  .settings(UnitClasspathGuard.settings)
  .settings(noApiDocs)
  .settings(strictEquality)

// ── Worker app (scrape + enrich) ─────────────────────────────────────────────
//
// Plain Scala app (no Play): its only inbound HTTP is a small ops server (/health, /ready, /metrics, /heapdump, /profile), so it
// skips Play's server/router/Twirl stack — leaner, and a `def main` boot avoids
// the `extends App` init-order hazards with Mongo/Sentry. It writes through
// MovieCache to Mongo; the web app's cache picks those writes up via the Mongo
// change stream, so the two processes share no in-process state.
lazy val identityJudgementsFile = Def.setting((LocalRootProject / baseDirectory).value / "test" / "resources" / "fixtures" / "identity-judgements.tsv")
lazy val worker = (project in file("worker"))
  // The identity-slice tool files (`OlderRefsPackage`) import the identity adapters from both packages a ref may keep
  // them in, under `@nowarn("msg=unused import")`. At this ref neither import is unused, so that `@nowarn` suppresses
  // nothing here — which -Wunused:all reports — while an older ref still needs it.
  .settings(scalacOptions += "-Wconf:msg=@nowarn annotation does not suppress any warnings&src=.*/worker/src/(fixtures|test)/.*:silent")
  // `it` too: the integration specs need the same shared doubles the unit specs do —
  // notably the repositories that report an INCOMPLETE read, which is the only way to
  // test that a caller honours a completeness flag.
  // `test->fixtures` on scrapers: the worker's specs drive its scrape tasks through the scrapers' own test doubles
  // (`StubCinemaScraper`, `ScriptedCinemaScraper`, `FakeDetailEnricher`) and recording tools, which live in the
  // scrapers' narrow `Fixtures` config, so the worker's Test does not compile the scraper specs.
  // `repochecks`: the worker's own deploy specs build on the repository checks' helpers, its integration deploy specs
  // -- WorkflowScriptsRunnableIntegrationSpec, K8sTierPathGatingIntegrationSpec -- on their companions too.
  .dependsOn(common % "compile->compile;it->it", identity, scrapers % "compile->compile;test->fixtures", testkit % "test,it,fixtures->compile", itkit % "it,fixtures->compile",
    repochecks % "test->fixtures;it->test;it->fixtures")
  .enablePlugins(JavaAppPackaging)
  .configs(IntegrationTest, Fixtures)
  .settings(
    name := "worker",
    // standard sbt layout: src/main/scala, src/test/scala
    Compile / mainClass := Some("modules.WorkerMain"),
    // the hand judgements of takes, bundled as `/identity-judgements.tsv`: the suspect-take count leaves out the judged
    // ones and counts the takes judged wrong apart (services.identity.TakeJudgements). Declared as an image input, so
    // the worker's publish gate must cover it (ImagePathGateSpec).
    imageRepoFiles += identityJudgementsFile.value,
    Compile / resourceGenerators += Def.task {
      val bundled = (Compile / resourceManaged).value / "identity-judgements.tsv"
      IO.copyFile(identityJudgementsFile.value, bundled)
      Seq(bundled)
    }.taskValue,
    // Integration tests (live scrape + Mongo) run under their own config so CI
    // can dispatch them as a separate job — same pattern as the web module.
    inConfig(IntegrationTest)(Defaults.testSettings),
    IntegrationTest / scalaSource       := baseDirectory.value / "src" / "it" / "scala",
    IntegrationTest / resourceDirectory := baseDirectory.value / "src" / "it" / "resources",
    IntegrationTest / parallelExecution := true,
    // src/fixtures/scala/tools/{TestWiring,FixtureTestWiring,SameThreadExecutor*,
    // ReadModelSnapshot} — see the Fixtures config comment above. Compiled once
    // here; worker's own specs (below) and e2e/web's PageTest (cross-project,
    // via the worker % "...->fixtures" mapping) all reuse this one compile.
    inConfig(Fixtures)(Defaults.configSettings),
    Fixtures / scalaSource := baseDirectory.value / "src" / "fixtures" / "scala",
    // worker's own specs still construct TestWiring/FixtureTestWiring directly —
    // make Fixtures' compiled output visible on worker's Test classpath.
    Test / unmanagedClasspath ++= (Fixtures / exportedProducts).value,
    // …and on `it`'s, for the fixtures-side stores whose Mongo round-trip can only
    // be tested against a real Mongo (MongoEnrichmentCacheStore's TTL index).
    IntegrationTest / unmanagedClasspath ++= (Fixtures / exportedProducts).value,
    // …and the unit specs' own helpers (RepoFile, the recorded fixtures' readers): a spec that moved to `it` for its
    // real dependency (a script, git, a child JVM: itkit) keeps the helpers it was written with.
    IntegrationTest / unmanagedClasspath ++= (Test / fullClasspath).value,
    // …and identity's: ResolverAllocationIntegrationSpec runs identity's ResolverAllocationSpec in a child JVM.
    integrationOnlyClasspath := (identity / Test / exportedProducts).value,
    IntegrationTest / unmanagedClasspath ++= integrationOnlyClasspath.value,
    // A handful of enrichment specs (MetacriticClientSpec, RottenTomatoesClientSpec,
    // ImdbClientSpec, ImdbIdResolverSpec) read fixtures off the CLASSPATH via
    // `getResourceAsStream("/fixtures/…")`, but those HTML captures live in the
    // shared repo-root `test/resources` tree, not under worker/src/test/resources.
    // Reference that dir on the test classpath WITHOUT copying it — the tree is
    // ~400MB, so copyResources is out; unmanagedClasspath points at it in place.
    Test / unmanagedClasspath += Attributed.blank((LocalRootProject / baseDirectory).value / "test" / "resources"),
    // sbt runs `Test/runMain` (the recorder, the identity tools) through bgRunMain,
    // which by default snapshots the run classpath into a temp dir. That copy chokes
    // on the ~400MB+ `test/resources` tree above (and any fixtures symlink). Run
    // against the live classpath instead — we never mutate classes mid-run.
    Test / bgCopyClasspath := false,
    libraryDependencies ++= Seq(
      // What the worker's own code names (the Prometheus client, Mongo, Play's logging and JSON, ...) it declares
      // itself, though common carries each too (sbt-explicit-dependencies). Sentry is the worker's own
      // error-reporting sink.
      play, Dependencies.caffeine, jsoup, slf4jApi, logbackCore,
      sentryLogback,
      // The SLF4J binding. The web app gets logback-classic via Play's
      // play-logback; this plain `def main` worker does NOT, so without it
      // SLF4J finds no provider, falls back to a NOP logger, and silently drops
      // EVERY log line — WorkerMain lifecycle, scrape ticks, and Sentry error
      // reporting all vanish. (The web app declares the same version — see there.)
      logbackClassic,
      // webp ImageReader for the share-card compositor (tools.OgCardRenderer + PosterDecode): the worker renders
      // the cards, the web only links to them.
      imageioWebp,
      scalatestPlay % Test,
      scalatestScalaCheck % Test,
      Dependencies.jol % Test,
    ) ++ mongoApi ++ playJsonApi ++ prometheusApi,
    // Loaded, never named: the logback appender Sentry reports through (logback.xml) and the webp ImageReader
    // (ImageIO's service registry): unusedCompileDependencies is told so.
    unusedCompileDependenciesFilter -= moduleFilter("io.sentry", "sentry-logback") | moduleFilter("com.twelvemonkeys.imageio", "imageio-webp"),
  )
  .settings(unitReportSettings, testOrderSettings, workerRowSettings)
  .settings(ForkedTests.settings(Test, heap = "2g"))
  .settings(TreeGuard.settings(Test))
  // JOL's field offsets read the "magic" way, as identity's footprint bounds do (VenuePageIndexHeldSizeSpec).
  .settings(Test / javaOptions += "-Djol.magicFieldOffset=true")
  .settings(UnitClasspathGuard.settings)
  .settings(itReportSettings, itRowSettings, liveSitesSettings)
  // Fails the it run when a repository write failed and was swallowed into a WARN.
  .settings(WriteFailureTripwire.settings(IntegrationTest), TreeGuard.settings(IntegrationTest))
  .settings(noApiDocs, heapDumpScript)
  .settings(launcherOptions("worker.options"))
  .settings(ImageInputs.deployableSettings)
  .settings(strictEquality)
  .settings(explicitNulls)

// ── Web app (content serving) ────────────────────────────────────────────────

lazy val web = (project in file("web"))
  .enablePlugins(PlayScala, SbtWeb)
  // Disable Play's app/ + conf/ + public/ layout so it falls back to the
  // standard sbt layout — src/main/scala, src/main/resources (routes +
  // application.conf + logback.xml), src/main/twirl (views), src/main/assets —
  // matching common and worker.
  .disablePlugins(PlayLayoutPlugin)
  // The page tests render real pages from a fixture-populated cache that the
  // worker's `FixtureTestWiring` (scrape pipeline) seeds — so the PAGE scope
  // alone reaches into worker's classpath. Depending on worker's narrow
  // `Fixtures` config (not its full `Test`, which is ~320 unrelated specs)
  // keeps every PageTest shard from paying to compile worker's whole test tree.
  // Compile/Test stay independent: the deployed `web/stage` is built from
  // Compile, which never sees worker, so the two apps remain decoupled in
  // production. (Same cross-app shape as e2e.)
  .dependsOn(common % "compile->compile;it->it", identity, testkit % Test, itkit % "it->compile", worker % "page->fixtures")
  .configs(IntegrationTest, PageTest)
  .settings(
    name := "web",
    // Play forks web's Test JVM, which doesn't read .jvmopts: the same pins as every other test JVM (headless, so AWT
    // rendering never steals focus; production's en_US number format) — project/ForkedTests.scala.
    Test / javaOptions ++= ForkedTests.options(Test, heap = "1g").value,
    ForkedTests.deathWatch(Test),
    TreeGuard.settings(Test),
    // A suite that boots an application mounted under a country prefix writes the process-wide `router.RoutesPrefix`: its
    // own test JVM, so no other suite's reverse routes ever read it (`GlobalRoutesPrefixSuites`).
    Test / testGrouping := {
      val subProcess = Tests.SubProcess((Test / forkOptions).value)
      val (own, shared) = (Test / definedTests).value.partition(test => GlobalRoutesPrefixSuites(test.name))
      Seq(Tests.Group("routes-prefix", own, subProcess), Tests.Group("web", shared, subProcess)).filter(_.tests.nonEmpty)
    },
    // Suites in parallel inside that fork, as every other module's run (ForkedTests.settings): sbt's default for a forked
    // run is one suite at a time, which made web's 198 suites a serial 3.7 min of the `worker` row (CI, 2026-10-27).
    // BOTH keys: sbt's forked run reads `parallelExecution` too, which PlayScala sets false, so with only
    // `testForkedParallel` the fork stayed serial (the `worker` row's tail was web's suites one at a time, ~120 s for
    // ~105 suite-seconds, measure runs 3420-3480). testOrderSettings, after these, still makes the order-independence
    // run sequential.
    Test / parallelExecution := true,
    Test / testForkedParallel := (Test / parallelExecution).value,
    inConfig(IntegrationTest)(Defaults.testSettings),
    IntegrationTest / scalaSource       := baseDirectory.value / "src" / "it" / "scala",
    IntegrationTest / resourceDirectory := baseDirectory.value / "src" / "it" / "resources",
    IntegrationTest / parallelExecution := true,
    // The unit specs' helpers, for a spec that moved to `it` for its real dependency (see worker's).
    IntegrationTest / unmanagedClasspath ++= (Test / fullClasspath).value,
    inConfig(PageTest)(Defaults.testSettings),
    PageTest / scalaSource              := baseDirectory.value / "src" / "page" / "scala",
    PageTest / resourceDirectory        := baseDirectory.value / "src" / "page" / "resources",
    // Suites in parallel: each starts its own Chrome (fresh temp profile, debugging port 0) and its
    // own server on a free port, so they share no browser state or origin. Serially the two big ones
    // (PageJsBehaviourSpec, HiddenFilmsSyncModelSpec, ~100 s each on CI) ran back to back.
    PageTest / parallelExecution        := true,
    // Run PageTest UNFORKED so the JVM's working directory is the repo root, not
    // this submodule's dir. The page specs + FixtureServerMain load fixtures and
    // diff snapshots via repo-root-relative paths (`test/resources/fixtures/…`);
    // Play forks tests by default (CWD = web/ baseDirectory), which the monolith
    // never hit because its baseDirectory WAS the repo root. e2e (also unforked)
    // loads the same fixtures fine.
    PageTest / fork                     := false,
    // Page-regression XML stays under the root report dir too (single web module,
    // but keep the layer convention so the page job's glob matches). Unit + it
    // report paths come from unitReportSettings / itReportSettings below.
    PageTest / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-o", "-u",
      ((LocalRootProject / baseDirectory).value / "target" / "test-reports" / "page").toString),
    pipelineStages := Seq(digest),
    // Play's generated router and reverse routes and Twirl's generated templates are old syntax (`if(c) a else b`), which
    // `-source:future` refuses and which regenerates on every build, so a hand edit would not stay: each generating task's own
    // output is rewritten after it runs (`project/GeneratedNewSyntax.scala`). Only generated files are touched; ours stay under the flag as written.
    Compile / routes := (Compile / routes).value.map(kinowo.build.GeneratedNewSyntax.pinned),
    Compile / TwirlKeys.compileTemplates := (Compile / TwirlKeys.compileTemplates).value.map(kinowo.build.GeneratedNewSyntax.pinned),
    // The shared scripts' bundle (`js/shared.bundle.js` and its map, `project/JsBundle.scala`), in the order
    // `src/main/js-bundles/shared.txt` lists: a generated asset, so the digest stage versions it like a source one.
    Assets / resourceGenerators += Def.task {
      val order = (Compile / sourceDirectory).value / "js-bundles" / "shared.txt"
      kinowo.build.JsBundle.write((Assets / sourceDirectory).value, order, (Assets / resourceManaged).value, "js/shared.bundle")
    }.taskValue,
    // sbt-web maps a generated asset by its path under these, and declares none: without it the bundle lands flat.
    Assets / managedResourceDirectories += (Assets / resourceManaged).value,
    // The page specs' server (`tools.TestHttpServer`) serves the assets from their sources, and a generated one
    // from this copy of it on PageTest's class path.
    PageTest / resourceGenerators += Def.task {
      val generated = (Assets / resourceManaged).value
      val copy      = (PageTest / resourceManaged).value / "generated-assets"
      (Assets / managedResources).value.flatMap(file => IO.relativize(generated, file).map { path =>
        IO.copyFile(file, copy / path)
        copy / path
      })
    }.taskValue,
    // Don't let a detached `run` (no controlling terminal — stdin at /dev/null,
    // nohup'd, or the launching terminal closed) busy-spin Play's "press Enter to
    // stop" reader at ~300% CPU. Falls back to Play's default when a real console
    // is attached (see project/HeadlessSafeInteractionMode.scala).
    PlayKeys.playInteractionMode := HeadlessSafeInteractionMode,
    // Eagerly trigger AppLoader on `sbt run` (see project/Warmup.scala). Prod Mongo for a
    // local run comes from `scripts/with-prod-mongo.sh sbt web/run`, which opens the tunnel.
    PlayKeys.playRunHooks += Warmup(),
    // The client-side language pack (`controllers.I18nPacks`) — derives from
    // `messages*` on every compile so the bundles stay the one source of
    // truth for both the server-rendered default page and the client-side
    // language switch. See `I18nPackGenerator`.
    Compile / resourceGenerators += Def.task {
      Seq(I18nPackGenerator.generate(
        (Compile / resourceDirectory).value,
        (Compile / resourceManaged).value,
      ))
    }.taskValue,
    // What web's own code names it declares itself, though common or Play carries each too (sbt-explicit-dependencies).
    libraryDependencies ++= Seq(
      play, playConfiguration, playExceptions, playStreams, pekkoActor, pekkoStream, pekkoHttpCore, javaxInject,
      Dependencies.caffeine, Dependencies.icu4j,
      sentryLogback,         // error reporting
      logbackClassic,        // lifts play-logback's copy to the worker's version (LogbackVersionParitySpec)
      scalatestPlay % Test
    ) ++ mongoApi ++ playJsonApi ++ prometheusApi,
    // Loaded, never named: Sentry's logback appender and logback itself (logback.xml), and the Play server modules
    // the PlayScala plugin adds (play-server, play-pekko-http-server, play-logback), which boot the app from configuration.
    unusedCompileDependenciesFilter -= moduleFilter("io.sentry", "sentry-logback") | moduleFilter("ch.qos.logback", "logback-classic") |
      moduleFilter("org.playframework", "play-server*") | moduleFilter("org.playframework", "play-pekko-http-server*") |
      moduleFilter("org.playframework", "play-logback*"),
    // Test = src/test/scala (sbt default, now that PlayLayoutPlugin is off).
    // Resources stay in the jar, not in a `conf/` directory on the classpath: the image's AOT cache
    // (tools.ClassArchiveTraining) refuses a classpath holding a non-empty directory.
    PlayKeys.externalizeResources := false,
  )
  .settings(unitReportSettings, testOrderSettings)
  // Play's test kit (play.api.test.Helpers, which web's specs use for FakeRequest and the like) names Selenium's and
  // HtmlUnit's driver classes in its object's initialiser, so they must load; no unit spec drives a browser through
  // them, which NoRealDependenciesInUnitSpecsSpec checks.
  .settings(UnitClasspathGuard.allowing(UnitClasspathGuard.BrowserOrganizations))
  .settings(itReportSettings, itRowSettings, liveSitesSettings)
  .settings(WriteFailureTripwire.settings(IntegrationTest), TreeGuard.settings(IntegrationTest))
  .settings(noApiDocs, heapDumpScript)
  .settings(launcherOptions("web.options"))
  .settings(ImageInputs.deployableSettings)
  .settings(strictEquality)
  .settings(explicitNulls)

// ── End-to-end test module (not deployed) ────────────────────────────────────
//
// The few specs that exercise the full scrape → cache → render contract and so
// need BOTH apps on the classpath: the worker's scrape pipeline (via
// FixtureTestWiring) and the web app's MovieControllerService / FilmSchedule
// transform. Depending on web + worker here means neither app depends on the
// other and no view code has to sink into common. Test-only — `publish / skip`,
// never staged. CI fans its specs out across parallel `e2e` shards (see the
// e2eCorpus/e2eRest aliases below); it ships no deploy
// artifact. Depends on worker's narrow `Fixtures` config, not its full `Test`
// (~320 unrelated specs) — see the Fixtures config comment near IntegrationTest.
lazy val e2e = (project in file("e2e"))
  .dependsOn(web, worker % "test->fixtures", testkit % Test, itkit % Test)
  .settings(
    name := "e2e",
    publish / skip := true,
    libraryDependencies += scalatestPlay % Test,
  )
  .settings(noApiDocs)
  .settings(unitReportSettings, testOrderSettings)
  .settings(WriteFailureTripwire.settings(Test), TreeGuard.settings(Test))

// ── Root aggregator (no sources) ─────────────────────────────────────────────

// ── Code-quality and coupling measures (not deployed) ───────────────────────
//
// The shared ratchets library's Scala module (vendor/ratchets/jvm, byte-equal to a release tag: scripts/ratchets-library),
// compiled and run as this module -- `quality/runMain ratchets.quality.QualityReport ...` (scripts/quality-report, the
// pre-push hook's `sbt` check): method complexity, duplication and length of the deployed modules' src/main, read as
// source text, and the bytecode measures (coupling.sbt) over the build's export (`ratchetsExport`). No production class is
// on its classpath. Its tables are quality/baselines/ (measure-rules.tsv, effect-rules.tsv, port-rules.tsv,
// quality-data-tables.tsv). The library's own specs run on the library's CI, not here.
lazy val quality = (project in file("quality"))
  // the vendored library is not movies' code: no quality compile (project/LintCompile.scala requires WartRemover)
  .disablePlugins(wartremover.WartRemover)
  .settings(
    name := "quality",
    publish / skip := true,
    Compile / unmanagedSourceDirectories += (LocalRootProject / baseDirectory).value / "vendor" / "ratchets" / "jvm" / "src" / "main" / "scala",
    // the framework profiles (measure-rules.tsv `profile` rows)
    Compile / unmanagedResourceDirectories += (LocalRootProject / baseDirectory).value / "vendor" / "ratchets" / "jvm" / "src" / "main" / "resources",
    libraryDependencies ++= Seq(
      scalametaParsers, pmdScala, pmdCore,
      // the list-append rule reads the compiled code typed by the compiler that built it (ratchets.quality.ListAppends)
      "org.scala-lang" %% "scala3-tasty-inspector" % scalaVersion.value),
    // scalameta's parsers are a Scala 2.13 build used from Scala 3 (CrossVersion.for3Use2_13): sbt-explicit-dependencies
    // cannot match the `parsers_2.13` jar (nor trees2 / common2 under it) to the declared `parsers`; PMD's Scala module
    // is loaded by PMD's language registry, never named
    undeclaredCompileDependenciesFilter -= moduleFilter("org.scalameta"),
    unusedCompileDependenciesFilter -= moduleFilter("org.scalameta") | moduleFilter("net.sourceforge.pmd", "pmd-scala_2.13"),
    // the library's sources are compiled under the strictest consumer's flags (vendor/ratchets/jvm/build.sbt); the build's
    // own -Wshadow:all, -Wunused:all and -source:future are movies' code rules, not the library's (its sources are the old syntax)
    scalacOptions --= Seq("-Wshadow:all", "-Wunused:all", LintCompile.SourceFuture),
    // the library's sources compile under -Wvalue-discard and -Wnonunit-statement (v0.58.1): the build's filter that lets
    // a discard of any type but ScanOutcome / ReadOutcome / GuardedWrite pass is movies' own rule, not the library's
    scalacOptions ~= (_.filterNot(_.startsWith("-Wconf:msg=(?s)^(?!.*\\b(ScanOutcome|ReadOutcome|GuardedWrite)"))),
    scalacOptions ++= Seq("-Wunused:explicits", "-Wunused:imports", "-Wunused:locals", "-Wunused:params", "-Wunused:patvars", "-Wunused:privates"),
    // the measures run forked in the repository root (`--root .`), and hold the whole production class graph
    Compile / run / fork := true,
    Compile / run / baseDirectory := (ThisBuild / baseDirectory).value,
    Compile / run / javaOptions ++= Seq("-Xmx6000M", "-Xss4M")
  )
  .settings(noApiDocs)

lazy val root = (project in file("."))
  .aggregate(geodata, base, http, common, identity, ratchetsTestSupport, scrapers, testkit, itkit, repochecks, web, worker, e2e, quality)
  .settings(
    name := "movies",
    publish / skip := true,
  )

// Each unit module's specs run in a forked test JVM, one at a time under the server's JVM slot (two at once on a CI
// runner): project/ForkedTests.scala.
ForkedTests.forkSlots

// One sbt invocation, every module's unit tests, no fail-fast: `all` runs each
// listed task (their forked test JVMs one at a time) and reports all failures
// instead of stopping at the first failing module. `testUnit` is the full local alias; keeping the
// aggregating aliases means new modules join the existing CI jobs rather than
// spawning new ones.
addCommandAlias("testUnit", "; all base/Test/test http/Test/test common/Test/test identity/Test/test scrapers/Test/test testkit/Test/test repochecks/Test/test web/Test/test worker/Test/test ; e2eShared")
// The e2e module MINUS the country-scoped specs. Those install a country's
// TitleRuleSet into the process-global TitleNormalizer, so sharing a JVM with the
// Polish whole-corpus specs (or with each other) silently normalises the wrong
// corpus — see CountryScoped.java. They run one-per-JVM via the convergence* aliases.
addCommandAlias("e2eShared", "e2e/Test/testOnly * -- -l services.movies.CountryScoped")
addCommandAlias("itAll", "all common/IntegrationTest/test identity/IntegrationTest/test web/IntegrationTest/test worker/IntegrationTest/test")
// The live-site canaries `itAll` leaves out (see liveSitesSettings): run with LIVE_SITES=1, as live-sites.yml does.
addCommandAlias("itLive", "worker/IntegrationTest/test")
// `testUnit` is the full local alias. In CI the modules are spread across
// parallel jobs to keep each off the deploy-gating critical path, all under the
// 20-runner cap: `test` runs `testUnitNoE2e` split across rows — `testUnitWorker`
// (the heaviest module, itself split by WORKER_ROW) and `testUnitRest` — `integration-test` runs `itAll` (split by IT_ROW),
// and the `e2e` module is itself FANNED OUT across four parallel shards (each
// tagged heavy spec boots the full ~110s pipeline one or more times, so on one
// runner the module was the long pole). See .github/workflows/ci.yml.
addCommandAlias("testUnitNoE2e", "all base/Test/test http/Test/test common/Test/test identity/Test/test scrapers/Test/test testkit/Test/test repochecks/Test/test web/Test/test worker/Test/test")
addCommandAlias("testUnitWorker", "worker/Test/test")
addCommandAlias("testUnitWorkerAndWeb", "all worker/Test/test web/Test/test scrapers/Test/test repochecks/Test/test")
addCommandAlias("testUnitRest", "all base/Test/test http/Test/test common/Test/test identity/Test/test testkit/Test/test")

// e2e CI shards. The two heavy whole-corpus determinism specs (tagged
// @CorpusReplay) run by name, one per runner; `e2eRest` runs EVERYTHING ELSE in
// the module via tag-exclusion (-l) so a newly-added e2e spec can never be
// silently dropped from CI — see CorpusReplay.java.
//
// ReScrapeIdempotencySpec had a third by-name shard, on the grounds that it was
// the single heaviest spec. It is back in `e2eRest`: that shard ran ~2 min under
// the build's long pole (a WebKit page-test row) with a whole runner to itself,
// and ci.yml is at its 20-runner cap, so the slot buys more as another WebKit
// page-test shard than as a fourth e2e one.
addCommandAlias("e2eCorpus",   "e2e/Test/testOnly services.movies.FilmScheduleEndToEndSpec")
// The take-change counter's own cut-over boot (2026-12-30): in one suite with IdentityCutoverEndToEndSpec's boot it ran
// after it, ~600 of `e2e (rest)`'s ~650 sbt seconds (Main runs 52789878639, 52798445479); `e2e (recorded)`, ~2 min of
// corpus-shape specs, runs it first (probe: scripts/ci/ci-timings --run-id <id>, the `e2e (*)` sbt steps; base:
// 52798445479 e2e (rest) 652 s, e2e (recorded) ~110 s).
addCommandAlias("e2eTakeChanges", "e2e/Test/testOnly services.movies.IdentityCutoverTakeChangesEndToEndSpec")
addCommandAlias("e2eRest",     "e2e/Test/testOnly * -- -l services.movies.CorpusReplay -l services.movies.CountryScoped")

// Per-country convergence legs, one per country, run by `.github/workflows/
// identity-model-convergence.yml` — NOT by ci.yml, which is already at its 20-runner
// cap. They carry @CountryScoped, which `e2eShared` and `e2eRest` both exclude,
// so they never share a JVM with the Polish corpus specs or with each other; the
// dedicated workflow is what guarantees they run at all. Each
// needs a throwaway MONGODB_URI (the corpus round-trips through a real
// `cinema_scrapes`) and its own JVM: each spec installs its country's rules
// into `TitleNormalizer`, which is process-global, so two countries in one JVM
// would overwrite each other's normalisation. Hence no `convergenceAll` alias —
// running them together is exactly the thing that would silently mis-test.
// The SAMPLE: the same claims over the ~100-film sample. No leg runs it (`country-convergence-leg.yml`):
// the sample corpus is a slice of the full one, so beside the full suite it only failed faster. A red
// hermetic leg's auto-bisect replays it per commit (`convergence-bisect.yml`), its suite alone.
//
// The corpus-shape specs (`CorpusShapeSpec`) hold a country's RECORDED corpus — the one the leg has
// restored or recorded into test/resources/fixtures/corpus — to every cinema slot's field shapes and
// every listing's title search; `-z recorded:<cc>` selects that country's tests alone, so the Polish
// fixture boot those specs also cover stays in `e2eRest`. A hermetic leg's takes row runs them at the
// base and the head and a recording's convergence row ahead of its suite, through these aliases.
def corpusShape(codes: String*): String =
  s"e2e/Test/testOnly services.movies.CinemaSlotInvariantsSpec services.movies.SearchQueryMarkersSpec -- -z recorded:${codes.mkString(" -z recorded:")}"
addCommandAlias("corpusShapePoland",  corpusShape("pl"))
addCommandAlias("corpusShapeGermany", corpusShape("de"))
addCommandAlias("corpusShapeUk",      corpusShape("uk"))
addCommandAlias("corpusShapeSpain",   corpusShape("es"))
addCommandAlias("corpusShapeUs",      corpusShape("us"))
// Main's `e2e (recorded)` row: the five countries' corpus-shape tests in one JVM, over the pinned recording's corpora
// (scripts/ci/pinned-corpus.sh fetch, KINOWO_IDENTITY_CORPUS_DIR) -- no checked-in file holds them (none is checked in).
// The worker's ListingKeyCorpusSpec runs in the same row: it sweeps those corpora too, and only there has them.
addCommandAlias("corpusShapeRecorded", s"; ${corpusShape("pl", "de", "uk", "us", "es")} ; worker/testOnly services.movies.ListingKeyCorpusSpec")
addCommandAlias("convergencePolandSample",  "e2e/Test/testOnly services.movies.PolandSampleConvergenceSpec")
addCommandAlias("convergenceGermanySample", "e2e/Test/testOnly services.movies.GermanySampleConvergenceSpec")
addCommandAlias("convergenceUkSample",      "e2e/Test/testOnly services.movies.UnitedKingdomSampleConvergenceSpec")
addCommandAlias("convergenceUsSample",      "e2e/Test/testOnly services.movies.UnitedStatesSampleConvergenceSpec")
addCommandAlias("convergenceSpainSample",   "e2e/Test/testOnly services.movies.SpainSampleConvergenceSpec")
addCommandAlias("convergencePoland",  "e2e/Test/testOnly services.movies.PolandConvergenceSpec")
addCommandAlias("convergenceGermany", "e2e/Test/testOnly services.movies.GermanyConvergenceSpec")
addCommandAlias("convergenceUk",      "e2e/Test/testOnly services.movies.UnitedKingdomConvergenceSpec")
// The UK RECORDING splits the same way, in two rows of its job (`Record scrape fixtures`
// passes both): its three replays were ~6 of the recording's 14 minutes and the longest leg
// of the run (run 37105119296), behind a boot they never touch. The hermetic UK legs keep
// `convergenceUk`, whole — a second row there would be a runner on every push.
addCommandAlias("convergenceUkWithoutOrder", "e2e/Test/testOnly services.movies.UnitedKingdomConvergenceSpec -- -l services.movies.OrderIndependence")
addCommandAlias("convergenceUkOrder",        "e2e/Test/testOnly services.movies.UnitedKingdomConvergenceSpec -- -n services.movies.OrderIndependence")
// The US full leg runs everything EXCEPT the whole-corpus order-independence replay,
// and `convergenceUsOrder` runs only that. Split because the two do not fit in one job:
// the boot is 167 minutes and the three concurrent replays project to ~4h15m, against a
// 315-minute suite step and GitHub's hard 360-minute job cancellation. No other country
// splits in the pipeline lane — Poland's replays cost 287s and Germany's 439s, so theirs stay
// inline there, and every sample leg keeps the ~100-film version of the claim. See `OrderIndependence`.
addCommandAlias("convergenceUs",      "e2e/Test/testOnly services.movies.UnitedStatesConvergenceSpec -- -l services.movies.OrderIndependence")
// The identity lane's US leg, split once more: the next-day test on a boot of its own (`NextDay`).
addCommandAlias("convergenceUsWithoutNextDay", "e2e/Test/testOnly services.movies.UnitedStatesConvergenceSpec -- -l services.movies.OrderIndependence -l services.movies.NextDay")
addCommandAlias("convergenceUsNextDay",        "e2e/Test/testOnly services.movies.UnitedStatesConvergenceSpec -- -n services.movies.NextDay")
addCommandAlias("convergenceUsOrder", "e2e/Test/testOnly services.movies.UnitedStatesConvergenceSpec -- -n services.movies.OrderIndependence")
// The IDENTITY lane splits Germany the same way, for wall clock rather than to fit a job: its
// three replays were ~5 of the slowest row's 11.3 minutes (run 37148209974, three lockstep passes
// behind a ~2-minute boot), which bounded the whole lane. Two rows, one runner more per push.
addCommandAlias("convergenceGermanyWithoutOrder", "e2e/Test/testOnly services.movies.GermanyConvergenceSpec -- -l services.movies.OrderIndependence")
addCommandAlias("convergenceGermanyOrder",        "e2e/Test/testOnly services.movies.GermanyConvergenceSpec -- -n services.movies.OrderIndependence")
// And Poland (2026-11-02): its three replays beside the boot kept the row on all four cores, 8.7-10.6 minutes on hosted
// runners (docs/investigations/2026-11-01-twenty-runners.md section 9). The same two rows of the order passes.
addCommandAlias("convergencePolandWithoutOrder", "e2e/Test/testOnly services.movies.PolandConvergenceSpec -- -l services.movies.OrderIndependence")
addCommandAlias("convergencePolandOrder",        "e2e/Test/testOnly services.movies.PolandConvergenceSpec -- -n services.movies.OrderIndependence")
addCommandAlias("convergenceSpain",    "e2e/Test/testOnly services.movies.SpainConvergenceSpec")
// And Spain (owner, 2026-11-08: "make it the same as the rest"): the same two rows of the order passes.
addCommandAlias("convergenceSpainWithoutOrder", "e2e/Test/testOnly services.movies.SpainConvergenceSpec -- -l services.movies.OrderIndependence")
addCommandAlias("convergenceSpainOrder",        "e2e/Test/testOnly services.movies.SpainConvergenceSpec -- -n services.movies.OrderIndependence")

