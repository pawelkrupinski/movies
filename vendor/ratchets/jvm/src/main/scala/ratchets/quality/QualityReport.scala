package ratchets.quality

import ratchets.config.{MeasureRules, OptInKind, Parallel, ParametersRule}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.Executors

import scala.jdk.CollectionConverters.*

/** The code-quality measures (bin/quality-report; ci.yml's unit row as `sbt qualityRows`): every production source
  * (every `.scala` under `<module>/src/main/scala` of a top-level module, but the `excluded-module` rows') read as
  * text, and the rows bin/quality_ratchet.py holds to quality/baselines/ written out, `kind<TAB>key<TAB>value`. A
  * method's key is `<path>:<Owner.method>` (a second method of one name in one owner `#2`, and so on, in source order),
  * never a line number, so an edit elsewhere in the file leaves the key alone:
  *
  * scanned sources / methods: how many were measured (the ratchet's vacuity floor) limit <kind>: the limit a key
  * without a baseline row may not pass cognitive a method's cognitive complexity, past its limit (MethodMeasures)
  * cyclomatic a method's cyclomatic complexity, past its limit inner-defs the defs nested in a method, past its limit
  * method-lines a method's length in lines, past its limit file-lines a source's length in lines (key: its path), past
  * its limit copies the copies of the clone groups spanning exactly the files `<path>|<path>...` (Clones: PMD CPD),
  * limit 0, so every clone group is a row; limit `clone-tokens` is the shortest clone counted value-class-lambda a
  * lambda that throws ClassCastException on Scala 3.10.1 (ValueClassLambdas), in a main or test source: key
  * `<path>:<line>`, limit 0, no baseline row ever (scanned value-class-sources / value-classes: its vacuity floor)
  * swallowed-error / partial-call / boolean-parameter / parameters the safety rows (SafetyRows, Safety, PartialCalls)
  *
  * scanned test-sources / test-clone-lines / test-clone-tokens the clone measure over the test sources, a row per test
  * file with a clone, its lines inside one (TestClones; limits 0 and 50) string-id a production source's ids declared a
  * bare String, Int or Long (TypedIds; limit 0) json-cursor a production source's hand-written circe cursor walks
  * (hcursor, downField..., HCursor/ACursor types; JsonCursors; limit 0)
  * catch-all / impl-suffix / magic-duration / println / await-unsafe / raw-sql / pool-creation / loop-query a production
  * source's per-source Scala rules (SourceRules; limit 0; scanned source-rule-sources)
  *
  * family a family of implementations past its score limit (Families: an open trait or abstract class and every member,
  * production and test), its score; family-clones / -concepts / -bypass / -over-limit / -drift its smell components
  * (limit 0)
  *
  * optional-boolean a main or test source's `Option[Boolean]` types (OptionalBooleans; limit 0)
  *
  * list-empty a main or test source's empty Lists not written `Nil` (ListEmpties; limit 0; scanned list-empty-sources)
  * suppress-warnings a main or test source's `@SuppressWarnings` and `@nowarn` annotations (WarningSuppressions; limit 0;
  * scanned suppress-warnings-sources)
  * list-append a source's appends to a List, read from the compiled code of the modules `--tasty-inputs` lists
  * (ListAppends; limit 0; scanned list-append-tasty-files)
  * log-interpolated-throwable a source's scala-logging calls whose message interpolates a Throwable (`logger.error(s"x:
  * $e")` logs `x: {}`), read from the same compiled code (LogThrowables; limit 0; scanned
  * log-interpolated-throwable-tasty-files)
  *
  * mixed / clock-reads / repeat-reads a method deciding and doing IO, a call chain reading the clock or one source
  * twice (MixedMethods, over `--effects`, `sbt effectSites`' sites; limits 0, 1, 1); effect a source touching the
  * clock, a process or the environment outside an adapter (EffectTouches, over `--touches`; limit 0)
  *
  * OPT-IN (off unless the consumer asks; with none, the rows above alone): data-table / not-data-table a declared
  * data table (DataTables, quality/baselines/quality-data-tables.tsv) read as data, its lines, left out of method-lines
  * and of its source's file-lines; one that is no data, the line where it stops being data (0: not found); hand-json a
  * source's JSON read by hand (HandJson, when a profile names `json-lookup` rows: `play-json`; limit 0);
  * port-bare-impl / private-transport / port-subclass-client a port's chain broken (PortDecorators, the `port` rows of
  * quality/baselines/port-rules.tsv; limit 0); construction-io a type reaching IO while
  * it is built (ConstructionIo, over `--construction`, `EffectSites`' third output; limit 0); hand-release a main or
  * test source's `finally` blocks releasing a value their own method bound (HandReleases, the measure rules' `opt-in`
  * row; limit 0; scanned hand-release-sources); implicit-use a main or test source's implicit parameters, context bounds,
  * Ordering givens, conversions, context functions and implicit classes (ImplicitUses, the measure rules' `opt-in` row;
  * limit 0; scanned implicit-use-sources); mutable-sink a main source's parameters a method reports into instead of
  * returning, read from the compiled code (MutableSinks, the measure rules' `opt-in` row; limit 0; scanned
  * mutable-sink-tasty-files); pass-through-*, object-state and mutable-signature (PassThroughs, MutableStates; `opt-in`; limit 0)
  *
  * ratchets.quality.QualityReport --root <repository> --rows <out> --tasty-inputs <in> --effects <in> --touches
  * <in> [--construction <in>] [--collaborators <in>] [--report <markdown out>] [--files <out>] [--explain <out>]
  *
  * `--collaborators` is the coupling measure's collaborators table (`type<TAB>data|collaborator` rows): required
  * when the measure rules' `parameters-rule` is `collaborators` (the data types the parameters count reads), refused
  * without it ([[ParametersRule]]). The measure rules' `test-method-lines` row adds the `test-method-lines` rows
  * (TestClones.longMethods), `test-tree` rows the test trees beside `src/test/scala` all the test measures read.
  *
  * `--explain` writes one line for each safety finding, test clone copy, string id, empty List, List append, interpolated log Throwable and json
  * cursor walk (SafetyRows, TestClones, TypedIds, ListEmpties, ListAppends, LogThrowables and JsonCursors `explained`), what
  * bin/ratchet-explain reads.
  *
  * `--files` writes every production source as `path<TAB>lines<TAB>cognitive` (its methods' summed cognitive
  * complexity), what bin/hotspots ranks by churn.
  */
object QualityReport {

  /** Each measured kind of a method, and its limit (the playbook's first limits, 2026-11-20; cognitive lowered 15 -> 10
    * on 2026-12-10, to the earlier tool's).
    */
  val MethodLimits: Seq[(String, Int)] =
    Seq("cognitive" -> 10, "cyclomatic" -> 10, "inner-defs" -> 2, "method-lines" -> 50)

  /** Each measured kind of a source, and its limit (lowered 800 -> 500 on 2026-12-10, to the earlier tool's). */
  val FileLimits: Seq[(String, Int)] = Seq("file-lines" -> 500)

  /** A production source: its path from the repository root, and its text. */
  final case class SourceFile(path: String, text: String) {
    def lineCount: Int = text.linesIterator.size
  }

  /** One measured method of a source, keyed. */
  final case class Measured(key: String, method: MethodMeasures.Method)

  /** The consumer's measure rules (quality/baselines/measure-rules.tsv); none when the repository has no such table. */
  def measureRules(root: java.nio.file.Path): MeasureRules = {
    val table = root.resolve("quality/baselines/measure-rules.tsv")
    if (Files.exists(table)) MeasureRules.parse(Files.readAllLines(table).asScala.toSeq) else MeasureRules.Empty
  }

  /** The data type names the `collaborators` parameters rule reads: the simple names the `--collaborators` table records
    * as data, none of that name a collaborator. None under the default rule; a table given with no such rule, or the
    * rule with no table, is an error (a measure silently off is a hole in the ratchet).
    */
  def parameterDataTypes(rules: MeasureRules, table: Option[Path]): Option[Set[String]] =
    (rules.parametersRule, table) match {
      case (ParametersRule.Dependencies, None)         => None
      case (ParametersRule.Dependencies, Some(_))      =>
        throw new IllegalArgumentException("quality: `--collaborators` is read by the `collaborators` parameters rule only")
      case (ParametersRule.Collaborators, None)        =>
        throw new IllegalArgumentException("quality: the `collaborators` parameters rule needs `--collaborators <in>`")
      case (ParametersRule.Collaborators, Some(table)) =>
        val verdicts = Files.readAllLines(table).asScala.toSeq.filterNot(_.startsWith("#")).map(_.split('\t')).collect {
          case Array(name, verdict) => name.substring(name.lastIndexOf('.') + 1) -> verdict
        }
        Some(verdicts.groupBy(_._1).collect { case (name, all) if all.forall(_._2 == "data") => name }.toSet)
    }

  private val Usage =
    "ratchets.quality.QualityReport --root <repository> --rows <out> --tasty-inputs <in> --effects <in> --touches <in> [--construction <in>] [--collaborators <in>] [--report <markdown out>] [--files <out>] [--explain <out>]"

  /** The `--key value` pairs of a command line; refuses (IllegalArgumentException, `usage`) an odd count or a missing `required` key. */
  private[quality] def options(args: Array[String], required: Seq[String], usage: String): Map[String, String] = {
    val pairs = args.grouped(2).collect { case Array(key, value) => key -> value }.toMap
    if (args.length % 2 != 0 || !required.forall(pairs.contains)) throw new IllegalArgumentException(usage)
    pairs
  }

  def main(args: Array[String]): Unit = {
    val options = this.options(args, Seq("--root", "--rows", "--tasty-inputs", "--effects", "--touches"), Usage)
    val started = System.nanoTime
    val run = new Run(options)
    write(options("--rows"), run.rows)
    options.get("--explain").foreach(write(_, run.explained))
    options.get("--report").foreach(write(_, run.report))
    options.get("--files").foreach(write(_, files(run.sources, run.measured)))
    println((run.summary((System.nanoTime - started) / 1000000) +: FamilyReport.pastLines(run.families, Families.Limits.Default)).mkString("\n"))
  }

  /** A measure's result, or a failed run naming the sources it could not read (a source left out would be a hole in the ratchet). */
  private[quality] def readOrFail[A](measure: String, result: Either[Seq[String], A]): A =
    result.fold(
      unread =>
        throw new IllegalStateException(s"quality: $measure cannot read ${unread.size} source(s):\n${unread.mkString("\n")}"),
      identity)

  /** CPD is one thread a run and the measure's longest part: the production and the test clone runs go beside the
    * (parallel) parse, and the families' test sources are read beside it too, their production trees reused from it.
    */
  private def measureBesideCpd(
      sources: Seq[SourceFile],
      testSources: Seq[SourceFile],
      rules: MeasureRules,
      dataTypes: Option[Set[String]])
      : (Measurement, Seq[Clones.Group], (Seq[Clones.Group], Long), (Seq[Families.Health], Seq[String])) = {
    val cpd = Executors.newFixedThreadPool(3)
    try {
      val clones = cpd.submit(() => Clones.of(sources.map(s => s.path -> s.text)))
      val testClones = cpd.submit { () =>
        val testStarted = System.nanoTime
        (TestClones.groups(testSources.map(s => s.path -> s.text)), (System.nanoTime - testStarted) / 1000000)
      }
      val familyTests = cpd.submit(() => FamilyMeasure.testRead(testSources, rules.knowledge.sql))
      val all = measureAll(sources, rules, dataTypes)
      (
        all,
        clones.get(),
        testClones.get(),
        FamilyMeasure.measureWith(FamilyMeasure.productionRead(sources, all.trees, rules.knowledge.sql) ++ familyTests.get()))
    } finally cpd.shutdown()
  }

  /** `work` started on a thread of its own, which ends with it; the result waits for it. */
  private def beside[A](work: => A): () => A = {
    val pool = Executors.newSingleThreadExecutor()
    val started = pool.submit(() => work)
    pool.shutdown()
    () => started.get()
  }

  /** One run's measurements, each read once, in the order the report depends on them (the quality rows read the effect
    * sites `--effects` and `--touches` name), and the rows, explanation, report and summary written from them.
    */
  final private class Run(options: Map[String, String]) {
    private val root = Paths.get(options("--root"))
    private val rules = measureRules(root)
    private val dataTypes = parameterDataTypes(rules, options.get("--collaborators").map(Paths.get(_)))
    val sources: Seq[SourceFile] = productionSources(root, rules)
    private val testSources = TestClones.testSources(root, rules)
    private val modules = TastyRules.parseModules(Files.readAllLines(Paths.get(options("--tasty-inputs"))).asScala.toSeq)
    // the compiled code's reading is the longest part: it goes beside every measure of the source text, which none reads
    private val tastyReading = beside(TastyRules.read(root, modules))
    private lazy val tasty = tastyReading().heldOver(rules.optIns, sources.map(_.path).toSet, rules.mutableAllowed)
    private val (parsed, groups, (testGroups, testCloneMillis), (familyHealth, familiesUnread)) =
      measureBesideCpd(sources, testSources, rules, dataTypes)
    // the source text counts every `x.get`: the compiled code drops the lookups passed on eta-expanded
    private lazy val measurement = parsed.copy(partialCalls = tasty.partialGets.filter(parsed.partialCalls))
    val families: Seq[Families.Health] = readOrFail("families", Either.cond(familiesUnread.isEmpty, familyHealth, familiesUnread))
    private val familyLimits = Families.Limits.Default
    private val pointMarkers = readOrFail("point markers", PointMarkers.of(testSources.map(s => s.path -> s.text)))
    val measured: Map[String, Seq[Measured]] = parsed.methods
    private val effects =
      EffectMeasures.of(root, sources, measured, Paths.get(options("--effects")), Paths.get(options("--touches")))
    private val testMethods = rules.testMethodLines.map { limit =>
      limit -> TestClones.longMethods(
        Parallel.map(testSources)(s => s.path -> MethodMeasures.parse(s.path, s.text)),
        limit,
        rules)
    }
    private val everySource = allSources(root)
    private val valueClassLambdas = ValueClassLambdas.of(everySource.map(s => s.path -> s.text))
    private val listEmpties = ListEmpties.of(everySource.map(s => s.path -> s.text))
    private val suppressions = WarningSuppressions.of(everySource.map(s => s.path -> s.text))
    private val optionalBooleans = OptionalBooleans.of(everySource.map(s => s.path -> s.text))
    private val handReleases = Option.when(rules.optIns(OptInKind.HandRelease))(HandReleases.of(everySource.map(s => s.path -> s.text)))
    private val implicitUses = Option.when(rules.optIns(OptInKind.ImplicitUse))(
      ImplicitUses.of(everySource.map(s => s.path -> s.text), rules.implicitAllowed))
    private val ports = PortDecorators.declared(root)
    private val portLinks = PortDecorators.measure(if (ports.isEmpty) Nil else PortDecorators.sources(root, rules), ports)
    private val construction =
      options.get("--construction").map(sites => ConstructionIo.sites(Files.readAllLines(Paths.get(sites)).asScala.toSeq))
    private val sourceRules = SourceRules.of(
      parsed.trees,
      SourceRules.Adapters.of(
        Files.readAllLines(root.resolve(EffectMeasures.RulesTable)).asScala.toSeq,
        parsed.trees.keys))
    def rows: Seq[String] =
      QualityReport.rows(sources, measured, dataTables(sources, DataTables.declared(root))) ++ cloneRows(groups) ++
        valueClassRows(valueClassLambdas) ++ SafetyRows.rows(measurement) ++
        TestClones.rows(testSources.size, testGroups) ++ TypedIds.rows(measurement.stringIds) ++
        ListEmpties.rows(everySource.size, listEmpties) ++
        WarningSuppressions.rows(everySource.size, suppressions) ++ tasty.rows ++
        JsonCursors.rows(measurement.jsonCursors) ++ SourceRules.rows(sources.size, sourceRules) ++ Families.rows(families, familyLimits) ++
        PointMarkers.rows(pointMarkers) ++ OptionalBooleans.rows(optionalBooleans) ++ effects.rows ++
        HandJson.rows(measurement.handJson, rules.knowledge.json) ++
        (if (ports.isEmpty) Nil else PortDecorators.rows(portLinks)) ++
        construction.toSeq.flatMap(ConstructionIo.rows) ++
        handReleases.toSeq.flatMap(SourceHits.flooredRows(HandReleases.Kind, everySource.size, _)) ++
        implicitUses.toSeq.flatMap(found => SourceHits.flooredRows(ImplicitUses.Kind, everySource.size, found.map(_.hit))) ++
        testMethods.toSeq.flatMap(TestClones.lengthRows)

    /** One line for each safety finding, test clone copy, string id, empty List, List append and json cursor walk. */
    def explained: Seq[String] =
      SafetyRows.explained(measurement) ++ TestClones.explained(testGroups) ++
        TypedIds.explained(measurement.stringIds) ++ ListEmpties.explained(listEmpties) ++
        WarningSuppressions.explained(suppressions) ++
        tasty.explained ++ JsonCursors.explained(measurement.jsonCursors) ++
        SourceRules.explained(sourceRules) ++
        FamilyReport.explained(families, familyLimits) ++ PointMarkers.explained(pointMarkers) ++
        OptionalBooleans.explained(optionalBooleans) ++ effects.explained ++ HandJson.explained(measurement.handJson) ++
        PortDecorators.explained(portLinks) ++ construction.toSeq.flatMap(ConstructionIo.explained) ++
        handReleases.toSeq.flatMap(HandReleases.explained) ++ implicitUses.toSeq.flatMap(ImplicitUses.explained)

    def report: Seq[String] =
      QualityReport.report(sources, measured) ++ cloneReport(groups) ++ TestClones.report(testGroups) ++
        FamilyReport.report(families, familyLimits, FamilyReport.Shown) ++ effects.report ++
        construction.toSeq.flatMap(ConstructionIo.report) ++
        testMethods.toSeq.flatMap(TestClones.longMethodReport) ++ tasty.report

    def summary(elapsedMillis: Long): String =
      s"quality: ${sources.size} sources, ${measured.values.map(_.size).sum} methods, ${groups.size} clone groups, " +
        s"${testSources.size} test sources, ${testGroups.size} test clone groups ($testCloneMillis ms), " +
        s"${valueClassLambdas.hits.size} value-class lambdas in ${valueClassLambdas.sources} sources, " +
        s"${listEmpties.size} empty Lists, ${tasty.summary}, " +
        s"${Families.ranked(families, familyLimits).size} families, ${Families.past(families, familyLimits).size} " +
        s"past ${familyLimits.score}, $elapsedMillis ms"
  }

  /** Every production Scala source under `root`, sorted by path. */
  def productionSources(root: Path, rules: MeasureRules): Seq[SourceFile] =
    productionFiles(root, topLevel(root), rules).map(read(root, _)).sortBy(_.path)

  /** The entries of `root` itself: its modules' directories and the files beside them. */
  def topLevel(root: Path): List[Path] = {
    val listed = Files.list(root)
    try listed.iterator.asScala.toList
    finally listed.close()
  }

  /** Every production Scala file of the `modules` (entries of `root`), unread. */
  def productionFiles(root: Path, modules: Seq[Path], rules: MeasureRules): Seq[Path] =
    modules
      .map(_.resolve("src").resolve("main").resolve("scala"))
      .filter(Files.isDirectory(_))
      .filterNot(main => rules.excludedModules.contains(root.relativize(main).getName(0).toString))
      .flatMap(scalaFiles)

  /** The source at `file`, its path made relative to `root`. */
  def read(root: Path, file: Path): SourceFile =
    SourceFile(root.relativize(file).toString, new String(Files.readAllBytes(file), StandardCharsets.UTF_8))

  /** The main and test sources of every top-level module; the value-class check reads all of them. */
  def allSources(root: Path): Seq[SourceFile] = {
    topLevel(root)
      .map(_.resolve("src"))
      .filter(Files.isDirectory(_))
      .flatMap(scalaFiles)
      .map(p => SourceFile(root.relativize(p).toString, new String(Files.readAllBytes(p), StandardCharsets.UTF_8)))
      .sortBy(_.path)
  }

  /** The vacuity floors' counts, then a row per source line holding a crashing lambda (its count on that line). */
  def valueClassRows(result: ValueClassLambdas.Result): Seq[String] =
    Seq(
      s"scanned\tvalue-class-sources\t${result.sources}",
      s"scanned\tvalue-classes\t${result.declarations.valueClasses}",
      "limit\tvalue-class-lambda\t0"
    ) ++ result.hits
      .groupBy(h => s"${h.path}:${h.line}")
      .toSeq
      .sortBy(_._1)
      .map((key, hits) => s"value-class-lambda\t$key\t${hits.size}")

  /** Every `.scala` file under `directory`. */
  def scalaFiles(directory: Path): List[Path] = filesEnding(directory, ".scala")

  /** Every regular file under `directory` whose name ends with `suffix`. */
  private[quality] def filesEnding(directory: Path, suffix: String): List[Path] = {
    val walk = Files.walk(directory)
    try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(suffix)).toList
    finally walk.close()
  }

  /** What one parse of every source measures: each source's methods (keyed), constructors (keyed `<Owner.Class>.this`)
    * and partial calls.
    */
  final case class Measurement(
      methods: Map[String, Seq[Measured]],
      constructors: Map[String, Seq[(String, Safety.Constructor)]],
      partialCalls: Map[String, Seq[Safety.Finding]],
      stringIds: Map[String, Seq[Safety.Finding]],
      jsonCursors: Map[String, Seq[Safety.Finding]],
      trees: Map[String, scala.meta.Source],
      handJson: Map[String, Seq[Safety.Finding]] = Map.empty
  )

  /** Each source's methods, keyed; a source scalameta cannot parse fails the measure, naming it (a source left out
    * would be a hole in the ratchet).
    */
  def measure(sources: Seq[SourceFile], rules: MeasureRules = MeasureRules.Empty): Map[String, Seq[Measured]] =
    measureAll(sources, rules).methods

  /** Every source parsed once, and measured; the partial calls read against the names all of the sources declare. */
  def measureAll(
      sources: Seq[SourceFile],
      rules: MeasureRules = MeasureRules.Empty,
      dataTypes: Option[Set[String]] = None): Measurement = {
    val parsed = Parallel.map(sources)(s => s.path -> MethodMeasures.parse(s.path, s.text))
    val trees = MethodMeasures.treesOrFail("quality", parsed)
    val declared = PartialCalls.declaredNames(trees.map(_._2))
    val data = dataTypes.map(known => known ++ trees.flatMap((_, tree) => Safety.dataAliases(tree, known)))
    val measured = Parallel.map(trees) { (path, tree) =>
      path -> (
        keyed(path, MethodMeasures.methods(tree, rules.knowledge.sql)),
        keyedConstructors(path, Safety.constructors(tree, data)),
        PartialCalls.of(tree, declared, rules),
        TypedIds.of(path, tree, rules),
        JsonCursors.of(tree),
        HandJson.of(tree, rules.knowledge.json)
      )
    }
    Measurement(
      measured.map((path, each) => path -> each._1).toMap,
      measured.map((path, each) => path -> each._2).toMap,
      measured.map((path, each) => path -> each._3).toMap,
      measured.map((path, each) => path -> each._4).toMap,
      measured.map((path, each) => path -> each._5).toMap,
      trees.toMap,
      measured.map((path, each) => path -> each._6).toMap
    )
  }

  /** `<path>:<Owner.Class>.this`, a class's second constructor `#2`, ... in source order. */
  def keyedConstructors(path: String, constructors: Seq[Safety.Constructor]): Seq[(String, Safety.Constructor)] =
    constructors
      .groupBy(_.owner)
      .toSeq
      .flatMap((owner, all) =>
        all.sortBy(_.line).zipWithIndex.map((c, i) => s"$path:$owner.this${if (i == 0) "" else s"#${i + 1}"}" -> c))
      .sortBy(_._2.line)

  /** `<path>:<Owner.method>`, a repeated name `#2`, `#3`, ... in source order. */
  def keyed(path: String, methods: Seq[MethodMeasures.Method]): Seq[Measured] = {
    val seen = scala.collection.mutable.Map.empty[String, Int].withDefaultValue(0)
    methods.map { m =>
      seen(m.qualifiedName) += 1
      val ordinal = seen(m.qualifiedName)
      Measured(s"$path:${m.qualifiedName}${if (ordinal == 1) "" else s"#$ordinal"}", m)
    }
  }

  /** What each of [[MethodLimits]]' kinds measures of a method. */
  private val MethodValues: Map[String, MethodMeasures.Method => Int] = Map(
    "cognitive"    -> (_.cognitive),
    "cyclomatic"   -> (_.cyclomatic),
    "inner-defs"   -> (_.innerDefs),
    "method-lines" -> (_.lines)
  )

  private def valueOf(kind: String, m: MethodMeasures.Method): Int = MethodValues(kind)(m)

  /** The scanned counts and the limit rows, then every method past a limit, then every source past one. */
  def rows(
      sources: Seq[SourceFile],
      measured: Map[String, Seq[Measured]],
      tables: Seq[DataTables.Verdict] = Nil): Seq[String] = {
    val all = measured.values.flatten.toSeq
    val data = tables.filter(_.isData).map(_.key).toSet
    val limited = all.filterNot(m => data(m.key))
    Seq(s"scanned\tsources\t${sources.size}", s"scanned\tmethods\t${all.size}") ++
      (MethodLimits ++ FileLimits).map((kind, limit) => s"limit\t$kind\t$limit") ++
      MethodLimits.flatMap((kind, limit) => past(kind, limit, limited.map(m => m.key -> valueOf(kind, m.method)))) ++
      FileLimits.flatMap((kind, limit) => past(kind, limit, sources.map(s => s.path -> countedLines(s, tables)))) ++
      tables
        .sortBy(_.key)
        .map(t =>
          if (t.isData) s"data-table\t${t.key}\t${t.lines}" else s"not-data-table\t${t.key}\t${t.offence.getOrElse(0)}")
  }

  /** A source's lines, less the lines of its declared data tables read as data ([[DataTables]]). */
  private def countedLines(source: SourceFile, tables: Seq[DataTables.Verdict]): Int =
    source.lineCount - tables.filter(t => t.isData && t.key.startsWith(s"${source.path}:")).map(_.lines).sum

  /** Each declared data table's verdict, read from its source; a key naming no production source is not found. */
  def dataTables(sources: Seq[SourceFile], declared: Set[String]): Seq[DataTables.Verdict] = {
    val read = sources.flatMap(s => DataTables.of(s.path, s.text, declared))
    read ++ (declared -- read.map(_.key)).toSeq.sorted.map(DataTables.Verdict(_, 0, 0, None, DataTables.Presence.Missing))
  }

  /** Every source, `path<TAB>lines<TAB>cognitive`: its lines and its methods' summed cognitive complexity
    * (bin/hotspots).
    */
  def files(sources: Seq[SourceFile], measured: Map[String, Seq[Measured]]): Seq[String] =
    sources.map { s =>
      val cognitive = measured(s.path).map(_.method.cognitive).sum
      s"${s.path}\t${s.lineCount}\t$cognitive"
    }

  /** The clone rows: the limits (none allowed without a row; the shortest clone counted), and one row per file set. */
  def cloneRows(groups: Seq[Clones.Group]): Seq[String] =
    Seq("limit\tcopies\t0", s"limit\tclone-tokens\t${Clones.MinimumTokens}") ++
      Clones.rows(groups).map((files, copies) => s"copies\t$files\t$copies")

  /** Every clone group, largest first. */
  def cloneReport(groups: Seq[Clones.Group]): Seq[String] =
    Seq(
      "",
      "## Duplication",
      "",
      s"${groups.size} clone groups of ${Clones.MinimumTokens} tokens or more (PMD CPD).",
      "",
      "| tokens | lines | copies |",
      "|---|---|---|"
    ) ++
      groups.map { g =>
        val copies = g.copies.map(c => s"`${c.path}:${c.startLine}-${c.endLine}`").mkString(" ")
        s"| ${g.tokens} | ${g.lines} | $copies |"
      }

  private def past(kind: String, limit: Int, values: Seq[(String, Int)]): Seq[String] =
    values.filter(_._2 > limit).sortBy(_._1).map((key, value) => s"$kind\t$key\t$value")

  /** The counts over each limit, the twenty worst methods by cognitive complexity, and the ten longest sources. */
  def report(sources: Seq[SourceFile], measured: Map[String, Seq[Measured]]): Seq[String] = {
    val all = measured.values.flatten.toSeq
    val overMethodLimits = MethodLimits.map { (kind, limit) =>
      s"| $kind | $limit | ${all.count(m => valueOf(kind, m.method) > limit)} methods |"
    }
    val overFileLimits =
      FileLimits.map((kind, limit) => s"| $kind | $limit | ${sources.count(_.lineCount > limit)} sources |")
    val worstMethods = all.sortBy(m => (-m.method.cognitive, m.key)).take(20).map { m =>
      s"| `${m.key}` | ${m.method.cognitive} | ${m.method.cyclomatic} | ${m.method.innerDefs} | ${m.method.lines} |"
    }
    val longestSources =
      sources.sortBy(s => (-s.lineCount, s.path)).take(10).map(s => s"| `${s.path}` | ${s.lineCount} |")
    Seq(
      "## Method complexity and length",
      "",
      s"${all.size} methods in ${measured.size} production sources.",
      "",
      "| measure | limit | over it |",
      "|---|---|---|"
    ) ++ overMethodLimits ++ overFileLimits ++
      Seq("", "| method | cognitive | cyclomatic | inner defs | lines |", "|---|---|---|---|---|") ++ worstMethods ++
      Seq("", "| source | lines |", "|---|---|") ++ longestSources
  }

  private[quality] def write(path: String, lines: Seq[String]): Unit = {
    val target = Paths.get(path)
    Option(target.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
    val _ = Files.write(target, lines.mkString("", "\n", "\n").getBytes(StandardCharsets.UTF_8))
  }
}
