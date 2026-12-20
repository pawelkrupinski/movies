package quality

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.Executors

import scala.jdk.CollectionConverters.*

/**
 * THE CODE-QUALITY MEASURES (scripts/quality-report; the pre-push hook's `sbt` check): every deployed module's
 * production source (every `.scala` under `<module>/src/main`) read as text, and the rows scripts/ci/quality_ratchet.py holds to
 * their baselines written out -- `kind<TAB>key<TAB>value`, a method's key `<path>:<Owner.method>` (a second method of
 * one name in a file `#2`, and so on, in source order):
 *
 *   limit       <kind>, the limit a row-less key may not pass
 *   cognitive   a method's cognitive complexity, past its limit (MethodMeasures)
 *   cyclomatic  a method's cyclomatic complexity, past its limit
 *   inner-defs  the defs nested in a method, past its limit
 *   method-lines a method's length in lines, past its limit
 *   file-lines  a source's length in lines (key: its path), past its limit
 *   data-table  a declared data table (DataTables, test/resources/quality-data-tables.tsv) read as data: its lines,
 *               which no method row and no file-lines row counts
 *   not-data-table a declared table that is no data: the line where it stops being data (0: no such member val)
 *   copies      the copies of the clone groups spanning exactly the files `<path>|<path>...` (Clones: PMD CPD, 50
 *               tokens or more), limit 0 -- every clone group is a row; limit `clone-tokens` the shortest clone counted
 *               (a measure counting only longer ones would hide clones: the ratchet holds it like any limit)
 *   test-copies the same measure over the Scala TEST code (TestClones: `<module>/src/{test,it,page}/scala`, testkit, itkit),
 *               limit 0, a row `<path>|<path>...` a file set (one path: a group inside one file)
 *
 *   mixed       a method performing an effect and deciding (MixedMethods: `--effects`, `sbt effectSites`' output), its
 *               cyclomatic complexity; limit 0 -- every mixed method is a row
 *   clock-reads a method reading the wall clock on two lines or more (MixedMethods.clockReads, the same sites), how
 *               many; limit 1 -- a unit of work reads the time once (CLAUDE.md, "Read once"); `// reread: <why>` marks a deliberate one
 *   repeat-reads a call chain reading one source (an adapter's read entry point) on two source lines or more
 *               (MixedMethods.repeatReads), how many reads repeat; limit 1 -- `// reread: <why>` marks a deliberate one
 *   construction-io a type reaching IO while it is built (ConstructionIo: `--construction`, `sbt effectSites`' second
 *               output), its sites; limit 0 -- CLAUDE.md, "No IO at construction"
 *
 *   swallowed-error / partial-call / boolean-parameter / parameters  the safety rows (SafetyRows, Safety)
 *   list-empty / list-append  a source's `List.empty` and appends to a List (ListIdioms: EVERY Scala source, tests and
 *               project/ too), limit 0
 *   value-class-lambda  a source's lambdas over a value class that the compiler eta-reduces into a ClassCastException
 *               (ValueClassLambdas: EVERY Scala source), limit 0
 *   point-marker  a test source's misplaced `thePoint { }` markers (PointMarkers: every test source), limit 0, no row ever;
 *               a marker is optional, an unmarked test is no finding
 *   string-id   a source's ids declared a bare String / Int / Long (TypedIds), limit 0
 *   hand-json   a source's JSON read by hand -- lookups, node matches, raw decodes, kept parses (HandJson), limit 0
 *   port-bare-impl / private-transport / port-subclass-client  a source's links of a registered port's chain that bypass its
 *               forwarding base, its transports built by hand, its clients subclassing it (PortDecorators: production, test,
 *               it, fixtures and the kits), limit 0
 *   family      every family of implementations (Families: every module's production and test Scala; `family-score` the
 *               work list's line, no longer the row's), its score; `family-clones` / `-concepts` / `-bypass` / `-over-limit` / `-drift` its smell components, limit 0
 *
 *   quality.QualityReport --root <repository> --rows <out> [--files <out>] [--report <markdown out>]
 *                         [--effects <effect sites> [--mixed <ranked out>] [--explain <out>]] [--construction <construction sites>]
 *
 * `--files` writes one line a source -- `path<TAB>lines<TAB>cognitive` (its methods' sum) -- for scripts/hotspots;
 * `--report` the counts over each limit, the worst methods, the longest sources and every clone group; `--explain` why each
 * mixed, clock-reads, repeat-reads and construction-io row counts (MixedMethods.explained, ConstructionIo.explained:
 * scripts/ratchet-explain reads it).
 */
object QualityReport {

  /** The deployed modules: what ships (testkit, itkit, repochecks, e2e and this module are test or tool code). */
  val ProductionModules: Seq[String] = Seq("geodata", "base", "http", "common", "identity", "scrapers", "worker", "web")

  /** Each measured kind of a method, and its limit (CLAUDE.md, "Code quality ratchets"). */
  val MethodLimits: Seq[(String, Int)] = Seq("cognitive" -> 10, "cyclomatic" -> 10, "inner-defs" -> 2, "method-lines" -> 50)

  /** Each measured kind of a source, and its limit. */
  val FileLimits: Seq[(String, Int)] = Seq("file-lines" -> 500)

  /** A production source: its path from the repository root, and its text. */
  final case class SourceFile(path: String, text: String)

  /** One measured method of a source, keyed. */
  final case class Measured(key: String, method: MethodMeasures.Method)

  def main(args: Array[String]): Unit = {
    val options = args.grouped(2).collect { case Array(k, v) => k -> v }.toMap
    require(args.length % 2 == 0 && options.contains("--root") && options.contains("--rows"),
      "quality.QualityReport --root <repository> --rows <out> [--files <out>] [--report <markdown out>] [--effects <sites> [--mixed <out>] [--explain <out>]] [--construction <sites>]")
    val started = System.nanoTime
    val root    = Paths.get(options("--root"))
    val sources = productionSources(root)
    val tables  = dataTables(sources, DataTables.declared(root))
    // CPD is one thread and the measure's longest part: it runs beside the (parallel) parse, the test code's own CPD beside it
    val cpd = Executors.newFixedThreadPool(5)
    val familyLimits = Families.Limits.of(linesOf(root.resolve("test/resources/design-rules.tsv")))
    val (measurement, groups, testGroups, (listIdioms, valueClassLambdas), ports, (families, _), longTests, points) =
      try {
        val clones     = cpd.submit(() => Clones.of(sources.map(s => s.path -> s.text)))
        val testClones = cpd.submit(() => Clones.of(TestClones.testSources(root).map(s => s.path -> s.text)))
        // every Scala source parsed once, for the list idioms and the value-class lambdas
        val lists      = cpd.submit { () =>
          val trees = ListIdioms.parseAll(ListIdioms.sources(root))
          (ListIdioms.measureParsed(trees), ValueClassLambdas.of(trees))
        }
        val portLinks  = cpd.submit(() => PortDecorators.measure(PortDecorators.sources(root),
          PortDecorators.registry(linesOf(root.resolve("test/resources/design-rules.tsv")))))
        // the test sources are parsed beside the production parse, once: their trees serve the families and the test lengths
        val testTrees = cpd.submit(() => Families.parseAll(Families.testSources(root)))
        val all = measureAll(sources, dataTypes(root))
        val tests = testTrees.get()
        (all, clones.get(), testClones.get(), lists.get(), portLinks.get(),
          Families.measureWith(Families.productionRead(sources, all.trees), Families.readParsed(tests)),
          TestClones.longMethods(tests.map { case (source, tree) => source.path -> tree }),
          tests.collect { case (source, Right(tree)) => source.path -> PointMarkers.of(tree) })
      } finally cpd.shutdown()
    val measured = measurement.methods
    val mixed = options.get("--effects").map(effects => mixedOf(root, measured, effects))
    val rereads = sources.flatMap(s => MixedMethods.rereadLines(s.path, s.text)).toSet
    val clockReads = options.get("--effects").map(effects => MixedMethods.clockReadChains(measured, effectSites(effects), rereads))
    val repeatReads = options.get("--effects").map(effects => MixedMethods.repeatReadChains(measured, effectSites(effects), rereads))
    val construction = options.get("--construction").map(built => ConstructionIo.sites(linesOf(Paths.get(built))))
    write(options("--rows"), rows(sources, measured, tables) ++ cloneRows(groups) ++ TestClones.cloneRows(testGroups) ++ TestClones.lengthRows(longTests) ++ mixed.toSeq.flatMap { case (ms, _) => MixedMethods.rows(ms) } ++
      clockReads.toSeq.flatMap(c => MixedMethods.clockReadRows(c.map(_.row))) ++ repeatReads.toSeq.flatMap(r => MixedMethods.repeatReadRows(r.map(_.row))) ++
      SafetyRows.rows(measurement) ++ ListIdioms.rows(listIdioms) ++ ValueClassLambdas.rows(valueClassLambdas) ++ PointMarkers.rows(points) ++ TypedIds.rows(measurement.stringIds) ++ HandJson.rows(measurement.handJson) ++
      PortDecorators.rows(ports) ++ construction.toSeq.flatMap(ConstructionIo.rows) ++ Families.rows(families, familyLimits))
    options.get("--files").foreach(write(_, fileLines(sources, measured)))
    options.get("--report").foreach(write(_, report(sources, measured, tables) ++ cloneReport(groups) ++ TestClones.report(testGroups) ++ TestClones.longMethodReport(longTests) ++
      mixed.toSeq.flatMap { case (ms, limit) => MixedMethods.report(ms, limit) } ++ construction.toSeq.flatMap(ConstructionIo.report) ++
      FamilyReport.report(families, familyLimits)))
    for (out <- options.get("--mixed"); (ms, _) <- mixed) write(out, MixedMethods.ranked(ms))
    val mixedExplained = for ((ms, _) <- mixed; c <- clockReads; r <- repeatReads) yield MixedMethods.explained(ms, c, r)
    options.get("--explain").foreach(write(_, mixedExplained.toSeq.flatten ++ SafetyRows.explained(measurement) ++ ListIdioms.explained(listIdioms) ++ ValueClassLambdas.explained(valueClassLambdas) ++ PointMarkers.explained(points) ++
      TypedIds.explained(measurement.stringIds) ++ HandJson.explained(measurement.handJson) ++ PortDecorators.explained(ports) ++
      construction.toSeq.flatMap(ConstructionIo.explained) ++ FamilyReport.explained(families, familyLimits)))
    println(s"quality: ${sources.size} sources, ${measured.values.map(_.size).sum} methods, ${groups.size} clone groups, ${testGroups.size} test clone groups, " +
      s"${Families.past(families, familyLimits).size} families past ${familyLimits.score}, " +
      s"${(System.nanoTime - started) / 1000000} ms")
    FamilyReport.pastLines(families, familyLimits).foreach(println)
  }

  /** The mixed methods of the effect sites file `effects`, and the design rules table's `mixed-cyclomatic` limit. */
  private def mixedOf(root: Path, measured: Map[String, Seq[Measured]], effects: String): (Seq[MixedMethods.Mixed], Int) = {
    val limit = MixedMethods.threshold(linesOf(root.resolve("test/resources/design-rules.tsv")))
    (MixedMethods.of(measured, effectSites(effects), limit), limit)
  }

  /** The simple names of the production types coupling-collaborators.tsv records as data, none of that name a collaborator
   *  (what [[Safety]] reads a constructor parameter as data by). */
  def dataTypes(root: Path): Set[String] = {
    val verdicts = linesOf(root.resolve("test/resources/coupling-collaborators.tsv")).filterNot(_.startsWith("#"))
      .map(_.split('\t')).collect { case Array(name, verdict) => name.split('.').last -> verdict }
    verdicts.groupBy(_._1).collect { case (name, all) if all.forall(_._2 == "data") => name }.toSet
  }

  private def linesOf(p: Path): Seq[String] = Files.readAllLines(p, StandardCharsets.UTF_8).asScala.toSeq
  /** The effect sites file `effects` (`sbt effectSites`' output). */
  private def effectSites(effects: String): Seq[MixedMethods.Site] = MixedMethods.sites(linesOf(Paths.get(effects)))

  /** Every production Scala source under `root`, sorted by path. */
  def productionSources(root: Path): Seq[SourceFile] =
    ProductionModules.flatMap { module =>
      val main = root.resolve(module).resolve("src").resolve("main")
      if (!Files.isDirectory(main)) Nil
      else {
        val walk = Files.walk(main)
        try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(".scala")).toList
        finally walk.close()
      }.map(p => SourceFile(root.relativize(p).toString, new String(Files.readAllBytes(p), StandardCharsets.UTF_8)))
    }.sortBy(_.path)

  /** What one parse of every source measures: each source's methods (keyed), constructors (keyed `<Owner.Class>.this`)
   *  partial calls, string ids and hand-parsed JSON. */
  final case class Measurement(methods: Map[String, Seq[Measured]], constructors: Map[String, Seq[(String, Safety.Constructor)]],
                               partialCalls: Map[String, Seq[Safety.Finding]], stringIds: Map[String, Seq[Safety.Finding]],
                               handJson: Map[String, Seq[Safety.Finding]], trees: Map[String, scala.meta.Source] = Map.empty)

  /** Each source's methods, keyed; a source scalameta cannot parse fails the measure, naming it (a source left out
   *  would be a hole in the ratchet). */
  def measure(sources: Seq[SourceFile]): Map[String, Seq[Measured]] = measureAll(sources).methods

  /** Every source parsed once, and measured; a source scalameta cannot parse fails the measure, naming it. */
  def measureAll(sources: Seq[SourceFile], dataTypes: Set[String] = Set.empty): Measurement = {
    val trees  = sources.par(s => s.path -> MethodMeasures.parse(s.path, s.text))
    val errors = trees.collect { case (_, Left(error)) => error }
    if (errors.nonEmpty) throw new IllegalStateException(s"quality: cannot parse ${errors.size} source(s):\n${errors.mkString("\n")}")
    val parsed = trees.collect { case (path, Right(tree)) => path -> tree }
    val data   = dataTypes ++ parsed.flatMap { case (_, tree) => Safety.dataAliases(tree, dataTypes) }
    val measuredTrees = parsed.par { case (path, tree) =>
      path -> (keyed(path, MethodMeasures.methods(tree)), keyedConstructors(path, Safety.constructors(tree, data)), Safety.partialCalls(tree),
        TypedIds.of(tree), HandJson.of(tree))
    }
    val measured = measuredTrees
    Measurement(measured.map { case (path, each) => path -> each._1 }.toMap, measured.map { case (path, each) => path -> each._2 }.toMap,
      measured.map { case (path, each) => path -> each._3 }.toMap, measured.map { case (path, each) => path -> each._4 }.toMap,
      measured.map { case (path, each) => path -> each._5 }.toMap, parsed.toMap)
  }

  /** `<path>:<Owner.Class>.this`, a class's second constructor `#2`, ... in source order. */
  def keyedConstructors(path: String, constructors: Seq[Safety.Constructor]): Seq[(String, Safety.Constructor)] =
    constructors.groupBy(_.owner).toSeq.flatMap { case (owner, all) =>
      all.sortBy(_.line).zipWithIndex.map { case (c, i) => s"$path:$owner.this${if (i == 0) "" else s"#${i + 1}"}" -> c }
    }.sortBy(_._2.line)

  /** Each declared data table's verdict, read from its source; a key naming no production source is not found. */
  def dataTables(sources: Seq[SourceFile], declared: Set[String]): Seq[DataTables.Verdict] = {
    val read = sources.flatMap(s => DataTables.of(s.path, s.text, declared))
    read ++ (declared -- read.map(_.key)).toSeq.sorted.map(DataTables.Verdict(_, 0, 0, None, found = false))
  }

  /** `<path>:<Owner.method>`, a repeated name `#2`, `#3`, ... in source order. */
  def keyed(path: String, methods: Seq[MethodMeasures.Method]): Seq[Measured] = {
    val seen = scala.collection.mutable.Map.empty[String, Int].withDefaultValue(0)
    methods.map { m =>
      seen(m.qualifiedName) += 1
      val n = seen(m.qualifiedName)
      Measured(s"$path:${m.qualifiedName}${if (n == 1) "" else s"#$n"}", m)
    }
  }

  private def valueOf(kind: String, m: MethodMeasures.Method): Int = kind match {
    case "cognitive"  => m.cognitive
    case "cyclomatic" => m.cyclomatic
    case "inner-defs" => m.innerDefs
    case "method-lines" => m.lines
  }

  /** The limit rows, then every method past a limit, then every source past one, by kind and key, then each declared
   *  data table's verdict: a table read as data is no method, and its lines are not its source's. */
  def rows(sources: Seq[SourceFile], measured: Map[String, Seq[Measured]], tables: Seq[DataTables.Verdict] = Nil): Seq[String] = {
    val all = withoutTables(measured, tables)
    (MethodLimits ++ FileLimits).map { case (kind, limit) => s"limit\t$kind\t$limit" } ++
      MethodLimits.flatMap { case (kind, limit) => past(kind, limit, all.map(m => m.key -> valueOf(kind, m.method))) } ++
      FileLimits.flatMap { case (kind, limit) => past(kind, limit, sources.map(s => s.path -> countedLines(s, tables))) } ++
      tables.sortBy(_.key).map(t => if (t.isData) s"data-table\t${t.key}\t${t.lines}" else s"not-data-table\t${t.key}\t${t.offence.getOrElse(0)}")
  }

  /** The measured methods, the data tables read as data left out. */
  private def withoutTables(measured: Map[String, Seq[Measured]], tables: Seq[DataTables.Verdict]): Seq[Measured] = {
    val data = tables.filter(_.isData).map(_.key).toSet
    measured.values.flatten.toSeq.filterNot(m => data(m.key))
  }

  /** A source's lines, less the lines of its data tables read as data. */
  private def countedLines(source: SourceFile, tables: Seq[DataTables.Verdict]): Int =
    lineCount(source) - tables.filter(t => t.isData && t.key.startsWith(s"${source.path}:")).map(_.lines).sum

  /** The clone rows: the limits (none allowed without a row; the shortest clone counted), and one row a file set. */
  def cloneRows(groups: Seq[Clones.Group]): Seq[String] =
    Seq("limit\tcopies\t0", s"limit\tclone-tokens\t${Clones.MinimumTokens}") ++ Clones.rows(groups).map { case (files, copies) => s"copies\t$files\t$copies" }

  /** Every clone group, largest first. */
  def cloneReport(groups: Seq[Clones.Group]): Seq[String] =
    Seq("", "## Duplication", "", s"${groups.size} clone groups of ${Clones.MinimumTokens} tokens or more (PMD CPD).", "",
      "| tokens | lines | copies |", "|---|---|---|") ++
      groups.map(g => s"| ${g.tokens} | ${g.lines} | ${g.copies.map(c => s"`${c.path}:${c.startLine}-${c.endLine}`").mkString(" ")} |")

  private def past(kind: String, limit: Int, values: Seq[(String, Int)]): Seq[String] =
    values.filter(_._2 > limit).sortBy(_._1).map { case (key, v) => s"$kind\t$key\t$v" }

  private def lineCount(source: SourceFile): Int = source.text.linesIterator.size

  /** One line a source: `path<TAB>lines<TAB>cognitive`. */
  def fileLines(sources: Seq[SourceFile], measured: Map[String, Seq[Measured]]): Seq[String] =
    sources.map(s => s"${s.path}\t${lineCount(s)}\t${measured.getOrElse(s.path, Nil).map(_.method.cognitive).sum}")

  /** The counts over each limit, the twenty worst methods by cognitive complexity, and the ten longest sources. */
  def report(sources: Seq[SourceFile], measured: Map[String, Seq[Measured]], tables: Seq[DataTables.Verdict] = Nil): Seq[String] = {
    val all = withoutTables(measured, tables)
    Seq("## Method complexity and length", "", s"${all.size} methods in ${measured.size} production sources.", "",
      "| measure | limit | over it |", "|---|---|---|") ++
      MethodLimits.map { case (kind, limit) => s"| $kind | $limit | ${all.count(m => valueOf(kind, m.method) > limit)} methods |" } ++
      FileLimits.map { case (kind, limit) => s"| $kind | $limit | ${sources.count(countedLines(_, tables) > limit)} sources |" } ++
      Seq("", "| method | cognitive | cyclomatic | inner defs | lines |", "|---|---|---|---|---|") ++
      all.sortBy(m => (-m.method.cognitive, m.key)).take(20).map { m =>
        s"| `${m.key}` | ${m.method.cognitive} | ${m.method.cyclomatic} | ${m.method.innerDefs} | ${m.method.lines} |"
      } ++
      Seq("", "| source | lines |", "|---|---|") ++
      sources.sortBy(s => (-lineCount(s), s.path)).take(10).map(s => s"| `${s.path}` | ${lineCount(s)} |") ++
      Seq("", s"${tables.count(_.isData)} declared data tables read as data (${DataTables.DeclaredPath}), not counted above.") ++
      tables.filterNot(_.isData).map { t =>
        if (t.found) s"- NOT DATA: `${t.key}` -- line ${t.offence.getOrElse(0)} holds a def, branch, lambda or block"
        else s"- NOT DATA: `${t.key}` -- no member val of an object by that name"
      }
  }

  private def write(path: String, lines: Seq[String]): Unit =
    Files.write(Paths.get(path), lines.mkString("", "\n", "\n").getBytes(StandardCharsets.UTF_8))

  extension [A](sources: Seq[A]) {
    /** `f` over every element, on a pool of the measure's own (one thread a core): parsing is its whole cost. */
    private def par[B](f: A => B): Seq[B] = {
      val pool = Executors.newFixedThreadPool(Runtime.getRuntime.availableProcessors)
      try sources.map(a => pool.submit(() => f(a))).map(_.get)
      finally pool.shutdown()
    }
  }
}
