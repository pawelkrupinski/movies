package quality

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import quality.QualityReport.SourceFile

/**
 * DUPLICATED BLOCKS across the Scala TEST code (the owner, 2026-12-09: "add ratchets and start fixing the code"): the same CPD
 * measure as the production sources' (`Clones`: 50 tokens or more, `package` / `import` lines blanked) over every test tree,
 * (`QualityReport` writes its rows beside the production ones, on its own thread; `quality/runMain quality.TestClones --root <repository> --rows <out> [--report <markdown out>]` measures them alone, every group in its report). Its rows are held by
 * scripts/ci/quality_ratchet.py's `test-duplication` ratchet:
 *
 *   limit       test-copies 0, test-clone-tokens 50
 *   test-copies `<path>|<path>...`, the copies of the clone groups spanning exactly those test files
 *
 * and, beside them (the owner, 2026-12-16: "make it a rule for new code"), every TEST METHOD past the production method limit,
 * held by the `test-length` ratchet as the production methods' lengths are:
 *
 *   limit              test-method-lines 50
 *   test-method-lines  `<path>:<Owner.method>`, the lines of a test method (a `def` or member `val`, `QualityReport.keyed`) past it
 */
object TestClones {

  /** The trees holding test code: a module's `src/test`, `src/it` and `src/page` Scala, and the shared kits' own sources. */
  val TestTrees: Seq[String] = Seq("src/test/scala", "src/it/scala", "src/page/scala")

  private val MethodLines: Int = QualityReport.MethodLimits.collectFirst { case ("method-lines", limit) => limit }.getOrElse(50)

  private val ReportedGroups = 30

  /** The kits shared by the test layers: their `src/main` is test code too. */
  val Kits: Seq[String] = Seq("testkit", "itkit")

  /** The rows: the limits, then one `test-copies` row a file set. */
  def cloneRows(groups: Seq[Clones.Group]): Seq[String] =
    Seq("limit\ttest-copies\t0", s"limit\ttest-clone-tokens\t${Clones.MinimumTokens}") ++
      Clones.rows(groups).map { case (files, copies) => s"test-copies\t$files\t$copies" }

  /** The summary, and the biggest groups. */
  def report(groups: Seq[Clones.Group], shown: Int = ReportedGroups): Seq[String] =
    Seq("", "## Test duplication", "", s"${groups.size} clone groups, ${groups.map(_.copies.size).sum} copies, of ${Clones.MinimumTokens} tokens or more in the test code.", "",
      "| tokens | lines | copies |", "|---|---|---|") ++
      groups.take(shown).map(g => s"| ${g.tokens} | ${g.lines} | ${g.copies.map(c => s"`${c.path}:${c.startLine}-${c.endLine}`").mkString(" ")} |")

  /** The test methods past the production method limit, the longest first. */
  def longMethodReport(longMethods: Seq[(String, Int)]): Seq[String] =
    Seq("", "## Long test methods", "", s"${longMethods.size} test methods past ${MethodLines} lines (held: test-length-baseline.tsv).", "") ++
      longMethods.sortBy(m => (-m._2, m._1)).take(30).map { case (key, lines) => s"- `$key` $lines lines" }

  /** The rows of the test methods' lengths: the limit, then one `test-method-lines` row a method past it. */
  def lengthRows(longMethods: Seq[(String, Int)]): Seq[String] =
    s"limit\ttest-method-lines\t$MethodLines" +: longMethods.map { case (key, lines) => s"test-method-lines\t$key\t$lines" }

  def main(args: Array[String]): Unit = {
    val options = args.grouped(2).collect { case Array(k, v) => k -> v }.toMap
    require(args.length % 2 == 0 && options.contains("--root") && options.contains("--rows"),
      "quality.TestClones --root <repository> --rows <out> [--report <markdown out>]")
    val started = System.nanoTime
    val sources = testSources(Paths.get(options("--root")))
    val groups  = Clones.of(sources.map(s => s.path -> s.text))
    val long    = longMethods(sources.map(s => s.path -> MethodMeasures.parse(s.path, s.text)))
    write(options("--rows"), cloneRows(groups) ++ lengthRows(long))
    options.get("--report").foreach(out => write(out, report(groups, groups.size) ++ longMethodReport(long)))
    println(s"test clones: ${sources.size} sources, ${groups.size} clone groups, ${groups.map(_.copies.size).sum} copies, " +
      s"${(System.nanoTime - started) / 1000000} ms")
  }

  /** Every test Scala source under `root`, sorted by path. */
  def testSources(root: Path): Seq[SourceFile] = {
    val modules = Files.list(root).iterator.asScala.filter(Files.isDirectory(_)).toList
    val trees = modules.flatMap(m => TestTrees.map(m.resolve(_))) ++ Kits.map(k => root.resolve(k).resolve("src/main/scala"))
    trees.filter(Files.isDirectory(_)).flatMap { tree =>
      val walk = Files.walk(tree)
      try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(".scala")).toList
      finally walk.close()
    }.map(p => SourceFile(root.relativize(p).toString, new String(Files.readAllBytes(p), StandardCharsets.UTF_8))).sortBy(_.path)
  }

  /** Each test method past the production method-length limit, keyed `<path>:<Owner.method>`, with its lines, from the parsed
   *  sources (path, tree); a source scalameta cannot read is skipped. */
  def longMethods(parsed: Seq[(String, Either[String, scala.meta.Tree])]): Seq[(String, Int)] =
    parsed.flatMap { case (path, tree) =>
      tree.toOption.toSeq.flatMap(t => QualityReport.keyed(path, MethodMeasures.methods(t)))
        .filter(_.method.lines > MethodLines).map(m => m.key -> m.method.lines)
    }

  private def write(path: String, lines: Seq[String]): Unit =
    Files.write(Paths.get(path), lines.mkString("", "\n", "\n").getBytes(StandardCharsets.UTF_8))
}
