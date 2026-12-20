package ratchets.quality

import ratchets.config.MeasureRules
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import ratchets.quality.QualityReport.SourceFile

/** Duplicated blocks across the Scala TEST code (2026-12-10, ported from the earlier tool's TestClones):
  * the production clone measure ([[Clones]]: PMD CPD, 50 tokens or more, `package` / `import` lines blanked) over every
  * test tree, each source read as [[TestCloneText]] counts it (lane T6, 2026-12-12, Paweł: "adjust criteria so the
  * things that would make the tests less readable are not counted"): its assertions, scalamock verifications and call
  * counts, the expectation part of its exception checks and its named-argument labels are blank, as a test states its
  * own expectations inline and keeps its argument names. Each expectation is read as a token of its own, so it never
  * joins the setup either side of it into one run, and no copy spans an assertion's lines. The test sources are every
  * `<module>/src/test/scala` of a top-level module (the unit, `*_it`, `*_e2e`, smoke and postdeploy modules all keep
  * theirs there) and the `src/main/scala` of each `test-kit-module` row's module, which is test support compiled as main code.
  *
  * THE ROW. `test-clone-lines<TAB><path><TAB>N`: the lines of one test file that lie inside a clone copy (every clone
  * group's copy in the file, overlapping ranges counted once). Limit 0, so a file with any clone has a row; the ratchet
  * is locked (only falls). Why per file and per line, and not per file set and per copy as the production rows are:
  *
  *   - A FIX CAN NEVER MAKE A NEW KEY. Keyed by the files a group spans, cutting one copy out of a group of three turns
  *     the key `A|B|C` into `A|B`, a key the baseline has never held, and CI is red for the fix. A file's own key
  *     stays, and its value only falls.
  *   - FIXING ONE GROUP CANNOT HIDE A NEW ONE ELSEWHERE. Each file has its own row, and `bin/baseline_drift.py` makes
  *     the baseline equal the measurement, so the lines freed in file A are not credit for lines added to file B (a
  *     file without a row has limit 0: its first clone line is a new row). Within one file, in one commit, a group
  *     removed and an equal one added net to zero: the ratchet holds the file's total, not each group's identity,
  *     because a group has no stable identity (an edit moves its lines and can stretch or cut its token run).
  *   - AN ORDINARY EDIT DOES NOT RAISE THE ROW. An edit in the middle of a long clone splits it into two groups, so
  *     counting copies would rise (1 -> 2 for a copy of 100 tokens cut at its middle) though nothing was copied. The
  *     lines inside a clone only fall by the edited lines. Adding lines to a clone's copies, or copying a block, rises.
  *   - A move of a file keeps its row through the ratchet's rename credit, as every path-keyed row does.
  *
  * The report still lists every group and its copies by set of files, as the plan asked (`## Test duplication`).
  */
object TestClones {

  private val TestTree = "src/test/scala"
  private val MainTree = "src/main/scala"

  /** The clone groups among the test sources (path -> text), each read as [[TestCloneText]] counts it. */
  def groups(sources: Seq[(String, String)]): Seq[Clones.Group] =
    Clones.of(sources.map((path, text) => path -> TestCloneText.counted(text)))

  /** The rows: the shortest clone counted, the limit, the vacuity floor, then one `test-clone-lines` row a file with a
    * clone.
    */
  def rows(sources: Int, groups: Seq[Clones.Group]): Seq[String] =
    Seq(
      s"scanned\ttest-sources\t$sources",
      "limit\ttest-clone-lines\t0",
      s"limit\ttest-clone-tokens\t${Clones.MinimumTokens}"
    ) ++ linesByFile(groups).map((path, lines) => s"test-clone-lines\t$path\t${lines.size}")

  /** The line numbers of each file inside any of its clone copies, by path, sorted. */
  def linesByFile(groups: Seq[Clones.Group]): Seq[(String, Set[Int])] =
    groups
      .flatMap(_.copies)
      .groupBy(_.path)
      .toSeq
      .map((path, copies) => path -> copies.flatMap(c => c.startLine to c.endLine).toSet)
      .sortBy(_._1)

  /** One line an instance, for bin/ratchet-explain: each clone copy in the file, its length, and where else it occurs.
    */
  def explained(groups: Seq[Clones.Group]): Seq[String] =
    groups
      .flatMap(g => g.copies.map(c => c -> g))
      .sortBy((c, _) => (c.path, c.startLine))
      .map { (copy, group) =>
        val others = group.copies.filterNot(_ == copy).map(o => s"${o.path}:${o.startLine}-${o.endLine}")
        val where = s"${copy.path}:${copy.startLine}"
        s"test-clone-lines\t${copy.path}\tfinding\t$where\t${group.tokens} tokens, lines ${copy.startLine}-${copy.endLine}, also in ${others.mkString(", ")}"
      }

  private val ReportedFiles = 30

  /** The summary, the files with most clone lines, and every group by the set of files it spans. */
  def report(groups: Seq[Clones.Group]): Seq[String] = {
    val byFile = linesByFile(groups).sortBy((path, lines) => (-lines.size, path))
    val bySet = Clones.rows(groups).sortBy((files, copies) => (-copies, files))
    Seq(
      "",
      "## Test duplication",
      "",
      s"${groups.size} clone groups, ${groups.map(_.copies.size).sum} copies, ${bySet.size} file sets, of ${Clones.MinimumTokens} tokens or more in the test code.",
      "",
      "| test file | lines in a clone | copies |",
      "|---|---|---|"
    ) ++ byFile
      .take(ReportedFiles)
      .map((path, lines) => s"| `$path` | ${lines.size} | ${groups.flatMap(_.copies).count(_.path == path)} |") ++
      Seq("", "| file set | copies |", "|---|---|") ++
      bySet.take(ReportedFiles).map((files, copies) => s"| `$files` | $copies |")
  }

  /** Every test Scala source under `root`, sorted by path. */
  def testSources(root: Path, rules: MeasureRules): Seq[SourceFile] = {
    val modules = Files.list(root)
    val trees =
      try
        modules.iterator.asScala.toList.flatMap { module =>
          val name = module.getFileName.toString
          (TestTree +: rules.testTrees).map(module.resolve(_)) ++ (if (rules.testKitModules.contains(name)) Seq(module.resolve(MainTree)) else Nil)
        }
      finally modules.close()
    trees.filter(Files.isDirectory(_)).flatMap(scalaFiles).map(QualityReport.read(root, _)).sortBy(_.path)
  }

  private def scalaFiles(tree: Path): List[Path] = {
    val walk = Files.walk(tree)
    try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(".scala")).toList
    finally walk.close()
  }

  /** Each test method past `limit` lines, keyed `<path>:<Owner.method>` with its lines, from the parsed test sources
    * (path, tree); the `test-method-lines` measure rule's rows are these. A source scalameta cannot read is skipped
    * (the test clone measure reads every test source as text, and fails there on none it cannot).
    */
  def longMethods(
      parsed: Seq[(String, Either[String, scala.meta.Tree])],
      limit: Int,
      rules: MeasureRules): Seq[(String, Int)] =
    parsed.flatMap { (path, tree) =>
      tree.toOption.toSeq.flatMap(t => QualityReport.keyed(path, MethodMeasures.methods(t, rules.knowledge.sql)))
        .filter(_.method.lines > limit).map(m => m.key -> m.method.lines)
    }

  /** The rows of the test methods' lengths: the limit, then one `test-method-lines` row a method past it. */
  def lengthRows(limit: Int, longMethods: Seq[(String, Int)]): Seq[String] =
    s"limit\ttest-method-lines\t$limit" +: longMethods.map((key, lines) => s"test-method-lines\t$key\t$lines")

  /** The long test methods, the longest first (the report's `## Long test methods`). */
  def longMethodReport(limit: Int, longMethods: Seq[(String, Int)]): Seq[String] =
    Seq("", "## Long test methods", "", s"${longMethods.size} test methods past $limit lines.", "") ++
      longMethods.sortBy((key, lines) => (-lines, key)).take(ReportedFiles).map((key, lines) => s"- `$key` $lines lines")
}
