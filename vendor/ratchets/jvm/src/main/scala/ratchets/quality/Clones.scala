package ratchets.quality

import java.nio.charset.StandardCharsets

import net.sourceforge.pmd.cpd.{CPDConfiguration, CPDReport, CpdAnalysis}
import net.sourceforge.pmd.lang.document.FileId

import scala.jdk.CollectionConverters.*

/** Duplicated blocks across the production sources: PMD's copy-paste detector (CPD) over their Scala tokens. Every run
  * of at least `MinimumTokens` tokens found twice or more is a CLONE GROUP, its copies the places it occurs.
  *
  * A group is keyed by the FILES it spans (`copies<TAB><file>|<file>...<TAB><copies>`, the copies of every group over
  * exactly those files summed), not by its text or lines: an edit around a clone moves its lines and can stretch or cut
  * its token run, but leaves its files. So a new group adds a row or raises one, a group gaining a copy does too, and a
  * group shrinking or gone is a fall.
  *
  * CPD reads each source with its `package` and `import` statements blanked (`withoutImports`, the lines kept so every
  * copy's lines stay the source's): two sources importing alike are no clone; only their code is.
  */
object Clones {

  /** The shortest token run counted as a clone: the `limit<TAB>clone-tokens` row. */
  val MinimumTokens: Int = 50

  /** One place a clone occurs: its first and last line, and the column its first token starts at and the column after
    * its last token ends (1-based, as CPD reports them; the end exclusive).
    */
  final case class Copy(path: String, startLine: Int, endLine: Int, startColumn: Int, endColumn: Int) derives CanEqual

  /** A clone group: its token and line length, and its copies. */
  final case class Group(tokens: Int, lines: Int, copies: Seq[Copy]) {
    def files: Seq[String] = copies.map(_.path).distinct.sorted
  }

  /** The clone groups among `sources` (path -> text), largest first; a source CPD cannot read fails, naming it. */
  def of(sources: Seq[(String, String)], minimumTokens: Int = MinimumTokens): Seq[Group] = {
    val config = new CPDConfiguration()
    config.setMinimumTileSize(minimumTokens)
    config.setSourceEncoding(StandardCharsets.UTF_8)
    config.setOnlyRecognizeLanguage(config.getLanguageRegistry.getLanguageById("scala"))
    val analysis = CpdAnalysis.create(config)
    try {
      sources.foreach { (path, text) =>
        analysis.files().addSourceFile(FileId.fromPathLikeString(path), withoutImports(text))
      }
      val found = Seq.newBuilder[Group]
      analysis.performAnalysis((report: CPDReport) => found ++= groupsOf(report))
      found.result().sortBy(g => (-g.tokens, g.copies.headOption.map(c => (c.path, c.startLine))))
    } finally analysis.close()
  }

  private def groupsOf(report: CPDReport): Seq[Group] = {
    val errors = report.getProcessingErrors.asScala
    if (errors.nonEmpty) {
      val named = errors.map(e => s"${e.getFileId.getOriginalPath}: ${e.getMsg}").mkString("\n")
      throw new IllegalStateException(s"cpd: cannot read ${errors.size} source(s):\n$named")
    }
    report.getMatches.asScala.toSeq.map { m =>
      val copies = m.getMarkSet.asScala.toSeq.map { mark =>
        val at = mark.getLocation
        Copy(at.getFileId.getOriginalPath, at.getStartLine, at.getEndLine, at.getStartColumn, at.getEndColumn)
      }
      Group(m.getTokenCount, m.getLineCount, copies.sortBy(c => (c.path, c.startLine)))
    }
  }

  /** `text` with every `package <name>` and `import ...` statement's lines (a multi-line selector `{...}` to its close)
    * made blank, every other line as it was.
    */
  def withoutImports(text: String): String = {
    var open = 0 // the braces of an import's selector still open
    text
      .split("\n", -1)
      .map { line =>
        val trimmed = line.trim
        val statement =
          open > 0 || trimmed.startsWith("import ") || (trimmed.startsWith("package ") && !trimmed.contains("{"))
        if (statement) {
          open += line.count(_ == '{') - line.count(_ == '}')
          ""
        } else line
      }
      .mkString("\n")
  }

  /** One row per file set: the copies of every group spanning exactly those files. */
  def rows(groups: Seq[Group]): Seq[(String, Int)] =
    groups
      .groupBy(_.files.mkString("|"))
      .toSeq
      .map((files, spanning) => files -> spanning.map(_.copies.size).sum)
      .sortBy(_._1)
}
