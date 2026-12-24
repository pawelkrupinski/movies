package ratchets.quality

import java.nio.file.Paths

/** The families measured alone, from the command line (the calibration run, before the ratchet was wired): the rows, the
  * explanation and the report of [[Families]] for a repository.
  */
object FamiliesRun {

  private val Usage =
    "ratchets.quality.FamiliesRun --root <repository> [--rows <out>] [--report <markdown out>] [--explain <out>] [--top N]"

  /** The families measured alone (before the ratchet is wired: the calibration run). */
  def main(args: Array[String]): Unit = {
    val options = QualityReport.options(args, Seq("--root"), Usage)
    val started = System.nanoTime
    val root = Paths.get(options("--root"))
    val limits = Families.Limits.Default
    val rules = QualityReport.measureRules(root)
    val (healths, unread) = FamilyMeasure.measure(FamilyMeasure.sources(root, rules), FamilyMeasure.readAll(_, rules.knowledge.sql))
    options.get("--rows").foreach(QualityReport.write(_, Families.rows(healths, limits)))
    options.get("--explain").foreach(QualityReport.write(_, FamilyReport.explained(healths, limits)))
    val shown = options.get("--top").flatMap(_.toIntOption).getOrElse(10)
    options.get("--report").foreach(QualityReport.write(_, FamilyReport.report(healths, limits, shown)))
    println(
      s"families: ${healths.size} abstractions, ${Families.ranked(healths, limits).size} families measured, " +
        s"${Families.past(healths, limits).size} past ${limits.score}, ${unread.size} sources unread, " +
        s"${(System.nanoTime - started) / 1000000} ms")
    unread.foreach(error => println(s"unread: $error"))
    FamilyReport.pastLines(healths, limits).foreach(println)
  }
}
