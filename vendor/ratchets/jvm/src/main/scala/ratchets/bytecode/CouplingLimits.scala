package ratchets.bytecode

import java.nio.file.Path
import ratchets.bytecode.CouplingBaseline.Limits

/** THE LIMITS A COUPLING REPORT MEASURED WITH (`CouplingReport` writes them as `limits.tsv` beside its fan-outs output,
  * or beside its rows output without one, on every run, also when the gate refuses): a consumer reads its limits from
  * here, not out of this library's source.
  *
  * Rows are `section<TAB>name<TAB>value<TAB>source`:
  *   - `limit`: an effective limit or cut, a number; `source` is `default` (the library's) or `setting` (the consumer's);
  *   - `measure`: how a measure counts, a version number a consumer's frozen rows are re-taken by; `source` the same;
  *   - `kind`: a row kind the coupling baseline's header documents, `value` empty, `source` `header`.
  */
object CouplingLimits {

  val FileName = "limits.tsv"

  /** Where the file goes: beside the fan-outs output (the fourth), else beside the rows output (the first). */
  def target(rows: Path, fanOuts: Option[Path]): Path = fanOuts.getOrElse(rows).resolveSibling(FileName)

  private val Default = Limits()

  private def source[A](value: A, default: A): String = if (value == default) "default" else "setting"

  def rows(limits: Limits = Default): Seq[String] = {
    def row(section: String, name: String, value: Int, default: Int) =
      s"$section\t$name\t$value\t${source(value, default)}"
    Seq(
      row("limit", "fanout", limits.fanOut, Default.fanOut),
      row("limit", "new-package-ce", limits.newPackageCe, Default.newPackageCe),
      row("limit", "distance", limits.distance, Default.distance),
      row("limit", "distance-min-types", limits.distanceMinTypes, Default.distanceMinTypes),
      row("limit", "logic-fanout", DataCoupling.LogicFanOutLimit, DataCoupling.LogicFanOutLimit),
      row("limit", "datafanout", DataCoupling.DataFanOutLimit, DataCoupling.DataFanOutLimit),
      row("limit", "databag", DataCoupling.DataBagLimit, DataCoupling.DataBagLimit),
      row("limit", "collaborator-distance", DataCoupling.CollaboratorDistanceLimit, DataCoupling.CollaboratorDistanceLimit),
      row("limit", "method-cut", DataCoupling.MethodCut, DataCoupling.MethodCut),
      row("limit", "decision-cut", DataCoupling.DecisionCut, DataCoupling.DecisionCut),
      row("measure", "fanout-measure", Coupling.FanOutMeasure, Coupling.FanOutMeasure),
      row("measure", "distance-measure", Coupling.PackageMeasure, Coupling.PackageMeasure),
      row("measure", "data-measure", DataCoupling.DataMeasure, DataCoupling.DataMeasure)
    ) ++ kindRows
  }

  /** The row kinds of [[CouplingBaseline.BaselineHeader]]: each entry's head (the text up to two spaces or a colon). */
  def kinds: Seq[String] =
    CouplingBaseline.BaselineHeader.collect { case line if line.matches("""#   \S.*""") =>
      val text = line.drop(4).replaceAll("<[^>]*>", "")
      text.split("""  |: """, 2).toSeq.take(1).flatMap("""[a-z][a-z-]+""".r.findAllIn(_))
    }.flatten.distinct

  private def kindRows: Seq[String] = kinds.map(kind => s"kind\t$kind\t\theader")
}
