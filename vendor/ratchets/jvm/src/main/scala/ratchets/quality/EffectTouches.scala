package ratchets.quality

/** THE `effect` RULE for Scala (core CLAUDE.md, "Code quality ratchets"; movies' design lint `effect`, ported
  * 2026-12-17, lane a1): a production source outside the adapters and composition roots of
  * quality/baselines/effect-rules.tsv that touches the clock, a process or the environment directly -- the build's
  * touches (`sbt effectSites`' second output, project/MixedEffects.scala `touches`) -- should be handed it instead (an
  * injected `ClockService` or `java.time.Clock`, the configuration read at the root). One row a source,
  * `effect<TAB><path><TAB><kinds>`: how many of the three it touches, not how often (one more call is no new
  * dependency). Limit 0: every such source is a row.
  */
object EffectTouches {

  /** One direct touch: `path:line`, which of the three (`clock`, `process`, `environment`) and the call. */
  final case class Touch(path: String, line: Int, kind: String, call: String)

  /** The touches of `sbt effectSites`' touches file (`path<TAB>line<TAB>kind<TAB>call` a line). */
  def parse(lines: Seq[String]): Seq[Touch] =
    lines.filter(_.nonEmpty).map(_.split("\t", -1)).collect {
      case Array(path, line, kind, call) if line.nonEmpty && line.forall(_.isDigit) =>
        Touch(path, line.toInt, kind, call)
    }

  /** The ratchet's rows: the limit, then one row a source touching any of the three. */
  def rows(touches: Seq[Touch]): Seq[String] =
    "limit\teffect\t0" +: touches.groupBy(_.path).toSeq.sortBy(_._1).map { case (path, of) =>
      s"effect\t$path\t${of.map(_.kind).distinct.size}"
    }

  /** WHY each row counts (bin/ratchet-explain effect <path>): `effect<TAB><path><TAB>touch<TAB><path:line><TAB><kind>
    * <TAB><call>` a touch.
    */
  def explained(touches: Seq[Touch]): Seq[String] =
    touches
      .sortBy(t => (t.path, t.line))
      .map(t => s"effect\t${t.path}\ttouch\t${t.path}:${t.line}\t${t.kind}\t${t.call}")
}
