package ratchets.quality

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

/** The five effect measures of one QualityReport run (`mixed`, `clock-reads`, `repeat-reads`: MixedMethods; `effect`:
  * EffectTouches; `repo-decisions`: RepoDecisions), read from `sbt effectSites`' two files and joined with the measured
  * methods: their rows, their explanations (bin/ratchet-explain) and their report section.
  */
final case class EffectMeasures(rows: Seq[String], explained: Seq[String], report: Seq[String])

object EffectMeasures {

  /** The effect rules table: the adapters and roots (project/MixedEffects.scala) and the `mixed-cyclomatic` limit. */
  val RulesTable = "quality/baselines/effect-rules.tsv"

  def of(
      root: Path,
      sources: Seq[QualityReport.SourceFile],
      measured: Map[String, Seq[QualityReport.Measured]],
      effects: Path,
      touchesFile: Path): EffectMeasures = {
    val sites = MixedMethods.sites(Files.readAllLines(effects).asScala.toSeq)
    // a vacuity floor: core has thousands of effect sites; none means `sbt effectSites` read nothing
    if (sites.isEmpty) throw new IllegalStateException(s"quality: $effects holds no effect site")
    val touches = EffectTouches.parse(Files.readAllLines(touchesFile).asScala.toSeq)
    val limit = MixedMethods.threshold(Files.readAllLines(root.resolve(RulesTable)).asScala.toSeq)
    val repoDecisions = RepoDecisions.Rules
      .parseIfDeclared(Files.readAllLines(root.resolve(RulesTable)).asScala.toSeq)
      .map(RepoDecisions.of(measured, _))
    val mixed = MixedMethods.of(measured, sites, limit)
    val rereads = sources.flatMap(s => MixedMethods.rereadLines(s.path, s.text)).toSet
    val clock = MixedMethods.clockReadChains(measured, sites, rereads)
    val repeats = MixedMethods.repeatReadChains(measured, sites, rereads)
    EffectMeasures(
      MixedMethods.rows(mixed) ++ MixedMethods.clockReadRows(clock.map(_.row)) ++
        MixedMethods.repeatReadRows(repeats.map(_.row)) ++ EffectTouches.rows(touches) ++
        repoDecisions.toSeq.flatMap(RepoDecisions.rows),
      MixedMethods.explained(mixed, clock, repeats) ++ EffectTouches.explained(touches) ++
        repoDecisions.toSeq.flatMap(RepoDecisions.explained),
      MixedMethods.report(mixed, limit)
    )
  }
}
