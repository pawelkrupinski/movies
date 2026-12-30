package ratchets.quality

import ratchets.config.{Knowledge, MeasureRules, Parallel}
import ratchets.quality.Families.{CloneTokens, Health, deduplicated, families, health}
import ratchets.quality.FamilyTypes.{Source, TypeDef, read, typesOf}
import java.nio.file.Path

import scala.meta.Tree

/** THE FAMILIES OF A REPOSITORY MEASURED ([[Families]]): the sources a family is read from, each read, and every family
  * of what was read.
  */
object FamilyMeasure {
  /** Every source a family is read from: the production Scala, then the test trees and the test kits' (`test-kit-module` rows). */
  def sources(root: Path, rules: MeasureRules): Seq[Source] =
    QualityReport.productionSources(root, rules).map(s => Source(s.path, s.text, production = true)) ++
      TestClones.testSources(root, rules).map(s => Source(s.path, s.text, production = false))

  /** Each source read, on a pool of one thread a core. */
  def readAll(sources: Seq[Source], sql: Knowledge.SqlNames): Seq[(Source, Either[String, Seq[TypeDef]])] = {
    Parallel.map(sources)(s => s -> read(s, sql))
  }

  /** Every family of the sources measured; the sources scalameta cannot read are left out and named. */
  def measure(
      sources: Seq[Source],
      parse: Seq[Source] => Seq[(Source, Either[String, Seq[TypeDef]])]): (Seq[Health], Seq[String]) =
    measureWith(parse(sources))

  /** Every family of the sources read, measured, each clone group counted in one family ([[deduplicated]]). */
  def measureWith(all: Seq[(Source, Either[String, Seq[TypeDef]])]): (Seq[Health], Seq[String]) = {
    val types = all.flatMap(_._2.toOption.toSeq.flatten)
    val texts = all.map((s, _) => s.path -> s.text).toMap
    (
      deduplicated(Parallel.map(families(types))(f => health(f, texts, Clones.of(_, CloneTokens)))),
      all.collect { case (_, Left(error)) => error })
  }

  /** The production sources already parsed (QualityReport.measureAll's trees), read as family sources without a second
    * parse.
    */
  def productionRead(
      sources: Seq[QualityReport.SourceFile],
      trees: Map[String, Tree],
      sql: Knowledge.SqlNames): Seq[(Source, Either[String, Seq[TypeDef]])] =
    sources.map { s =>
      val source = Source(s.path, s.text, production = true)
      source -> trees.get(s.path).map(tree => typesOf(source, tree, sql)).toRight(s"${s.path}: not parsed")
    }

  /** The test sources (TestClones.testSources) read as family sources, on a pool of one thread a core. */
  def testRead(sources: Seq[QualityReport.SourceFile], sql: Knowledge.SqlNames): Seq[(Source, Either[String, Seq[TypeDef]])] =
    readAll(sources.map(s => Source(s.path, s.text, production = false)), sql)
}
