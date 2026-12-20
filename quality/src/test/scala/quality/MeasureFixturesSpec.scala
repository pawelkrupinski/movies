package quality

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The measures' negative fixtures, second half: the `mixed`, `clock-reads` and `repeat-reads` rows and the safety rows
 *  (`swallowed-error`, `partial-call`, `boolean-parameter`, `parameters`: quality.Safety) and the `string-id` rows
 *  (quality.TypedIds), the `hand-json` rows (quality.HandJson), the `list-empty` / `list-append` rows (quality.ListIdioms), the `value-class-lambda` rows
 *  (quality.ValueClassLambdas), the ports'
 *  rows (quality.PortDecorators) and a family's repeated concepts (`family-concepts`, quality.Families) measured over
 *  common's tools.measurefixture source (FalsePositives.scala) and its effect sites (test/resources/measure-fixtures/
 *  effect-sites.tsv, which common's MeasureFixturesSpec holds to the class files). Every method marked
 *  `// must count: <kind>` is a row of that kind, every one marked `// must not count: <kind>` is none: one pair a false
 *  positive a measure once counted, the shape and its twin. */
class MeasureFixturesSpec extends AnyFlatSpec with Matchers {

  private val path = "common/src/test/scala/tools/measurefixture/FalsePositives.scala"

  /** A repository path, from the module's directory or the repository's (where the test runs). */
  private def repository(relative: String): Path = Seq(Paths.get(relative), Paths.get("..", relative)).find(Files.exists(_)).get
  private def lines(relative: String): Seq[String] = Files.readAllLines(repository(relative)).asScala.toSeq

  private lazy val source = lines(path).mkString("\n")
  private lazy val measurement = QualityReport.measureAll(Seq(QualityReport.SourceFile(path, source)))
  private lazy val measured = measurement.methods
  private lazy val sites = MixedMethods.sites(lines("test/resources/measure-fixtures/effect-sites.tsv").filterNot(_.startsWith("#")))
  private lazy val threshold = MixedMethods.threshold(lines("test/resources/design-rules.tsv"))

  /** Each kind's rows over the fixture, by key. */
  private lazy val counted: Map[String, Set[String]] = Map(
    "cognitive" -> measured(path).filter(_.method.cognitive > QualityReport.MethodLimits.collectFirst { case ("cognitive", limit) => limit }.getOrElse(fail("no cognitive limit"))).map(_.key).toSet,
    "mixed" -> MixedMethods.of(measured, sites, threshold).map(_.key).toSet,
    "clock-reads" -> MixedMethods.clockReads(measured, sites, MixedMethods.rereadLines(path, source)).map(_._1).toSet,
    "repeat-reads" -> MixedMethods.repeatReads(measured, sites, MixedMethods.rereadLines(path, source)).map(_._1).toSet) ++
    SafetyRows.counted(measurement).groupBy(_.kind).map { case (kind, rows) => kind -> rows.flatMap(methodsOf).toSet } +
    ("string-id" -> measurement.stringIds.getOrElse(path, Nil).flatMap(f => methodSpanning(f.line)).toSet) +
    ("hand-json" -> measurement.handJson.getOrElse(path, Nil).flatMap(f => methodSpanning(f.line)).toSet) +
    ("list-empty" -> ListIdioms.empties(tree).flatMap(f => methodSpanning(f.line)).toSet) +
    ("list-append" -> ListIdioms.appends(tree).flatMap(f => methodSpanning(f.line)).toSet) +
    ("value-class-lambda" -> ValueClassLambdas.of(Seq(path -> tree)).getOrElse(path, Nil).flatMap(f => methodSpanning(f.line)).toSet) ++
    PortDecorators.of(tree, PortDecorators.registry(lines("test/resources/design-rules.tsv")))
      .map { case (kind, found) => kind -> found.flatMap(f => methodSpanning(f.line)).toSet } +
    ("family-concepts" -> familyConcepts)

  /** The helpers a family's repeated concepts count (quality.Families), as the methods they are. */
  private lazy val familyConcepts: Set[String] = {
    val types = Families.typesOf(Families.Source(path, source, production = true), tree)
    Families.families(types).flatMap(f => Families.conceptsOf(f.bases ++ f.members, f.contract))
      .flatMap(_.copies.flatMap { case (_, helper) => methodSpanning(helper.line) }).toSet
  }

  private lazy val tree = MethodMeasures.parse(path, source).fold(fail(_), identity)

  /** The methods a safety row's instances lie in: its own key, or (a source's partial calls) each marked method spanning one. */
  private def methodsOf(row: SafetyRows.Counted): Seq[String] =
    if (row.key != row.path) Seq(row.key)
    else row.found.flatMap(f => methodSpanning(f.line))

  private def methodSpanning(line: Int): Option[String] =
    measured(path).find(m => m.method.startLine <= line && line <= m.method.endLine).map(_.key)

  /** A marker ends a def line (`def f(...): T = { // must count: mixed`) or a class line (its constructor: `final class
   *  C(...) // must count: parameters`); one in a comment's text is none. */
  private val Marker = "^\\s+(?:def|(?:final )?(?:case )?class) .*// must (not )?count: (\\S+)$".r

  /** Each constructor's key, by its class's line. */
  private lazy val constructorKeys: Map[Int, String] =
    measurement.constructors.getOrElse(path, Nil).map { case (key, c) => c.line -> key }.toMap

  /** Every marker: (the marked method's key, its kind, whether it must count). */
  private lazy val markers: Seq[(String, String, Boolean)] =
    source.linesIterator.zipWithIndex.toSeq.flatMap { case (text, i) =>
      Marker.findFirstMatchIn(text).map { m =>
        val key = measured(path).find(_.method.startLine == i + 1).map(_.key).orElse(constructorKeys.get(i + 1))
          .getOrElse(fail(s"line ${i + 1}: a marker on no def or class line"))
        (key, m.group(2), m.group(1) == null)
      }
    }

  "the fixture" should "hold a pair, a shape that must count and one that must not, for every kind" in {
    markers.groupBy(_._2).map { case (kind, ms) => kind -> ms.map(_._3).toSet } shouldBe
      Seq("cognitive", "mixed", "clock-reads", "repeat-reads", "swallowed-error", "partial-call", "boolean-parameter", "parameters", "string-id", "hand-json", "list-empty", "list-append",
        "value-class-lambda", "port-bare-impl", "private-transport", "port-subclass-client", "family-concepts").map(_ -> Set(true, false)).toMap
  }

  "every marked method" should "count exactly as its marker says" in {
    val wrong = markers.collect { case (key, kind, must) if counted.getOrElse(kind, Set.empty)(key) != must =>
      s"$key ${if (must) "must count" else "must not count"} as $kind"
    }
    wrong shouldBe empty
  }
}
