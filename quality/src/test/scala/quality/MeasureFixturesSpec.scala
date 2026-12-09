package quality

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The measures' negative fixtures, second half: the `mixed`, `clock-reads` and `repeat-reads` rows measured over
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
  private lazy val measured = QualityReport.measure(Seq(QualityReport.SourceFile(path, source)))
  private lazy val sites = MixedMethods.sites(lines("test/resources/measure-fixtures/effect-sites.tsv").filterNot(_.startsWith("#")))
  private lazy val threshold = MixedMethods.threshold(lines("test/resources/design-rules.tsv"))

  /** Each kind's rows over the fixture, by key. */
  private lazy val counted: Map[String, Set[String]] = Map(
    "mixed" -> MixedMethods.of(measured, sites, threshold).map(_.key).toSet,
    "clock-reads" -> MixedMethods.clockReads(measured, sites).map(_._1).toSet,
    "repeat-reads" -> MixedMethods.repeatReads(measured, sites, MixedMethods.rereadLines(path, source)).map(_._1).toSet)

  /** A marker ends a def line (`def f(...): T = { // must count: mixed`); one in a comment's text is none. */
  private val Marker = "^\\s+def .*// must (not )?count: (\\S+)$".r

  /** Every marker: (the marked method's key, its kind, whether it must count). */
  private lazy val markers: Seq[(String, String, Boolean)] =
    source.linesIterator.zipWithIndex.toSeq.flatMap { case (text, i) =>
      Marker.findFirstMatchIn(text).map { m =>
        val key = measured(path).find(_.method.startLine == i + 1).map(_.key).getOrElse(fail(s"line ${i + 1}: a marker on no def line"))
        (key, m.group(2), m.group(1) == null)
      }
    }

  "the fixture" should "hold a pair, a shape that must count and one that must not, for every kind" in {
    markers.groupBy(_._2).map { case (kind, ms) => kind -> ms.map(_._3).toSet } shouldBe
      Map("mixed" -> Set(true, false), "clock-reads" -> Set(true, false), "repeat-reads" -> Set(true, false))
  }

  "every marked method" should "count exactly as its marker says" in {
    val wrong = markers.collect { case (key, kind, must) if counted(kind)(key) != must =>
      s"$key ${if (must) "must count" else "must not count"} as $kind"
    }
    wrong shouldBe empty
  }
}
