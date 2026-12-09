package tools

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import kinowo.build.{ClassReferences, MixedEffects}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The measures' negative fixtures, first half (tools.measurefixture, FalsePositives.scala): the effect sites
 *  project/MixedEffects.scala reads from their class files are exactly test/resources/measure-fixtures/effect-sites.tsv,
 *  the sites quality's MeasureFixturesSpec runs the rows' measures over. A change to the fixture or to the effect sites'
 *  reading shows here first; the failure prints the rows to write to the file. */
class MeasureFixturesSpec extends AnyFlatSpec with Matchers {

  private val fixture = "tools.measurefixture"
  private val path = "common/src/test/scala/tools/measurefixture/FalsePositives.scala"
  private val golden = "test/resources/measure-fixtures/effect-sites.tsv"

  /** A repository path, from the module's directory or the repository's (where the test runs). */
  private def repository(relative: String): Path = Seq(Paths.get(relative), Paths.get("..", relative)).find(Files.exists(_)).get

  private lazy val sites: Seq[String] = {
    val dir = Paths.get(getClass.getResource("/" + fixture.replace('.', '/')).toURI)
    val classes = Files.list(dir).iterator.asScala.toSeq.filter(_.toString.endsWith(".class")).map(p => ClassReferences.read(Files.readAllBytes(p)))
    MixedEffects.sites(Seq(MixedEffects.Source(path, classes)), Nil).map(_.row).sorted
  }

  "the fixture's effect sites" should "be the sites file quality's measures read" in {
    val expected = Files.readAllLines(repository(golden)).asScala.toSeq.filterNot(l => l.isEmpty || l.startsWith("#"))
    withClue(s"write these rows to $golden:\n${sites.mkString("\n")}\n") { sites shouldBe expected }
  }

  it should "mark each pair's tell: the armed task `through`, the PeriodicLoop run `body`, the adapter's stamp `stamping`" in {
    val rows = sites.map(_.split("\t", -1).toSeq)
    rows.filter(_(2).startsWith(s"$fixture.Arming$$#armed")).map(_(6)) shouldBe Seq("through")
    rows.filter(_(2).startsWith(s"$fixture.Ticking$$#armed$$$$anonfun")).map(_(6)) shouldBe Seq("body")
    rows.filter(r => r(2) == s"$fixture.Stamping#appended").map(r => r(4) -> r(5)) shouldBe
      Seq(s"$fixture.FileJournal#append" -> "stamping", "java.time.Clock#instant" -> "")
  }

  /** A class marker ends a class line (`final class X(...) { // must count: construction-io`). */
  private val ClassMarker = "^final class (\\w+).*// must (not )?count: construction-io$".r

  "the construction pair" should "count exactly as its class markers say, a shape and its twin" in {
    val dir = Paths.get(getClass.getResource("/" + fixture.replace('.', '/')).toURI)
    val classes = Files.list(dir).iterator.asScala.toSeq.filter(_.toString.endsWith(".class")).map(p => ClassReferences.read(Files.readAllBytes(p)))
    val built = MixedEffects.constructionSites(Seq(MixedEffects.Source(path, classes)), Nil).map(_.typeName.stripPrefix(fixture + ".")).toSet
    val markers = Files.readAllLines(repository(path)).asScala.toSeq.flatMap(l => ClassMarker.findFirstMatchIn(l).map(m => m.group(1) -> (m.group(2) == null)))
    markers.map(_._2).toSet shouldBe Set(true, false)
    markers.filter { case (name, must) => built(name) != must } shouldBe empty
  }
}
