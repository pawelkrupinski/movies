package quality

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A family of implementations, measured as one (the owner, 2026-12-14; CLAUDE.md, "A family of implementations is reviewed as
 *  one"): a clean family scores low; one holding a repeated predicate, a fake copying the production logic and a decorator
 *  bypassing its forwarding base scores high, each finding named. */
class FamiliesSpec extends AnyFlatSpec with Matchers {

  private def measured(sources: Families.Source*): Seq[Families.Health] =
    Families.measure(sources, _.map(s => s -> Families.read(s)))._1

  private def prod(path: String, text: String) = Families.Source(path, text, production = true)
  private def test(path: String, text: String) = Families.Source(path, text, production = false)

  private val limits = Families.Limits.Default

  /** The overload predicate, copied: the same shape in every member that classifies (the HttpFetch case). */
  private val overloaded =
    """  private def overloaded(error: Throwable): Boolean = error match {
      |    case e: java.io.IOException => e.getMessage.contains("429") || e.getMessage.contains("503")
      |    case e: java.util.concurrent.CompletionException => overloaded(e.getCause)
      |    case _ => false
      |  }
      |""".stripMargin

  private val port =
    """package tools
      |
      |trait Fetch {
      |  def get(url: String): String
      |}
      |
      |abstract class ForwardingFetch(delegate: Fetch) extends Fetch {
      |  def get(url: String): String = delegate.get(url)
      |}
      |""".stripMargin

  private def member(name: String, body: String, header: String = "extends Fetch") =
    s"package tools\n\nfinal class $name $header {\n$body}\n"

  "a family of distinct members" should "score low and be no row" in {
    val members = (1 to 5).map(n => prod(s"m/src/main/scala/tools/M$n.scala", member(s"M$n", s"  def get(url: String): String = url.take($n)\n")))
    val health = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*)
    val fetch = health.find(_.family.root.id == "tools.Fetch").get
    fetch.members shouldBe 5
    fetch.score shouldBe 0
    Families.rows(health, limits).filter(_.startsWith("family\t")) shouldBe empty
  }

  "a family with a repeated predicate, a fake copying it and a bypassing decorator" should "score high, each finding named" in {
    val members = Seq(
      prod("m/src/main/scala/tools/Real.scala", member("Real", "  def get(url: String): String = try url catch { case e: Throwable if overloaded(e) => \"\" }\n" + overloaded)),
      prod("m/src/main/scala/tools/Retrying.scala", member("Retrying", "  override def get(url: String): String = try super.get(url) catch { case e: Throwable if overloaded(e) => super.get(url) }\n" + overloaded,
        "(delegate: Fetch) extends ForwardingFetch(delegate)")),
      test("m/src/test/scala/tools/CountingSpec.scala", member("Counting", "  var calls = 0\n  def get(url: String): String = { calls += 1; if (overloaded(new RuntimeException)) \"\" else delegate.get(url) }\n" + overloaded,
        "(delegate: Fetch) extends Fetch")),
      prod("m/src/main/scala/tools/Fixed.scala", member("Fixed", "  def get(url: String): String = \"fixed\"\n")),
      test("m/src/test/scala/tools/Empty.scala", member("Empty", "  def get(url: String): String = \"\"\n")))
    val health = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*)
    val fetch = health.find(_.family.root.id == "tools.Fetch").get
    fetch.concepts.map(_.name) shouldBe Seq("overloaded")
    fetch.conceptCount shouldBe 2
    fetch.forwardingBases.map(_.name) shouldBe Seq("ForwardingFetch")
    fetch.bypassing.map(_.name) shouldBe Seq("Counting")
    fetch.drifting.map(_._1.name).distinct shouldBe Seq("Counting")
    fetch.score should be > limits.score
    val rows = Families.rows(health, limits)
    rows should contain(s"family\ttools.Fetch\t${fetch.score}")
    rows should contain allOf ("family-concepts\ttools.Fetch\t2", "family-bypass\ttools.Fetch\t1", "family-drift\ttools.Fetch\t1")
    val explained = Families.explained(health, limits)
    explained.exists(l => l.startsWith("family\ttools.Fetch\tbypass\tm/src/test/scala/tools/CountingSpec.scala:")) shouldBe true
    explained.exists(l => l.startsWith("family\ttools.Fetch\tconcept\t") && l.endsWith("overloaded in 3 members")) shouldBe true
    Families.report(health, limits).mkString("\n") should include("overloaded x3")
  }

  "two members sharing a block of 30 tokens" should "be a clone between members, a fake's a drift" in {
    val block = "    val parts = url.split('/').toList.filter(_.nonEmpty).map(_.trim.toLowerCase).distinct.sorted.mkString(\"|\")\n"
    val members = (1 to 3).map(n => prod(s"m/src/main/scala/tools/C$n.scala", member(s"C$n", s"  def get(url: String): String = {\n${block}    parts.take($n)\n  }\n"))) :+
      test("m/src/test/scala/tools/Copy.scala", member("Copy", s"  def get(url: String): String = {\n${block}    parts\n  }\n"))
    val fetch = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*).find(_.family.root.id == "tools.Fetch").get
    fetch.cloneCount shouldBe 3
    fetch.drift shouldBe 1
  }

  "a registry" should "be no family: its members hold values, not behaviour" in {
    val roster = "package models\n\ntrait Venue {\n  def name: String\n}\n" +
      (1 to 6).map(n => s"object V$n extends Venue { val name = \"v$n\" }\n").mkString
    measured(prod("m/src/main/scala/models/Venue.scala", roster)).map(_.family.root.id) should not contain "models.Venue"
  }

  "one set of members under several roots" should "be one family" in {
    val roots = "package q\n\ntrait Consumer { def take(): Int }\ntrait Producer { def put(n: Int): Unit }\n" +
      (1 to 5).map(n => s"final class Q$n extends Consumer with Producer { def take(): Int = $n; def put(n: Int): Unit = () }\n").mkString
    measured(prod("m/src/main/scala/q/Queues.scala", roots)).map(_.family.root.id) shouldBe Seq("q.Consumer")
  }

  "a parent named like a companion object" should "resolve to the trait, never the object" in {
    val text = "package p\n\ntrait Scraper { def run(): Int }\nobject Scraper { val none = 0 }\n" +
      (1 to 5).map(n => s"final class S$n extends Scraper { def run(): Int = $n }\n").mkString
    measured(prod("m/src/main/scala/p/Scraper.scala", text)).find(_.family.root.id == "p.Scraper").map(_.members) shouldBe Some(5)
  }

  "a sub-abstraction" should "fold into the topmost abstraction's family, as one of its bases" in {
    val text = "package p\n\ntrait Port { def get(): Int }\ntrait GetOnly extends Port { def only: Int }\n" +
      (1 to 5).map(n => s"final class G$n extends GetOnly { def get(): Int = $n; def only: Int = $n }\n").mkString
    val health = measured(prod("m/src/main/scala/p/Port.scala", text))
    health.map(_.family.root.id) shouldBe Seq("p.Port")
    health.head.family.bases.map(_.name) shouldBe Seq("GetOnly")
  }

  "the limits" should "be the design rules table's" in {
    val table = Seq(Paths.get("test/resources/design-rules.tsv"), Paths.get("../test/resources/design-rules.tsv")).find(Files.exists(_)).get
    Families.Limits.of(Files.readAllLines(table).asScala.toSeq) shouldBe Families.Limits.Default
  }

  "the sources" should "be the deployed modules' production Scala and every test tree's" in {
    val root: Path = Files.createTempDirectory("families")
    Seq("web/src/main/scala/A.scala", "web/src/test/scala/BSpec.scala", "testkit/src/main/scala/C.scala").foreach { p =>
      Files.createDirectories(root.resolve(p).getParent)
      Files.writeString(root.resolve(p), "object X\n")
    }
    Families.sources(root).map(s => s.path -> s.production) shouldBe
      Seq("web/src/main/scala/A.scala" -> true, "testkit/src/main/scala/C.scala" -> false, "web/src/test/scala/BSpec.scala" -> false)
  }
}
