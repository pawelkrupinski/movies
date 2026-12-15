package quality

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A family of implementations, measured as one (the owner, 2026-12-14; CLAUDE.md, "A family of implementations is reviewed as
 *  one"): a clean family scores low however large, its canned stubs and shared constructor shape no smell ("large number of impls
 *  doesn't need to mean its bad"); a small one holding a repeated predicate, a fake copying the production logic and a decorator
 *  bypassing its forwarding base scores high, each finding named, its dominant component and top members said. */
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

  "a family of distinct members" should "score low and still be a frozen row" in {
    val members = (1 to 5).map(n => prod(s"M$n.scala", member(s"M$n", s"  def get(url: String): String = url.take($n)\n")))
    val health = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*)
    val fetch = health.find(_.family.root.id == "tools.Fetch").get
    fetch.members shouldBe 5
    fetch.score shouldBe 0
    // every measured family is frozen, clean ones too (the owner, 2026-12-15): a clean family may not drift up to the limit unseen
    Families.rows(health, limits).filter(_.startsWith("family")) shouldBe Seq("family\ttools.Fetch\t0")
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
    fetch.conceptCount shouldBe 1 // one concept, however many members copy it
    fetch.forwardingBases.map(_.name) shouldBe Seq("ForwardingFetch")
    fetch.bypassing.map(_.name) shouldBe Seq("Counting")
    fetch.drifting.flatMap(_.fakes.map(_.name)).distinct shouldBe Seq("Counting")
    fetch.scenario shouldBe 1 // Empty: a canned answer
    fetch.judged shouldBe 4
    fetch.score should be > limits.score
    fetch.dominant shouldBe Some("family-drift")
    val rows = Families.rows(health, limits)
    rows should contain(s"family\ttools.Fetch\t${fetch.score}")
    rows should contain allOf ("family-concepts\ttools.Fetch\t1", "family-bypass\ttools.Fetch\t1", s"family-drift\ttools.Fetch\t${fetch.drift}")
    val explained = FamilyReport.explained(health, limits)
    explained.exists(l => l.startsWith("family\ttools.Fetch\tbypass\tm/src/test/scala/tools/CountingSpec.scala:")) shouldBe true
    explained.exists(l => l.startsWith("family\ttools.Fetch\tconcept\t") && l.endsWith("overloaded in 3 members")) shouldBe true
    explained.exists(l => l.startsWith("family\ttools.Fetch\tdominant\t") && l.contains("drift: ")) shouldBe true
    explained.find(_.startsWith("family\ttools.Fetch\tcontributor\t")).exists(_.contains("Counting (test)")) shouldBe true
    FamilyReport.report(health, limits).mkString("\n") should include("| drift |")
  }

  /** A production member of the big clean family: its own constructor shape and a body of its own (`n` makes it distinct). */
  private def scraper(n: Int) =
    prod(s"S$n.scala", member(s"S$n", s"  def get(url: String): String = url.drop($n).take(${n * 7}).reverse\n",
      "(source: java.net.URI, origin: String, venue: String, clock: () => java.time.Instant) extends Fetch"))

  /** A spec's stub: one canned answer, the same shape in every spec. */
  private def stub(n: Int) =
    test(s"Stub${n}Spec.scala", member(s"Stub$n", "  def get(url: String): String = \"<html><body>canned listing page</body></html>\"\n  def more: Seq[String] = Seq(\"a\", \"b\", \"c\", \"d\", \"e\", \"f\")\n"))

  "a big clean family -- many members sharing a constructor header, many canned stubs of one shape --" should "score low" in {
    val health = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: ((1 to 40).map(scraper) ++ (1 to 20).map(stub))*)
    val fetch = health.find(_.family.root.id == "tools.Fetch").get
    fetch.members shouldBe 60
    fetch.scenario shouldBe 20
    fetch.clones shouldBe empty // the shared header and the canned stubs hold no logic
    fetch.score should be <= limits.score
    Families.rows(health, limits).filter(_.startsWith("family\t")) shouldBe Seq(s"family\ttools.Fetch\t${fetch.score}")
    Families.past(health, limits) shouldBe empty // below the work list's line
  }

  "a family doubled with the same mix of members" should "keep its score: the score is a density" in {
    def family(copies: Int) = {
      val pairs = (1 to copies).flatMap { k =>
        // each pair its own predicate: other constants throughout, so the pairs share no clone with each other
        val predicate = s"  private def busy$k(code: Int): Boolean = code == ${420 + k} || code == ${500 + k} || code == ${510 + k} || (code >= ${520 + k} && code <= ${530 + k})\n"
        Seq(prod(s"P${k}a.scala", member(s"P${k}a", s"  def get(url: String): String = if (busy$k(url.length)) \"\" else url\n$predicate")),
          prod(s"P${k}b.scala", member(s"P${k}b", s"  def get(url: String): String = if (busy$k(url.size)) url else \"\"\n$predicate"))) ++
          (1 to 8).map(n => prod(s"Q$k$n.scala", member(s"Q$k$n", s"  def get(url: String): String = url.take(${k * 100 + n})\n")))
      }
      measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: pairs*).find(_.family.root.id == "tools.Fetch").get
    }
    val (single, double) = (family(1), family(2))
    double.members shouldBe 2 * single.members
    double.smell shouldBe 2 * single.smell
    double.score shouldBe single.score
  }

  "a small family with one copied predicate and a fake re-implementing it" should "score high" in {
    val members = Seq(
      prod("m/src/main/scala/tools/A.scala", member("A", "  def get(url: String): String = if (overloaded(new RuntimeException(url))) \"\" else url\n" + overloaded)),
      prod("m/src/main/scala/tools/B.scala", member("B", "  def get(url: String): String = if (overloaded(new IllegalStateException(url))) url else \"\"\n" + overloaded)),
      prod("m/src/main/scala/tools/C.scala", member("C", "  def get(url: String): String = url.reverse\n")),
      prod("m/src/main/scala/tools/D.scala", member("D", "  def get(url: String): String = url.trim\n")),
      test("m/src/test/scala/tools/FakeSpec.scala", member("Fake", "  def get(url: String): String = if (overloaded(new Exception)) \"busy\" else url\n" + overloaded)))
    val fetch = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*).find(_.family.root.id == "tools.Fetch").get
    fetch.drift should be >= 1
    fetch.score should be > limits.score
  }

  "a family migrating onto a forwarding base it just gained" should "not pass the limit on bypass alone: bypass is a share" in {
    val wrappers = (1 to 6).map(n => prod(s"W$n.scala", member(s"W$n", s"  def get(url: String): String = delegate.get(url).take($n)\n", "(delegate: Fetch) extends Fetch")))
    val fetch = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: wrappers*).find(_.family.root.id == "tools.Fetch").get
    fetch.bypassing.size shouldBe 6
    fetch.bypassShare shouldBe 1.0
    fetch.score should be <= limits.score
    val past = Families.Limits(5, 3, 5) // past a lower limit, the measure names the rows and the members to fix
    FamilyReport.pastLines(Seq(fetch), past) shouldBe Seq(
      "family tools.Fetch past 5 (rows: family 20, family-bypass 6): bypass: 6 of 6 wrapping members bypass ForwardingFetch (W1, W2); " +
        "fix first: W1 W1.scala:3 (2), W2 W2.scala:3 (2), W3 W3.scala:3 (2)")
  }

  "a stub of canned answers" should "be scenario data; one holding a branch or a computation should not" in {
    def logic(body: String) =
      Families.read(test("m/src/test/scala/tools/X.scala", member("X", body))).toOption.get.find(_.name == "X").get.scenario
    logic("  def get(url: String): String = ???\n") shouldBe true
    logic("  def get(url: String): String = \"canned\"\n  val pages = Map(\"a\" -> Seq(1, 2), \"b\" -> Nil)\n") shouldBe true
    logic("  def get(url: String): String = if (url.isEmpty) \"\" else url\n") shouldBe false
    logic("  def get(url: String): String = url + \"/\"\n") shouldBe false
  }

  "two members sharing a block of 30 tokens" should "be a clone between members, a fake's a drift" in {
    val block = "    val parts = url.split('/').toList.filter(p => p.nonEmpty && p != \"..\").map(_.trim.toLowerCase(java.util.Locale.ROOT)).distinct.sorted.mkString(\"|\")\n"
    val members = (1 to 3).map(n => prod(s"C$n.scala", member(s"C$n", s"  def get(url: String): String = {\n${block}    parts.take($n)\n  }\n"))) :+
      test("m/src/test/scala/tools/Copy.scala", member("Copy", s"  def get(url: String): String = {\n${block}    parts\n  }\n"))
    val fetch = measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*).find(_.family.root.id == "tools.Fetch").get
    fetch.clones should not be empty
    fetch.drift should be >= 1
  }

  "a block every member shares that holds no logic" should "be no clone: the family's shape, not a copy" in {
    val header = "    val parts = url.split('/').toList.map(_.trim).map(_.toLowerCase(java.util.Locale.ROOT)).distinct.sorted.mkString(\"|\")\n"
    val members = (1 to 4).map(n => prod(s"H$n.scala", member(s"H$n", s"  def get(url: String): String = {\n${header}    parts.take($n)\n  }\n")))
    measured(prod("m/src/main/scala/tools/Fetch.scala", port) +: members*).find(_.family.root.id == "tools.Fetch").get.clones shouldBe empty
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
