package quality

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The Scala `mixed` rows: a method holding an effect site (`sbt effectSites`' lines) whose cyclomatic complexity
 *  reaches the design rules' limit is one; the split shape -- a pure decision and a thin orchestrator -- is none, nor is
 *  a composition root's `main`. */
class MixedMethodsSpec extends AnyFlatSpec with Matchers {

  private val path = "worker/src/main/scala/a/Refresher.scala"
  private val source =
    """package a
      |
      |final class MixedRefresher(stamps: Stamps) {
      |  def refresh(counts: Seq[Int]): Int = {
      |    val at = stamps.now()
      |    if (counts.isEmpty) 0 else if (at > 10) counts.sum else counts.size
      |  }
      |  def each(counts: Seq[Int]): Seq[Int] =
      |    counts.map { c =>
      |      if (c > 0 && stamps.now() > 10) c else if (c < -5) -c else 0
      |    }
      |}
      |
      |object Refresh {
      |  def decide(counts: Seq[Int], at: Long): Int = if (counts.isEmpty) 0 else if (at > 10) counts.sum else counts.size
      |}
      |final class SplitRefresher(stamps: Stamps) {
      |  def refresh(counts: Seq[Int]): Int = Refresh.decide(counts, stamps.now())
      |}
      |
      |object Tool {
      |  def main(args: Array[String]): Unit = {
      |    val at = System.nanoTime
      |    if (args.isEmpty) println("none") else if (at > 0) println(args.head)
      |  }
      |}
      |""".stripMargin

  private def site(line: Int) = MixedMethods.Site(path, line, "a.X#m", "a.Stamps#now -> java.time.Clock#instant")
  /** The effect sites of the source: every `stamps.now()` and the `main`'s clock read. */
  private val sites = Seq(5, 10, 18, 23).map(site)
  private lazy val measured = QualityReport.measure(Seq(QualityReport.SourceFile(path, source)))
  private lazy val mixed = MixedMethods.of(measured, sites, threshold = 3)

  "a mixed row" should "be a method that holds an effect site and decides, its lambda's site its own" in {
    mixed.map(m => m.key -> m.cyclomatic) shouldBe Seq(s"$path:MixedRefresher.each" -> 4, s"$path:MixedRefresher.refresh" -> 3)
    mixed.map(_.site.line) shouldBe Seq(10, 5)
  }

  it should "be none for the split shape (a pure decision, a thin orchestrator) nor for a composition root's main" in {
    mixed.map(_.key).filter(k => k.contains("Refresh.") || k.contains("SplitRefresher") || k.contains("Tool")) shouldBe empty
  }

  it should "need the limit: one decision fewer is no row, and no site no row" in {
    MixedMethods.of(measured, sites, threshold = 4).map(_.key) shouldBe Seq(s"$path:MixedRefresher.each")
    MixedMethods.of(measured, Nil, threshold = 3) shouldBe empty
  }

  "the rows" should "hold the limit 0 and each mixed method at its cyclomatic complexity" in {
    MixedMethods.rows(mixed) shouldBe Seq("limit\tmixed\t0", s"mixed\t$path:MixedRefresher.each\t4", s"mixed\t$path:MixedRefresher.refresh\t3")
  }

  "the effect sites file and the design rules table" should "be read, a malformed line left out" in {
    MixedMethods.sites(Seq(s"$path\t5\ta.X#m\tjava.time.Clock#instant", "", "garbled")) shouldBe
      Seq(MixedMethods.Site(path, 5, "a.X#m", "java.time.Clock#instant"))
    MixedMethods.threshold(Seq("# x", "limit\tcognitive\t10\tscala", "limit\tmixed-cyclomatic\t3\tscala py js")) shouldBe 3
    an[IllegalStateException] should be thrownBy MixedMethods.threshold(Seq("limit\tcognitive\t10\tscala"))
  }

  "the ranked list" should "rank each module's mixed methods, most complex first, a long path cut to its ends" in {
    MixedMethods.ranked(mixed) shouldBe Seq("module\trank\tmethod\tat\tcyclomatic\teffect",
      s"worker\t1\t$path:MixedRefresher.each\t$path:8\t4\ta.Stamps#now -> java.time.Clock#instant (line 10)",
      s"worker\t2\t$path:MixedRefresher.refresh\t$path:4\t3\ta.Stamps#now -> java.time.Clock#instant (line 5)")
    MixedMethods.shortened("a -> b -> c -> d") shouldBe "a -> b -> ... -> d"
  }
}
