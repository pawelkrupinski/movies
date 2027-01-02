package tools

import testsupport.SourceTrees
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A scraper's code holds no calendar day as text that will one day be past. Cinema City's client asked its API for the
 * days `until/2027-01-01`, a "far future" that arrived: from that evening all 36 venues read as empty, with no failure to
 * alert on. A bound comes from `ScrapeHorizon` and the venue's today, or, where the request must stay the same every
 * day, is one no run will live to see (2090 on).
 */
class NoDatedBoundInScrapersSpec extends AnyFlatSpec with Matchers {

  import ScalaSourceScan.{codeOf, scalaFiles}

  private val ClientRoot = SourceTrees("scrapers/src/main/scala/services/cinemas")
  /** The day is the whole text or one part of a URL; a sentence that dates a past event is no bound. */
  private val DatedText  = """"(?:[^"\n]*[/=])?20[0-8]\d-\d{2}-\d{2}(?:[/?&][^"\n]*)?"""".r

  private def datedLines(code: String): Seq[Int] =
    DatedText.findAllMatchIn(code).map(m => code.substring(0, m.start).count(_ == '\n') + 1).toSeq

  "the matcher" should "catch a day that will pass, and no open-ended or computed one" in {
    datedLines("""private val FarFuture  = "2027-01-01"""") shouldBe Seq(1)
    datedLines("""s"$Base/until/2031-12-31?lang=pl"""") shouldBe Seq(1)
    datedLines(""""it has answered 403 since 2026-12-02 (retired)"""") shouldBe empty
    datedLines("""private val OpenEnded = "2099-12-31"""") shouldBe empty
    datedLines("""s"$Base/until/${today.plusYears(1)}"""") shouldBe empty
  }

  "the cinema clients" should "ask for no day written into their code" in {
    val sources = scalaFiles(ClientRoot)
    sources.size should be > 100
    val found = sources.flatMap(path => datedLines(codeOf(path)).map(line => s"$path:$line"))
    withClue(s"a day written into a scraper passes; take it from ScrapeHorizon and today:\n${found.mkString("\n")}\n")(found shouldBe empty)
  }
}
