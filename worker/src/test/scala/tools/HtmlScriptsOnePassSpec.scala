package tools

import tools.costs.MeasuresPerformance
import services.enrichment.scraping.RottenTomatoesScorecard
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.DurationInt

/** The readers over [[HtmlScripts]] cost one pass of a page, whatever the page holds (the scan's own answers: common's `HtmlScriptsSpec`). */
class HtmlScriptsOnePassSpec extends AnyFlatSpec with Matchers {

  // The regex's lazy body tried its closing at every character after every opening: a page whose
  // openings never close cost each opening a scan to the end of the page, so 30,000 of them took tens
  // of seconds. One pass over 300 kB is milliseconds of CPU; the bound leaves two orders of magnitude.
  "the script readers" should "read a page whose scripts never close in one pass, not one pass per opening" taggedAs MeasuresPerformance in {
    val html = "<script>x " * 30000
    JsonLdBlocks.scripts(html) shouldBe empty
    RottenTomatoesScorecard.criticsScore(html) shouldBe None
    tools.costs.CpuMeter.fastest(runs = 1) {
      JsonLdBlocks.scripts(html)
      RottenTomatoesScorecard.criticsScore(html)
    } should be < 1.second
  }
}
