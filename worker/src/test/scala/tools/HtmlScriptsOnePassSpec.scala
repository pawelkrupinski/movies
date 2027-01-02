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
  private val unclosed = "<script>x " * 30000

  "the script readers" should "find nothing on a page whose scripts never close" in {
    JsonLdBlocks.scripts(unclosed) shouldBe empty
    RottenTomatoesScorecard.criticsScore(unclosed) shouldBe None
  }

  it should "read such a page in one pass, not one pass per opening" taggedAs MeasuresPerformance in {
    tools.costs.CpuMeter.fastest(runs = 1) {
      JsonLdBlocks.scripts(unclosed)
      RottenTomatoesScorecard.criticsScore(unclosed)
    } should be < 1.second
  }
}
