package clients.enrichment

import clients.tools.{FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.MetacriticClient

/** Covers existing behaviour; no production change. The search reads [[MetacriticClientSpec]] leaves out. */
class MetacriticSearchSpec extends AnyFlatSpec with Matchers {

  "search" should "list nothing for a blank title, sending no request" in {
    new MetacriticClient(FailingHttpFetch.Unexpected).search("   ") shouldBe empty
  }

  "parseSearchResults" should "skip a result that is not under /movie/" in {
    val html =
      """<html><body>
        |<a href="/tv/top-gun-show/" class="c-search-item search-item__content"><p class="c-search-item__title">Top Gun Show</p><span>July 22, 1986</span></a>
        |<a href="/movie/top-gun/" class="c-search-item search-item__content"><p class="c-search-item__title">Top Gun</p><span>May 16, 1986</span></a>
        |</body></html>""".stripMargin
    new MetacriticClient(new ScriptedByUrlHttpFetch(_ => html)).parseSearchResults(html).map(_.slug) shouldBe Seq("top-gun")
  }
}
