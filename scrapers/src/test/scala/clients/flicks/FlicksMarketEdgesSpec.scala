package clients.flicks

import clients.tools.ScriptedByUrlHttpFetch
import models.{FlicksCinemaSlug, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.{FlicksClient, FlicksFilmPages, FlicksMarket}

import java.time.LocalDate

/** What a Flicks market and venue state about themselves: the host its pace gate keys on, the hosts whose film pages
 *  link the catalogues, its /uptime row, the slug off a film page URL and the failure of a page that is no programme. */
class FlicksMarketEdgesSpec extends AnyFlatSpec with Matchers {

  "A Flicks market" should "name the host its site is served from" in {
    FlicksMarket.UnitedKingdom.host shouldBe "www.flicks.co.uk"
    FlicksMarket.UnitedStates.host  shouldBe "www.flicks.us"
  }

  "The Flicks film pages" should "link the catalogues Letterboxd and Rotten Tomatoes from every market's host" in {
    FlicksFilmPages.CatalogueLinkPages.hosts   shouldBe Set("www.flicks.co.uk", "www.flicks.us")
    FlicksFilmPages.CatalogueLinkPages.sources shouldBe Set("letterboxd", "rt")
  }

  "A Flicks venue" should "report its film pages' /uptime row under its market's name" in {
    def client(market: FlicksMarket) = new FlicksClient(new ScriptedByUrlHttpFetch(_ => ""), FlicksCinemaSlug("slug"), UkRoster("OdeonNorwich"), market,
      detailHttp = new ScriptedByUrlHttpFetch(_ => ""), today = LocalDate.of(2026, 10, 6))
    client(FlicksMarket.UnitedStates).enrichmentServiceOverride shouldBe Some("Flicks US Enrichment")
    client(FlicksMarket.UnitedKingdom).enrichmentServiceOverride shouldBe Some("Flicks UK Enrichment")
  }

  "FlicksClient.slugOf" should "take the slug off a film page URL, and nothing off anything else" in {
    FlicksClient.slugOf("https://www.flicks.us/movie/a-night-at-the-opera/") shouldBe "a-night-at-the-opera"
    FlicksClient.slugOf("https://www.flicks.us/cinema/somewhere/") shouldBe ""
  }

  "FlicksClient.schedulePlan" should "fail, naming the venue, on a page with neither day tabs nor a timetable block" in {
    val failure = the[IllegalStateException] thrownBy
      FlicksClient.schedulePlan("<html><body>nothing</body></html>", LocalDate.of(2026, 10, 6), FlicksCinemaSlug("odeon-norwich"))
    failure.getMessage shouldBe "Flicks programme page for 'odeon-norwich' carried no timetable block"
  }
}
