package services.alerts

import models.{FlicksCinemaSlug, WebediaTheaterId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.ChainFlicksFallback.FlicksFallback
import services.cinemas.common.{FallbackAfter, FlicksMarket}
import services.cinemas.de.GermanFeed

/** Which feed serves a venue once its own scrape keeps failing, and when: the decision `ScrapeWiring` used to make inline. */
class FallbackSourceSpec extends AnyFlatSpec with Matchers {

  private val flicks   = FlicksFallback(FlicksMarket.UnitedStates, FlicksCinemaSlug("amc-1"))
  private val feeds    = Seq(GermanFeed.Filmstarts(WebediaTheaterId("F1")), GermanFeed.Kinoprogramm("k/1"))
  private val theater  = WebediaTheaterId("E0433")

  private def choose(flicks: Option[FlicksFallback] = None, german: Option[Seq[GermanFeed]] = None, primary: FallbackAlert.Primary = FallbackAlert.Primary.OwnSite,
                     spanish: Option[WebediaTheaterId] = None, filmweb: FallbackSource.FilmwebListing = FallbackSource.FilmwebListing.Unlisted) =
    FallbackSource.choose(flicks, german, primary, spanish, filmweb)

  "FallbackSource.choose" should "rank Flicks over the German chain over SensaCine over Filmweb" in {
    choose(Some(flicks), Some(feeds), spanish = Some(theater), filmweb = FallbackSource.FilmwebListing.Lists) shouldBe Some(FallbackSource.Flicks(flicks))
    choose(None, Some(feeds), spanish = Some(theater), filmweb = FallbackSource.FilmwebListing.Lists) shouldBe Some(FallbackSource.German(feeds, FallbackAlert.Primary.OwnSite))
    choose(spanish = Some(theater), filmweb = FallbackSource.FilmwebListing.Lists) shouldBe Some(FallbackSource.SensaCine(theater))
    choose(filmweb = FallbackSource.FilmwebListing.Lists) shouldBe Some(FallbackSource.Filmweb)
    choose() shouldBe None
  }

  "A fallback source" should "name itself and say when it takes over" in {
    FallbackSource.Flicks(flicks).name shouldBe "Flicks"
    FallbackSource.German(feeds, FallbackAlert.Primary.OwnSite).name shouldBe "Filmstarts → Kinoprogramm"
    FallbackSource.German(feeds.drop(1), FallbackAlert.Primary.OwnSite).name shouldBe "Kinoprogramm"
    FallbackSource.German(feeds, FallbackAlert.Primary.OwnSite).after shouldBe FallbackAfter.FailedRuns(3)
    FallbackSource.SensaCine(theater).after shouldBe FallbackAfter.FailedRuns(2)
    FallbackSource.Filmweb.after shouldBe a[FallbackAfter.FailingFor]
  }

  it should "page for an own-site primary, except an aggregator primary of a German chain, a peer of its fallback" in {
    FallbackSource.German(feeds, FallbackAlert.Primary.PeerListing).primary shouldBe FallbackAlert.Primary.PeerListing
    FallbackSource.German(feeds, FallbackAlert.Primary.OwnSite).primary shouldBe FallbackAlert.Primary.OwnSite
    FallbackSource.Filmweb.primary shouldBe FallbackAlert.Primary.OwnSite
  }
}
