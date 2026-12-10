package services.cinemas

import services.cinemas.common.ListingFeed
import clients.tools.ScriptedByUrlHttpFetch
import models.{FilmwebId, Multikino, WebediaTheaterId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.HttpFetch
import services.cinemas.common.{AggregatorUrls, CinemaScraper, DelegatingCinemaScraper, FallbackEligibility, ListingLedger, RetryingCinemaScraper, WebediaMarket, WebediaShowtimesClient}
import services.cinemas.pl.{CinemaCityClient, CinemaCityId, CinemaCityScraper, FilmwebCinemaId, FilmwebShowtimesClient, HeliosClient, MultikinoClient}
import services.movies.SingleCountryNormalizer.titleNormalizer

class FallbackEligibilitySpec extends AnyFlatSpec with Matchers {

  private val noHttp: HttpFetch = new ScriptedByUrlHttpFetch(_ => "")

  "CinemaScraper.listingFeed" should "be a chain's for the chain clients and the venue's own source by default" in {
    new MultikinoClient(noHttp, titles = titleNormalizer).listingFeed                                                shouldBe ListingFeed.Chain
    new HeliosClient(noHttp, titles = titleNormalizer, today = _root_.tools.SpecClock.PinnedDay).listingFeed                                                         shouldBe ListingFeed.Chain
    new CinemaCityScraper(new CinemaCityClient(noHttp, titles = titleNormalizer), CinemaCityId("1907"), Multikino).listingFeed     shouldBe ListingFeed.Chain
    ScriptedCinemaScraper(List(Right(Seq.empty))).listingFeed                              shouldBe ListingFeed.OwnSource
  }

  "FallbackEligibility" should "exclude chain scrapers" in {
    FallbackEligibility.eligible(new MultikinoClient(noHttp, titles = titleNormalizer)) shouldBe false
    FallbackEligibility.eligible(new HeliosClient(noHttp, titles = titleNormalizer, today = _root_.tools.SpecClock.PinnedDay))         shouldBe false
  }

  it should "exclude a Filmweb-fed primary (falling Filmweb back to Filmweb is moot)" in {
    val filmwebPrimary = new FilmwebShowtimesClient(noHttp, cinemaId = FilmwebCinemaId(1), cinema = Multikino)
    FallbackEligibility.eligible(filmwebPrimary) shouldBe false
  }

  it should "exclude a Filmweb-fed primary seen through a decorator (its listing source is forwarded, not its class)" in {
    val decorated = new RetryingCinemaScraper(new FilmwebShowtimesClient(noHttp, cinemaId = FilmwebCinemaId(1), cinema = Multikino), sleep = _ => ())
    decorated.listingFeed shouldBe ListingFeed.Filmweb
    FallbackEligibility.eligible(decorated) shouldBe false
  }

  it should "include an ordinary non-chain, non-Filmweb venue scraper" in {
    val ordinary: CinemaScraper = ScriptedCinemaScraper(List(Right(Seq.empty)), forCinema = Multikino)
    FallbackEligibility.eligible(ordinary) shouldBe true
  }

  // The chunk routing once matched the concrete type while the timeout decision asked the decorator, so a decorated
  // chunked venue was told it was chunked yet never routed to the chunk fan-out: one fetch(), and no timeout either.
  "CinemaScraper.chunkedScraper" should "be the chunked scraper itself, and through any decorator its delegate's" in {
    val chunked = new WebediaShowtimesClient(noHttp, WebediaMarket.Spain, WebediaTheaterId("E0001"), Multikino, today = _root_.tools.SpecClock.PinnedDay)
    val decorated: DelegatingCinemaScraper = new DelegatingCinemaScraper(chunked) { def fetch()(using ListingLedger) = chunked.fetch() }
    chunked.chunkedScraper                                  shouldBe Some(chunked)
    decorated.chunkedScraper                                shouldBe Some(chunked)
    new RetryingCinemaScraper(decorated, sleep = _ => ()).chunkedScraper     shouldBe Some(chunked)
    ScriptedCinemaScraper(List(Right(Seq.empty))).chunkedScraper shouldBe None
  }

  "AggregatorUrls.isFilmwebFilmUrl" should "recognise the film pages the Filmweb client builds and nothing else" in {
    AggregatorUrls.isFilmwebFilmUrl(FilmwebShowtimesClient.filmPageUrl(FilmwebId(123))) shouldBe true
    AggregatorUrls.isFilmwebFilmUrl("https://kinomuza.pl/film/123")            shouldBe false
  }
}
