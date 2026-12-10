package services.cinemas.common

import models.{Cinema, Multikino, KinoMikro}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.StubCinemaScraper
import services.scrapes.ListingCover

/** Which cover a scraped venue gets: the decision `ScrapeWiring` used to make inline. */
class ClosureCoversSpec extends AnyFlatSpec with Matchers {

  private def scraper(venue: Cinema, feed: ListingFeed, page: Option[String] = None): CinemaScraper =
    new StubCinemaScraper(cinema = venue, sourceUrl = page) { override def listingFeed: ListingFeed = feed }

  private val filmwebOnly = scraper(KinoMikro, ListingFeed.Filmweb, Some("https://filmweb.example/k"))
  private val ownSite    = scraper(Multikino, ListingFeed.OwnSource, Some("https://multikino.example/"))

  "ClosureCovers.filmwebOnlyNames" should "name a venue only when every one of its scrapers reads Filmweb" in {
    ClosureCovers.filmwebOnlyNames(Seq(filmwebOnly, ownSite)) shouldBe Set(KinoMikro.displayName)
    ClosureCovers.filmwebOnlyNames(Seq(filmwebOnly, scraper(KinoMikro, ListingFeed.OwnSource))) shouldBe Set.empty
    ClosureCovers.filmwebOnlyNames(Nil) shouldBe Set.empty
  }

  "ClosureCovers.candidates" should "rank a fallback over Filmweb-only over its primary page alone, keeping the page" in {
    val covered = ClosureCovers.candidates(Seq(filmwebOnly, ownSite), s => s.cinema == KinoMikro)
    covered.map(c => c.cinema -> c.cover) shouldBe Seq(KinoMikro -> ListingCover.Fallback, Multikino -> ListingCover.PrimaryAlone)
    val bare = ClosureCovers.candidates(Seq(filmwebOnly, ownSite), _ => false)
    bare.map(c => c.cinema -> c.cover) shouldBe Seq(KinoMikro -> ListingCover.FilmwebOnly, Multikino -> ListingCover.PrimaryAlone)
    bare.map(_.page) shouldBe Seq(Some("https://filmweb.example/k"), Some("https://multikino.example/"))
  }
}
