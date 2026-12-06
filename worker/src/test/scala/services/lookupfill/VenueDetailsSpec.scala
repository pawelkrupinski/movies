package services.lookupfill

import java.nio.file.{Files, Path}
import java.time.LocalDate

import clients.tools.ScriptedByUrlHttpFetch
import models.{CinemaMovie, Movie, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.FakeDetailEnricher
import services.cinemas.common.{FilmDetail, FlicksFilmPages, FlicksMarket}
import services.identity.measures.Listing
import services.identity.vocabulary.Answer
import services.movies.SingleCountryNormalizer.titleNormalizer

/** A listing's page is read by its SOURCE's reader: a recorded Flicks film page on a listing of a venue that reads its own
 *  site today is read by the market's Flicks reader -- registered though NO venue is on Flicks -- never handed to the
 *  venue's own client. */
class VenueDetailsSpec extends AnyFlatSpec with Matchers {

  private val Venue      = UkRoster("GrosvenorCinemaGlasgow")
  private val FlicksPage = "https://www.flicks.us/movie/a-night-at-the-opera/"
  private val OwnPage    = "https://www.grosvenorpicturetheatre.co.uk/movie/rose"
  /** The recording: the Flicks page as captured, nothing else. */
  private val recorded   = Files.readString(Path.of("test/resources/fixtures/flicks/www.flicks.us/movie/a-night-at-the-opera.html"))

  private def listingAt(page: String) = Listing.of(Venue, CinemaMovie(Movie("A Night at the Opera"), Venue, posterUrl = None,
    filmUrl = Some(page), synopsis = None, cast = Seq.empty, director = Seq.empty, showtimes = Nil), titleNormalizer)

  private final class World {
    val ownSite = new FakeDetailEnricher(Venue, "indy", Some(FilmDetail()))
    // the market's reader over the recording; the venue's own client is the only enricher, no venue reads Flicks
    val flicks  = new FlicksFilmPages(FlicksMarket.UnitedStates,
      new ScriptedByUrlHttpFetch(url => if (url == FlicksPage) recorded else fail(s"asked $url")), LocalDate.of(2026, 10, 6))
    val details = new VenueDetails(Seq(flicks, ownSite), TmdbIdentityLookups.NoGaps)
  }

  "A venue's listing linking a recorded Flicks film page" should "read the page's facts though no venue of the market is on Flicks" in {
    val world = new World; import world.*
    details.hasDetail(listingAt(FlicksPage)) shouldBe true
    details.detail(listingAt(FlicksPage)) match {
      case Answer.Known(Some(facts)) => (facts.year, facts.directors, facts.runtime) shouldBe (Some(1935), Seq("Edmund Goulding", "Sam Wood"), Some(96))
      case other                     => fail(s"read $other")
    }
    ownSite.calls shouldBe 0
  }

  "Its listing linking its own site's page" should "be read by its own client" in {
    val world = new World; import world.*
    details.detail(listingAt(OwnPage)) match {
      case Answer.Known(Some(facts)) => facts.year shouldBe None
      case other                     => fail(s"read $other")
    }
    ownSite.calls shouldBe 1
  }
}
