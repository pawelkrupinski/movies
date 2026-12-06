package services.lookupfill

import models.{CinemaMovie, Movie, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.FakeDetailEnricher
import services.cinemas.common.FilmDetail
import services.identity.measures.Listing
import services.identity.vocabulary.Answer
import services.movies.SingleCountryNormalizer.titleNormalizer

/** A listing's page is read by its SOURCE's reader: a Flicks film page kept on (or recorded for) a listing of a venue
 *  that has since moved to its own site is still read as Flicks', never handed to the venue's new client. */
class VenueDetailsSpec extends AnyFlatSpec with Matchers {

  private val Grosvenor  = UkRoster("GrosvenorCinemaGlasgow")
  private val FlicksPage = "https://www.flicks.co.uk/movie/rose-2023/"
  private val OwnPage    = "https://www.grosvenorpicturetheatre.co.uk/movie/rose"

  private def listingAt(page: String) = Listing.of(Grosvenor, CinemaMovie(Movie("Rose (2023)"), Grosvenor, posterUrl = None,
    filmUrl = Some(page), synopsis = None, cast = Seq.empty, director = Seq.empty, showtimes = Nil), titleNormalizer)

  private final class World {
    val ownSite = new FakeDetailEnricher(Grosvenor, "indy", Some(FilmDetail()))
    val flicks  = new FakeDetailEnricher(UkRoster("CottageRoadCinemaLeeds"), "flicks|UK",
      Some(FilmDetail(director = Seq("Niels Arden Oplev"), releaseYear = Some(2023))), sharedPages = true, sharedPrefix = "https://www.flicks.co.uk/movie/")
    val details = new VenueDetails(Seq(ownSite, flicks), TmdbIdentityLookups.NoGaps)
  }

  "A venue's listing linking a Flicks film page" should "be read by the Flicks reader, whatever the venue reads today" in {
    val world = new World; import world.*
    details.hasDetail(listingAt(FlicksPage)) shouldBe true
    details.detail(listingAt(FlicksPage)) match {
      case Answer.Known(Some(facts)) => (facts.year, facts.directors) shouldBe (Some(2023), Seq("Niels Arden Oplev"))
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
    (ownSite.calls, flicks.calls) shouldBe (1, 0)
  }
}
