package clients.showcase

import java.time.{LocalDate, LocalDateTime}

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.{BoxOfficeTheaterId, GatsbyBoxOfficeClient, ListingFeed}

/**
 * The Waterfront Cinema, Greenock, moved off the retired flicks.co.uk onto its own host of Webedia's box office (theater `X077J`),
 * replayed from REAL captures (2026-12-06): the chain-wide catalogue, the venue's schedule cut to Ebenezer, Behemoth!, Die Hard,
 * Royal Ballet and Opera: Tosca and Dune: Part Three, and those films' details. NEVER hits the network.
 */
class WaterfrontGreenockSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.waterfrontcinema.co.uk"
  private val client = GatsbyBoxOfficeClient.independent(new FakeHttpFetch("waterfront-greenock"), origin, BoxOfficeTheaterId("X077J"),
    UkRoster("WaterfrontGreenock"), LocalDate.of(2026, 12, 6))
  private val films = client.fetch()

  private def film(title: String) = films.find(_.movie.title == title).value

  "the Waterfront's box office" should "be its own source, not a chain's feed that Filmweb's fallback must leave alone" in {
    client.listingFeed shouldBe ListingFeed.OwnSource
  }

  it should "give each scheduled film once with every screening, to the last day it sells" in {
    films.map(_.movie.title) should contain theSameElementsAs Seq("Ebenezer", "Behemoth!", "Die Hard", "Royal Ballet and Opera: Tosca", "Dune: Part Three")
    film("Behemoth!").showtimes should have size 21
    film("Die Hard").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 19, 19, 45), LocalDateTime.of(2026, 12, 22, 19, 45))
    film("Royal Ballet and Opera: Tosca").showtimes.map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 5, 9)
    val first = film("Ebenezer").showtimes.head
    first.dateTime shouldBe LocalDateTime.of(2026, 12, 6, 17, 20)
    first.room shouldBe Some("Screen 3")
    first.bookingUrl.value should startWith ("https://waterfrontcinema.savoysystems.co.uk/WaterfrontCinema.dll/")
  }

  it should "carry the facts the platform states: runtime, certificate, genres, credits, poster, synopsis, film page and id" in {
    val ebenezer = film("Ebenezer")
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.ageRating.value shouldBe "12A"
    ebenezer.movie.genres should contain allOf ("Fantasy", "Drama", "Adventure")
    ebenezer.director shouldBe Seq("Ti West")
    ebenezer.cast should contain allOf ("Johnny Depp", "Rupert Grint", "Daisy Ridley")
    ebenezer.posterUrl.value shouldBe "https://all.web.img.acsta.net/img/7f/ba/7fba6e25b66d7e2332b6674f68dbf2fb.jpg"
    ebenezer.synopsis.value should startWith ("This November, Johnny Depp is Ebenezer Scrooge.")
    ebenezer.filmUrl.value shouldBe s"$origin/movies/1000034007-ebenezer"
    ebenezer.externalIds shouldBe Map("boxoffice" -> "1000034007")
    film("Die Hard").movie.runtimeMinutes shouldBe Some(132)
    film("Dune: Part Three").ageRating shouldBe None
  }

  it should "not offer a trailer or a release year, which its catalogue leaves null" in {
    films.foreach { f =>
      f.trailerUrl shouldBe None
      f.movie.releaseYear shouldBe None
    }
  }
}
