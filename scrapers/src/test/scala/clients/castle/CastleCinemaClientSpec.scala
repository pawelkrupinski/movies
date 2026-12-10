package clients.castle

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.CastleCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured calendar pages of Castle Sidcup and Castle Hackney (2026-12-04; each trimmed to five of its
 * programme tiles, scripts and styles dropped) and one programme page. NEVER hits the network.
 */
class CastleCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val sidcupOrigin  = "https://castlesidcup.com"
  private val hackneyOrigin = "https://thecastlecinema.com"
  private val now           = () => Instant.parse("2026-12-04T10:00:00Z")
  private val asked         = new ConcurrentLinkedQueue[String]
  // The fixture tree names `/calendar/` and a programme's page without the trailing slash.
  private val http          = new FakeHttpFetch("castle") { override def get(url: String): String = { asked.add(url); super.get(url.stripSuffix("/")) } }
  private val sidcupClient  = new CastleCinemaClient(http, sidcupOrigin, UkRoster("SidcupStoryteller"), now)
  private val sidcup        = sidcupClient.fetch()
  private val hackney       = new CastleCinemaClient(http, hackneyOrigin, UkRoster("CastleCinemaHackney"), now).fetch()

  private def film(films: Seq[CinemaMovie], title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Castle Cinema" should "read a venue's whole programme off its one calendar page, never a day or a film" in {
    asked.asScala.toSeq shouldBe Seq(s"$sidcupOrigin/calendar/", s"$hackneyOrigin/calendar/")
    sidcup.map(_.movie.title) should contain theSameElementsAs Seq("Dune (2021)", "Behemoth!", "Focker-In-Law", "Dune: Part Two", "NT Live: Hay Fever")
  }

  it should "list every performance with its booking page and screen, to the end of the calendar" in {
    val focker = film(sidcup, "Focker-In-Law")
    focker.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 9, 11, 0), LocalDateTime.of(2026, 12, 9, 14, 0), LocalDateTime.of(2026, 12, 9, 20, 0))
    focker.showtimes.flatMap(_.bookingUrl) shouldBe Seq(s"$sidcupOrigin/interstitial/parent-baby/4589/show", s"$sidcupOrigin/bookings/4594/", s"$sidcupOrigin/bookings/4600/")
    focker.showtimes.flatMap(_.room) shouldBe Seq("S3", "S2", "S3")
    sidcup.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 1, 14)
  }

  it should "name the access screening a performance is" in {
    film(sidcup, "Focker-In-Law").showtimes.map(_.format) shouldBe Seq(List("Parent Baby"), Nil, Nil)
    film(sidcup, "Behemoth!").showtimes.map(_.format) shouldBe Seq(List("Hard Of Hearing"), Nil)
    film(sidcup, "Dune: Part Two").showtimes.map(_.format) shouldBe Seq(List("Audio Described"))
    film(hackney, "You Can See Everything").showtimes.map(_.format).head shouldBe List("Amplified Audio", "Audio Described")
  }

  it should "carry the tile's certificate, poster, film page and synopsis" in {
    val dune = film(sidcup, "Dune (2021)")
    dune.ageRating shouldBe Some("12A")
    dune.posterUrl shouldBe Some("https://thecastlecinema.com/_media/dune-1-poster.jpg")
    dune.filmUrl shouldBe Some(s"$sidcupOrigin/programme/58151/dune-2021/")
    dune.synopsis.value should startWith ("Watch the whole Dune trilogy at Castle Sidcup this December!")
    film(sidcup, "NT Live: Hay Fever").ageRating shouldBe Some("15")
  }

  it should "leave out a performance already off sale, and a film with none left" in {
    hackney.map(_.movie.title) should contain theSameElementsAs Seq("You Can See Everything", "Silver Screenings: The Bishop's Wife (1947)", "NT Live: Hay Fever")
    hackney.flatMap(_.showtimes).map(_.dateTime) should not contain LocalDateTime.of(2026, 12, 4, 18, 15)
    hackney.flatMap(_.showtimes).flatMap(_.bookingUrl).foreach(_ should startWith (s"$hackneyOrigin/bookings/"))
  }

  it should "read a programme page once for the running time, year, people, whole synopsis and trailer" in {
    val detail = sidcupClient.fetchFilmDetail(s"$sidcupOrigin/programme/58151/dune-2021/").value
    detail.runtimeMinutes shouldBe Some(155)
    detail.releaseYear shouldBe Some(2021)
    detail.director shouldBe Seq("Denis Villeneuve")
    detail.cast shouldBe Seq("Zendaya", "Rebecca Ferguson", "Timothée Chalamet")
    detail.synopsis.value should include ("Paul Atreides")
    detail.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=n9xhJrPXop4")
  }

  it should "ask nothing of a page off the venue's own site" in {
    sidcupClient.fetchFilmDetail("https://elsewhere.example/programme/1/x/").value.runtimeMinutes shouldBe None
    asked.asScala.exists(_.contains("elsewhere")) shouldBe false
  }

  it should "fail the scrape on a calendar without programme tiles" in {
    val shell = new FakeHttpFetch("castle") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    an[IllegalArgumentException] should be thrownBy new CastleCinemaClient(shell, sidcupOrigin, UkRoster("SidcupStoryteller"), now).fetch()
  }
}
