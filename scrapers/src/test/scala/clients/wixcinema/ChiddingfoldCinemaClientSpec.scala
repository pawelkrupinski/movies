package clients.wixcinema

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.ChiddingfoldCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL pages of Chiddingfold Village Hall Cinema (https://www.chiddingfoldcinema.com, 2026-12-06): the home page's
 * "What's On" cards, and the two films' Wix event pages cut to their `wix-warmup-data` event (without registration and calendar
 * settings). NEVER hits the network.
 */
class ChiddingfoldCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.chiddingfoldcinema.com"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("wixcinema") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new ChiddingfoldCinemaClient(http, origin, UkRoster("ChiddingfoldVillageHallCinema"), () => Instant.parse("2026-12-06T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Chiddingfold Village Hall Cinema" should "read the home page once and each film's event page once" in {
    asked.asScala.toSeq shouldBe Seq(origin, s"$origin/events/pressure", s"$origin/events/truth-treason")
    films.map(_.movie.title) shouldBe Seq("Pressure", "Truth & Treason")
  }

  it should "take each screening's start from its event page, in the venue's time, not from the day and time typed on the card" in {
    film("Pressure").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 11, 20, 0))
    film("Truth & Treason").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 8, 20, 0))
    film("Pressure").showtimes.map(_.bookingUrl) shouldBe Seq(Some(s"$origin/events/pressure"))
    film("Pressure").filmUrl shouldBe Some(s"$origin/events/pressure")
  }

  it should "read the genres, certificate and running time off the card" in {
    val pressure = film("Pressure")
    pressure.movie.genres shouldBe Seq("Biographical", "Drama", "Historical", "Thriller")
    pressure.ageRating shouldBe Some("12")
    pressure.movie.runtimeMinutes shouldBe Some(100)
    film("Truth & Treason").movie.runtimeMinutes shouldBe Some(120)
    film("Truth & Treason").ageRating shouldBe Some("15")
  }

  it should "keep the card's whole synopsis, the cast it ends with, and the event's poster" in {
    val pressure = film("Pressure")
    pressure.synopsis.value should startWith ("The true story of the 72 hours leading up to D-Day.")
    pressure.cast shouldBe Seq("Andrew Scott", "Brendan Fraser", "Kerry Condon", "Damian Lewis")
    film("Truth & Treason").cast shouldBe Seq("Ewan Horrocks", "Rupert Evans", "Ferdinand McKay")
    pressure.posterUrl.value should startWith ("https://static.wixstatic.com/media/")
  }

  it should "leave out a film whose screening is already past" in {
    val later = new ChiddingfoldCinemaClient(http, origin, UkRoster("ChiddingfoldVillageHallCinema"), () => Instant.parse("2026-12-12T10:00:00Z")).fetch()
    later.map(_.movie.title) shouldBe Seq("Truth & Treason")
  }

  it should "fail the scrape on a page that holds no film cards" in {
    val shell = new FakeHttpFetch("wixcinema") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new ChiddingfoldCinemaClient(shell, origin, UkRoster("ChiddingfoldVillageHallCinema"), () => Instant.parse("2026-12-06T10:00:00Z")).fetch()
  }
}
