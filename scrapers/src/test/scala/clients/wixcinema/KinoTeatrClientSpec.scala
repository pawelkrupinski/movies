package clients.wixcinema

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.KinoTeatrClient

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL day-to-day page of Kino-Teatr, St Leonards-on-Sea (https://www.kino-teatr.co.uk, 2026-12-06): its Wix repeater of
 * 28 event cards, class and style attributes dropped. NEVER hits the network.
 */
class KinoTeatrClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.kino-teatr.co.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("wixcinema") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new KinoTeatrClient(http, origin, UkRoster("KinoTeatr"), () => Instant.parse("2026-12-06T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Kino-Teatr" should "read the whole programme off one request" in {
    asked.asScala.toSeq shouldBe Seq(origin)
  }

  it should "keep the cards with a film's facts line and leave out the concerts, talks and breakfasts" in {
    films.map(_.movie.title) shouldBe Seq("Ebenezer", "Fatherland", "Hunger Games: Sunrise of the Reaping", "It's a Wonderful Life", "Magellan", "Run Again")
  }

  it should "place every printed day, each with all the times after it, in the year its weekday falls in" in {
    film("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 9, 19, 30), LocalDateTime.of(2026, 12, 10, 19, 30),
      LocalDateTime.of(2026, 12, 12, 12, 0), LocalDateTime.of(2026, 12, 12, 15, 0), LocalDateTime.of(2026, 12, 12, 19, 30))
    film("Hunger Games: Sunrise of the Reaping").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 17, 15, 0), LocalDateTime.of(2026, 12, 17, 19, 0), LocalDateTime.of(2026, 12, 19, 15, 0), LocalDateTime.of(2026, 12, 19, 19, 0))
    film("Magellan").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 14, 0), LocalDateTime.of(2026, 12, 16, 14, 0))
  }

  it should "read the facts line: countries, year, certificate, running time and genres" in {
    val fatherland = film("Fatherland")
    fatherland.movie.countries shouldBe Seq("Poland", "Germany", "Italy", "France")
    fatherland.movie.releaseYear shouldBe Some(2026)
    fatherland.ageRating shouldBe Some("12A")
    fatherland.movie.runtimeMinutes shouldBe Some(82)
    fatherland.movie.genres shouldBe Seq("drama")
    film("Ebenezer").movie.genres shouldBe Seq("fantasy", "adventure")
    film("It's a Wonderful Life").movie.releaseYear shouldBe Some(1946)
    film("Magellan").movie.genres shouldBe empty
  }

  it should "drop the evening's note after a genre: a documentary with a director's Q&A is a documentary" in {
    film("Run Again").movie.genres shouldBe Seq("documentary")
    film("Run Again").ageRating shouldBe Some("U")
  }

  it should "keep the synopsis whole across its paragraphs, the poster, and the TicketSource page as booking link and film page" in {
    val ebenezer = film("Ebenezer")
    ebenezer.synopsis.value should startWith ("A thrilling adaptation of an 1843 gothic dark fantasy")
    ebenezer.synopsis.value should not include "Tickets"
    film("Hunger Games: Sunrise of the Reaping").synopsis.value should include ("Joseph Zada takes over from Woody Harrelson")
    film("Hunger Games: Sunrise of the Reaping").synopsis.value should include ("\n\n")
    ebenezer.posterUrl.value should startWith ("https://static.wixstatic.com/media/")
    ebenezer.showtimes.map(_.bookingUrl).distinct shouldBe Seq(Some("https://www.ticketsource.com/kinoteatr/e-zxyzvqj"))
    ebenezer.filmUrl shouldBe Some("https://www.ticketsource.com/kinoteatr/e-zxyzvqj")
  }

  it should "drop the showings already past on the day of the scrape, and a film left with none" in {
    val later = new KinoTeatrClient(http, origin, UkRoster("KinoTeatr"), () => Instant.parse("2026-12-14T10:00:00Z")).fetch()
    later.map(_.movie.title) shouldBe Seq("Fatherland", "Hunger Games: Sunrise of the Reaping", "It's a Wonderful Life", "Magellan", "Run Again")
    later.find(_.movie.title == "Magellan").value.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 16, 14, 0))
  }

  it should "fail the scrape on a page that holds no event cards" in {
    val shell = new FakeHttpFetch("wixcinema") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new KinoTeatrClient(shell, origin, UkRoster("KinoTeatr"), () => Instant.parse("2026-12-06T10:00:00Z")).fetch()
  }
}
