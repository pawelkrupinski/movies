package clients.eventscalendar

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.EventsCalendarCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Malvern Theatres' cinema, moved off the retired flicks.co.uk onto the Malverns' Events Calendar
 * (`visitthemalverns.org/wp-json/tribe/events/v1/events?categories=cinema`), replayed from REAL captures (2026-12-06) cut to the events
 * below (page 1: the first screenings of You Can See Everything, I Play Rocky, Fjord, Persona, Behemoth, It's a Wonderful Life, the
 * French film centre's La Venue de l'Avenir and the CBeebies panto; page 2: the first six of the next fortnight). NEVER hits the network.
 */
class MalvernEventsCalendarSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://www.visitthemalverns.org"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("events-calendar") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new EventsCalendarCinemaClient(http, base, UkRoster("MalvernTheatres"), () => at, Some("cinema")).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the Malverns' calendar" should "be read as the cinema category only, a page at a time, never a request for a day" in {
    asked shouldBe Seq(
      s"$base/wp-json/tribe/events/v1/events?per_page=50&start_date=2026-12-06&page=1&categories=cinema",
      s"$base/wp-json/tribe/events/v1/events?per_page=50&start_date=2026-12-06&page=2&categories=cinema")
  }

  it should "give each film once with every screening, to the last day the calendar publishes" in {
    byTitle.keySet shouldBe Set("You Can See Everything", "I Play Rocky", "Fjord", "Persona", "Behemoth!", "It’s a Wonderful Life",
      "MFFC: La Venue de L’Avenir", "CBeebies Panto 2026: Treasure Island", "Hexed", "The Hunger Games: Sunrise on the Reaping",
      "Dune: Part Three", "Minotaur")
    byTitle("You Can See Everything").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 6, 14, 30), LocalDateTime.of(2026, 12, 9, 19, 15), LocalDateTime.of(2026, 12, 10, 16, 0))
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 1, 2)
  }

  it should "read the title's certificate, a TBC one as none, and the running time the description types" in {
    byTitle("You Can See Everything").ageRating.value shouldBe "15"
    byTitle("You Can See Everything").movie.runtimeMinutes shouldBe Some(174)
    byTitle("Fjord").movie.runtimeMinutes shouldBe Some(146)
    byTitle("Persona").movie.runtimeMinutes shouldBe Some(83)
    byTitle("It’s a Wonderful Life").ageRating.value shouldBe "U"
    byTitle("Dune: Part Three").ageRating shouldBe None
    byTitle("Dune: Part Three").movie.runtimeMinutes shouldBe Some(151)
  }

  it should "carry the synopsis without the cert, price and show-time lines, the still, the event page and the calendar's id" in {
    val film = byTitle("You Can See Everything")
    film.synopsis.value should startWith("From boundary-pushing directors Nathan Fielder and Lance Oppenheim")
    film.synopsis.value should not include "Cert"
    film.synopsis.value should not include "Prices"
    film.posterUrl.value shouldBe "https://www.visitthemalverns.org/wp-content/uploads/2021/07/iStock-1191001701-cinema-resized-1.jpg"
    film.filmUrl.value shouldBe "https://www.visitthemalverns.org/event/you-can-see-everything-15/2026-12-06/"
    film.externalIds shouldBe Map("eventscalendar" -> "10025272")
  }

  it should "read what the French film centre's listings add: director and production year" in {
    val film = byTitle("MFFC: La Venue de L’Avenir")
    film.director shouldBe Seq("Cedric Klapisch")
    film.movie.releaseYear shouldBe Some(2025)
    film.movie.runtimeMinutes shouldBe Some(124)
    film.ageRating.value shouldBe "15"
    film.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 15, 0))
  }

  it should "not offer cast, genres, trailer or a year for a release the listing does not date" in {
    byTitle("Fjord").cast shouldBe empty
    byTitle("Fjord").movie.genres shouldBe empty
    byTitle("Fjord").trailerUrl shouldBe None
    byTitle("Fjord").movie.releaseYear shouldBe None
  }
}
