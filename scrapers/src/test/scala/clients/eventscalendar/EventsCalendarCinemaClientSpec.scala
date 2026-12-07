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
 * Replays REAL captures (2026-12-05) of Totnes Cinema's Events Calendar REST list,
 * `totnescinema.co.uk/03/wp-json/tribe/events/v1/events?per_page=50&start_date=2026-12-05&page=1|2`, cut to the events below
 * (page 1: One in a Million, Wild Horse Nine, a jazz Sunday, the Comedie Francaise, a baby screening, the Thunderbirds; page 2 whole).
 * NEVER hits the network.
 */
class EventsCalendarCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-05T09:00:00Z")
  private val base = "https://totnescinema.co.uk/03"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("events-calendar") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new EventsCalendarCinemaClient(http, base, UkRoster("TotnesCinema"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "EventsCalendarCinemaClient.fetch" should "read the calendar a page at a time from the first, never a request for a day" in {
    asked shouldBe Seq(
      s"$base/wp-json/tribe/events/v1/events?per_page=50&start_date=2026-12-05&page=1",
      s"$base/wp-json/tribe/events/v1/events?per_page=50&start_date=2026-12-05&page=2")
  }

  it should "give each film once with every screening, to the last day the calendar publishes" in {
    films.map(_.cinema).toSet shouldBe Set(UkRoster("TotnesCinema"))
    byTitle("WILD HORSE NINE").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 5, 16, 0), LocalDateTime.of(2026, 12, 6, 15, 0),
      LocalDateTime.of(2026, 12, 27, 20, 0), LocalDateTime.of(2026, 12, 31, 20, 0))
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 2, 24)
  }

  it should "leave out what is no film: a jazz night carries no certificate" in {
    films.map(_.movie.title).filter(_.contains("JAZZ")) shouldBe empty
  }

  it should "read the title's certificate and running time, and a subtitled showing" in {
    val horse = byTitle("WILD HORSE NINE")
    horse.ageRating shouldBe Some("15")
    horse.movie.runtimeMinutes shouldBe Some(117)
    horse.showtimes.map(_.format) shouldBe Seq(List("SUB"), Nil, Nil, Nil)
    byTitle("LAWRENCE OF ARABIA").movie.runtimeMinutes shouldBe Some(210)
    byTitle("THUNDERBIRDS DOUBLE BILL").ageRating shouldBe Some("U")
    // "60M": minutes alone, and a director's Q&A after it
    byTitle("OXIDE GHOSTS: THE BRASS EYE TAPES").movie.runtimeMinutes shouldBe Some(60)
  }

  it should "carry the facts the description types: director, cast, genres, the film's own words, the trailer and the still" in {
    val horse = byTitle("WILD HORSE NINE")
    horse.director shouldBe Seq("Martin McDonagh")
    horse.cast shouldBe Seq("Sam Rockwell", "Steve Buscemi", "John Malkovich")
    horse.movie.genres shouldBe Seq("Comedy", "Drama")
    horse.synopsis.value should startWith ("Director Martin McDonagh continues to mine")
    horse.synopsis.value should not include "Bar opens"
    horse.synopsis.value should not include "WATCH THE TRAILER"
    horse.trailerUrl.value should startWith ("https://www.youtube.com/")
    horse.posterUrl.value should startWith ("https://totnescinema.co.uk/03/wp-content/uploads/")
    horse.showtimes.head.bookingUrl.value should startWith (s"$base/event/")
    horse.filmUrl.value should startWith (s"$base/event/")
    horse.externalIds.keySet shouldBe Set("eventscalendar")
  }

  it should "not offer a year, a country or an original title" in {
    byTitle("WILD HORSE NINE").movie.releaseYear shouldBe None
    byTitle("WILD HORSE NINE").movie.countries shouldBe empty
    byTitle("WILD HORSE NINE").movie.originalTitle shouldBe None
  }
}
