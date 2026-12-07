package clients.eventscalendar

import java.time.{Instant, LocalDateTime}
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
 * The Leatherhead Theatre's cinema, moved off the retired flicks.co.uk onto its own Events Calendar
 * (`theleatherheadtheatre.com/wp-json/tribe/events/v1/events?categories=cinema`), replayed from a REAL capture (2026-12-06, the whole
 * cinema category: seven films). The calendar files a film as ONE all-day event whose description lists each screening ("Sunday 10th
 * January 2027, 6:00pm" and its BOOK NOW link) and types the running time and rating in bold. NEVER hits the network.
 */
class LeatherheadEventsCalendarSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://theleatherheadtheatre.com"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("events-calendar") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new EventsCalendarCinemaClient(http, base, UkRoster("LeatherheadTheatreCinemaLeatherhead"), () => at, Some("cinema")).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the Leatherhead calendar" should "be read as the cinema category only, one request for its one page" in {
    asked shouldBe Seq(s"$base/wp-json/tribe/events/v1/events?per_page=50&start_date=2026-12-06&page=1&categories=cinema")
  }

  it should "give each film once with every screening its description lists, never the event's all-day start" in {
    byTitle.keySet shouldBe Set("Ebenezer", "Behemoth!", "Dune Part 3", "The Angry Bird Movie 3", "Jumanji: Open World", "Avengers: Doomday", "Ink")
    byTitle("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2027, 1, 2, 18, 0), LocalDateTime.of(2027, 1, 3, 15, 0), LocalDateTime.of(2027, 1, 4, 18, 0))
    byTitle("Dune Part 3").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2027, 1, 10, 18, 0), LocalDateTime.of(2027, 1, 11, 19, 30), LocalDateTime.of(2027, 1, 12, 13, 15),
      LocalDateTime.of(2027, 1, 12, 16, 30), LocalDateTime.of(2027, 1, 13, 16, 30))
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe java.time.LocalDate.of(2027, 1, 23)
  }

  it should "book each screening on its own ticket page" in {
    byTitle("Ink").showtimes.map(_.bookingUrl.value) shouldBe Seq(
      "https://www.leatherhead-tickets.co.uk/select_seats.aspx?perfid=10931",
      "https://www.leatherhead-tickets.co.uk/select_seats.aspx?perfid=10932",
      "https://www.leatherhead-tickets.co.uk/select_seats.aspx?perfid=10933")
  }

  it should "read the rating and the running time the description types in bold" in {
    byTitle("Ebenezer").ageRating.value shouldBe "12A"
    byTitle("Ebenezer").movie.runtimeMinutes shouldBe Some(116)
    byTitle("Behemoth!").movie.runtimeMinutes shouldBe Some(127)
    byTitle("The Angry Bird Movie 3").ageRating.value shouldBe "PG"
    byTitle("The Angry Bird Movie 3").movie.runtimeMinutes shouldBe Some(98)
    byTitle("Avengers: Doomday").movie.runtimeMinutes shouldBe Some(151)
  }

  it should "carry the synopsis without the rating, price and date lines, the poster, the event page and the calendar's id" in {
    val dune = byTitle("Dune Part 3")
    dune.synopsis.value should startWith("Emperor Paul Atreides faces the fallout")
    dune.synopsis.value should not include "Running Time"
    dune.synopsis.value should not include "restoration fund"
    dune.posterUrl.value should startWith("https://i0.wp.com/theleatherheadtheatre.com/wp-content/uploads/2026/12/GB_DUNE3")
    dune.filmUrl.value shouldBe "https://theleatherheadtheatre.com/whatson/dune-part-3/"
    dune.externalIds shouldBe Map("eventscalendar" -> "21926")
  }

  it should "not offer a director, cast, genres, trailer or a year the listing dates" in {
    val film = byTitle("Ink")
    film.director shouldBe empty
    film.cast shouldBe empty
    film.movie.genres shouldBe empty
    film.trailerUrl shouldBe None
    film.movie.releaseYear shouldBe None
  }
}
