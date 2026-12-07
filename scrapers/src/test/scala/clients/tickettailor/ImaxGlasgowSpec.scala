package clients.tickettailor

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.TicketTailorClient

import scala.jdk.CollectionConverters.*

/**
 * The IMAX Theatre at Glasgow Science Centre, moved off the retired flicks.co.uk onto its own Ticket Tailor page
 * (`tickettailor.com/events/gscimax`), replayed from REAL captures (2026-12-06): the organiser's list, each of its eight events' page
 * and `/select-date` page, with their scripts, styles and comments removed. NEVER hits the network.
 */
class ImaxGlasgowSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T10:00:00Z")
  private val base = "https://www.tickettailor.com/events/gscimax"

  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("ticket-tailor") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: Instant = at) = new TicketTailorClient(http, base, UkRoster("IMAXAtGlasgowScienceCentre"), () => now)
  private val films: Seq[CinemaMovie] = client().fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The IMAX's Ticket Tailor page" should "be the list once, then each event's days and page once, never a request for a day" in {
    val requests = asked.asScala.toSeq
    requests.head shouldBe base
    requests.tail.distinct should have size 15
    requests.tail.count(_.endsWith("/select-date")) shouldBe 8
    requests.tail.filterNot(_.endsWith("/select-date")) should have size 7
  }

  it should "give each film once with every day and time its events sell" in {
    films.map(_.movie.title) should contain theSameElementsAs Seq("The Odyssey", "The Polar Express", "Dune: Part Three", "Dune: Part Two",
      "Dune: Part One & Dune: Part Two Double Feature", "GODZILLA MINUS ZERO / MINUS COLOR", "The Further Mis-adventures of Cliff Booth")
    val shows = films.flatMap(_.showtimes)
    shows should have size 60
    shows.map(_.dateTime).min shouldBe LocalDateTime.of(2026, 12, 6, 13, 0)
    shows.map(_.dateTime).max.toLocalDate.isAfter(LocalDate.of(2026, 12, 31)) shouldBe true
    film("The Polar Express").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 6, 13, 0), LocalDateTime.of(2026, 12, 6, 15, 45), LocalDateTime.of(2026, 12, 12, 13, 0), LocalDateTime.of(2026, 12, 12, 15, 45),
      LocalDateTime.of(2026, 12, 13, 13, 0), LocalDateTime.of(2026, 12, 13, 15, 45))
  }

  it should "link each time to its Ticket Tailor booking page" in {
    film("The Odyssey").showtimes.map(_.bookingUrl.value) shouldBe Seq("https://www.tickettailor.com/checkout/view-event/id/9476134/chk/a65c9db61e8d8b9f2fe5d31ac98f5507/")
    films.flatMap(_.showtimes).flatMap(_.bookingUrl).forall(_.startsWith("https://www.tickettailor.com/checkout/view-event/id/")) shouldBe true
  }

  it should "take the format and certificate out of the event's title" in {
    film("The Odyssey").ageRating shouldBe Some("15")
    film("The Odyssey").showtimes.flatMap(_.format).distinct shouldBe List("IMAX 2D")
    film("The Polar Express").ageRating shouldBe Some("U")
    film("The Polar Express").showtimes.flatMap(_.format).distinct shouldBe List("IMAX 3D")
    film("Dune: Part Two").showtimes.flatMap(_.format).distinct shouldBe List("IMAX 2D", "Reissue")
  }

  it should "merge a film that sells as two events: the preview and its run" in {
    val dune = film("Dune: Part Three")
    dune.ageRating shouldBe Some("12A")
    dune.showtimes.filter(_.format == List("IMAX Preview Screening")).map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 15, 19, 0), LocalDateTime.of(2026, 12, 15, 22, 45))
    dune.showtimes.count(_.format == List("IMAX 2D")) should be > 20
    dune.filmUrl.value shouldBe s"$base/2409291"
  }

  it should "keep the event page's description without the house notes on prices and age limits" in {
    val cliff = film("The Further Mis-adventures of Cliff Booth")
    cliff.synopsis.value should startWith ("Murder, blackmail, theft, extortion")
    cliff.synopsis.value should endWith ("end happily ever after on November 25 in IMAX at Glasgow Science Centre.")
    film("The Odyssey").synopsis.value should startWith ("Defy the gods in IMAX.")
    film("The Odyssey").synopsis.value should not include "£"
    film("Dune: Part Three").synopsis.value should not include "Tickets are"
  }

  it should "keep the event's picture" in {
    film("The Polar Express").posterUrl.value should startWith ("https://uploads.tickettailorassets.com/")
  }

  it should "carry no production year, because Ticket Tailor prints none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out days before the day it is asked on" in {
    val later = client(Instant.parse("2026-12-14T10:00:00Z")).fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 14)
    later.map(_.movie.title) should not contain "The Odyssey"
  }

  it should "fail the scrape on a page that lists no events" in {
    val shell = new FakeHttpFetch("ticket-tailor") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new TicketTailorClient(shell, base, UkRoster("IMAXAtGlasgowScienceCentre"), () => at).fetch()
  }

  it should "name Ticket Tailor as the host it reads" in {
    client().scrapeHosts shouldBe Set("www.tickettailor.com")
    client().sourceUrl.value shouldBe s"$base/"
  }
}
