package clients.fraser

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.FraserCentreClient

import scala.jdk.CollectionConverters.*

/**
 * The Fraser Centre, Tranent, moved off the retired flicks.co.uk onto its own "Films & Live Events" page, replayed from a REAL capture
 * (2026-12-06) with its scripts, styles, headers and comments removed. NEVER hits the network.
 */
class FraserCentreSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base = "https://www.thefrasercentre.com"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("fraser-centre") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new FraserCentreClient(http, base, UkRoster("TheFraserCentreTranent"), () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-01T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Fraser Centre's page" should "be one request, however many films and days" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/films-live-events/")
  }

  it should "give every film once with every day it shows, to the last in January" in {
    films should have size 16
    films.flatMap(_.showtimes) should have size 24
    films.flatMap(_.showtimes).map(_.dateTime).min shouldBe LocalDateTime.of(2026, 12, 5, 14, 0)
    films.flatMap(_.showtimes).map(_.dateTime).max shouldBe LocalDateTime.of(2027, 1, 29, 19, 0)
    film("Merry Christmas Aubrey Flint").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 10, 10, 30), LocalDateTime.of(2026, 12, 11, 19, 0))
  }

  it should "place a day printed without a year in the year its weekday falls in" in {
    film("Wicker").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 28, 10, 30))
  }

  it should "read a time with or without minutes, morning or evening" in {
    film("I Play Rocky").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 14, 10, 30), LocalDateTime.of(2027, 1, 16, 19, 0))
    film("Stick Man").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 22, 9, 30))
    film("Focker-in-Law").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 29, 10, 30), LocalDateTime.of(2026, 12, 30, 13, 0))
  }

  it should "keep films and film-like broadcasts only: a running time marks one, live events have none" in {
    films.map(_.movie.title) should contain allOf ("Andre Rieu - Let It Snow!", "NT Live: Hay Fever", "Onwards & Sideways", "Stick Man")
    films.map(_.movie.title) should not contain "Clark Community Choir"
    films.map(_.movie.title) should not contain "Boogie and Brew with Glenkinchie"
    films.map(_.movie.title) should not contain "Snoozlewhoosh"
  }

  it should "take the certificate out of the title" in {
    film("Wicker").ageRating shouldBe Some("15")
    film("Merry Christmas Aubrey Flint").ageRating shouldBe Some("PG")
    film("A Talent for Murder").ageRating shouldBe Some("12A")
    film("Andre Rieu - Let It Snow!").ageRating shouldBe None
  }

  it should "read the running time in hours and minutes" in {
    film("Wicker").movie.runtimeMinutes shouldBe Some(105)
    film("Andre Rieu - Let It Snow!").movie.runtimeMinutes shouldBe Some(175)
    film("NT Live: Hay Fever").movie.runtimeMinutes shouldBe Some(160)
    film("Stick Man").movie.runtimeMinutes shouldBe Some(30)
  }

  it should "give the synopsis, poster and trailer, and the accessible screenings' format" in {
    val wicker = film("Wicker")
    wicker.synopsis.value should startWith ("An ostracized fisherwoman")
    wicker.synopsis.value should not include "Smart Glasses"
    wicker.posterUrl.value shouldBe s"$base/wp-content/uploads/2026/10/Wicker-239x300.jpg"
    wicker.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=HP0BWBWn14I"
    wicker.showtimes.flatMap(_.format) shouldBe List("WatchWord Smart Glasses")
    film("Merry Christmas Aubrey Flint").showtimes.flatMap(_.format) shouldBe Nil
    film("Andre Rieu - Let It Snow!").synopsis.value should include ("120-voice male choir")
  }

  it should "keep the venue's TicketSource page as the booking link, never fetching it" in {
    films.flatMap(_.showtimes).flatMap(_.bookingUrl).distinct shouldBe Seq("http://www.ticketsource.com/the-fraser-centre-community-trust")
    asked.asScala.toSeq.filter(_.contains("ticketsource")) shouldBe Nil
  }

  it should "carry no production year: the page prints none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out days before the day it is asked on" in {
    val later = client("2026-12-14T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 17)
    later.map(_.movie.title) should not contain "Andre Rieu - Let It Snow!"
  }

  it should "fail the scrape on a page with no programme rows" in {
    val shell = new FakeHttpFetch("fraser-centre") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new FraserCentreClient(shell, base, UkRoster("TheFraserCentreTranent"), () => Instant.parse("2026-12-01T10:00:00Z")).fetch()
  }
}
