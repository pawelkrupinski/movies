package clients.avenue

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.AvenueBelfastClient

import scala.jdk.CollectionConverters.*

/**
 * The Avenue, Belfast, moved off the retired flicks.co.uk onto its own cinema page, replayed from a REAL capture (2026-12-07) with its
 * scripts, styles and comments removed, and Focker-In-Law's own page for the director and genres. NEVER hits the network.
 */
class AvenueBelfastSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://www.theavenuecinema.com"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("avenue-belfast") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new AvenueBelfastClient(http, base, UkRoster("TheAvenueCinemaBelfast"), () => Instant.parse(now))
  private val scraper = client("2026-12-07T10:00:00Z")
  private val films: Seq[CinemaMovie] = scraper.fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Avenue's cinema page" should "be one request, however many films and days" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/cinemas/belfast")
  }

  it should "give every film once with every day it shows" in {
    films.map(_.movie.title).distinct should have size films.size
    films.size should be > 10
    films.map(_.movie.title) should contain ("Focker-In-Law")
    films.flatMap(_.showtimes).map(_.dateTime).min.toLocalDate shouldBe LocalDate.of(2026, 12, 7)
  }

  it should "read each showing's time and booking link" in {
    val focker = film("Focker-In-Law")
    focker.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 7, 20, 15)
    focker.showtimes.head.bookingUrl.value shouldBe s"$base/booking/belfast/seats/41623"
    focker.showtimes.map(_.dateTime.toLocalDate).distinct.size should be > 5
  }

  it should "keep an event type beside the picture as a format, and plain 2D as none" in {
    val focker = film("Focker-In-Law")
    focker.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 9, 11, 45)).value.format shouldBe List("Seniors Club")
    focker.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 9, 13, 0)).value.format shouldBe Nil
  }

  it should "read the certificate, running time, synopsis, poster, trailer and film page" in {
    val focker = film("Focker-In-Law")
    focker.ageRating shouldBe Some("12A")
    focker.movie.runtimeMinutes shouldBe Some(105)
    focker.synopsis.value should startWith ("This November, comedy icon Ben Stiller")
    focker.posterUrl.value shouldBe s"$base/filmimages/small/112607.jpg?v=1568758265"
    focker.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=vyISuWUWcFs"
    focker.filmUrl.value shouldBe s"$base/whatson/movie/showtimes/focker-in-law"
  }

  it should "carry no production year: the page prints none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  "The Avenue's film page" should "add the director and genres, read once a film by the detail enrichment" in {
    val detail = scraper.fetchFilmDetail(film("Focker-In-Law").filmUrl.value).value
    detail.director shouldBe Seq("John Hamburg")
    detail.genres shouldBe Seq("Comedy", "Romance")
    scraper.fetchFilmDetail("https://www.flicks.co.uk/movie/focker-in-law/").value.director shouldBe Nil
  }

  "The Avenue's scrape" should "leave out days before the day it is asked on" in {
    val later = client("2026-12-14T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 14)
  }

  it should "fail the scrape on a page with no film listings" in {
    val shell = new FakeHttpFetch("avenue-belfast") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new AvenueBelfastClient(shell, base, UkRoster("TheAvenueCinemaBelfast"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
  }
}
