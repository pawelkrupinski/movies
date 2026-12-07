package clients.markethall

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.MarketHallBrynmawrClient

import scala.jdk.CollectionConverters.*

/**
 * The Market Hall Cinema, Brynmawr, moved off the retired flicks.co.uk onto its own Show Times page, replayed from a REAL capture
 * (2026-12-07) with its scripts and styles removed, and one event's page (Hexed). NEVER hits the network.
 */
class MarketHallBrynmawrSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://markethallcinema.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("market-hall-brynmawr") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new MarketHallBrynmawrClient(http, base, UkRoster("MarketHallCinemaBrynmawr"), () => Instant.parse(now))
  private val scraper = client("2026-12-07T10:00:00Z")
  private val films: Seq[CinemaMovie] = scraper.fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Market Hall's Show Times page" should "be one request for the whole programme" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/show-times")
  }

  it should "give every film once with every day, in the year its weekday falls in" in {
    films.map(_.movie.title) should contain allOf ("Hexed", "Violent Night 2")
    film("Hexed").showtimes.map(_.dateTime) shouldBe (7 to 10).map(day => LocalDateTime.of(2026, 12, day, 17, 0))
    film("Violent Night 2").showtimes.map(_.dateTime) shouldBe (7 to 10).map(day => LocalDateTime.of(2026, 12, day, 19, 30))
  }

  it should "give each showing's screen and the note beside it as a format" in {
    val hexed = film("Hexed").showtimes
    hexed.flatMap(_.room).distinct shouldBe Seq("Screen One")
    hexed.map(_.format) shouldBe Seq(List("Subtitled HoH"), Nil, List("AFS Screening"), Nil)
  }

  it should "read the certificate off the badge, the running time, poster and event page" in {
    val hexed = film("Hexed")
    hexed.ageRating shouldBe Some("PG")
    hexed.movie.runtimeMinutes shouldBe Some(110)
    hexed.posterUrl.value shouldBe "https://admin.markethallcinema.co.uk/user_resources/media/events/1779/poster/poster_1779.jpg"
    hexed.filmUrl.value shouldBe s"$base/event/hexed/01779"
  }

  it should "carry no production year: the site prints none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out days before the day it is asked on" in {
    val later = client("2026-12-09T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 9)
  }

  it should "fail the scrape on a page with no days" in {
    val shell = new FakeHttpFetch("market-hall-brynmawr") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new MarketHallBrynmawrClient(shell, base, UkRoster("MarketHallCinemaBrynmawr"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
  }

  "The Market Hall's event page" should "add the synopsis and trailer, read once a film by the detail enrichment" in {
    val detail = scraper.fetchFilmDetail(film("Hexed").filmUrl.value).value
    detail.synopsis.value should startWith ("An impulsive and unconventional teenage girl")
    detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=mtC4sjABZNw"
    detail.runtimeMinutes shouldBe Some(110)
    detail.ageRating shouldBe Some("PG")
    scraper.fetchFilmDetail("https://www.flicks.co.uk/movie/hexed/").value.synopsis shouldBe None
  }
}
