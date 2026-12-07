package clients.pickaquoy

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.PickaquoyKirkwallClient

import scala.jdk.CollectionConverters.*

/**
 * The Phoenix Cinema, Kirkwall, moved off the retired flicks.co.uk onto the Pickaquoy Centre's own What's on page, replayed from a REAL
 * capture (2026-12-07) with its scripts and styles removed, and one film's page (The Royal Ballet: The Nutcracker). NEVER hits the network.
 */
class PickaquoyKirkwallSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://www.pickaquoy.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("pickaquoy-kirkwall") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new PickaquoyKirkwallClient(http, base, UkRoster("PhoenixKirkwallOkneyIslands"), () => Instant.parse(now))
  private val scraper = client("2026-12-07T10:00:00Z")
  private val films: Seq[CinemaMovie] = scraper.fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Pickaquoy What's on page" should "be one request, however many films and days" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/cinema/whats-on")
  }

  it should "give every film once with every day it shows, from the day it is asked on" in {
    films.map(_.movie.title).distinct should have size films.size
    films.map(_.movie.title) should contain ("The Royal Ballet: The Nutcracker")
    films.flatMap(_.showtimes).map(_.dateTime).min shouldBe LocalDateTime.of(2026, 12, 7, 12, 0)
    films.flatMap(_.showtimes).map(_.dateTime).max shouldBe LocalDateTime.of(2027, 2, 9, 12, 0)
  }

  it should "read a four-digit 24-hour time, several on one day, and the days after each" in {
    film("The Royal Ballet: The Nutcracker").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 8, 12, 30), LocalDateTime.of(2026, 12, 13, 14, 0))
  }

  it should "keep a note beside a time as that showing's format" in {
    val all = films.flatMap(_.showtimes)
    all.flatMap(_.format).distinct should contain allOf ("Subtitled", "3D", "Relaxed")
    all.filter(_.format.isEmpty) should not be empty
  }

  it should "give the certificate, poster, film page and booking link" in {
    val nutcracker = film("The Royal Ballet: The Nutcracker")
    nutcracker.ageRating shouldBe Some("PG")
    nutcracker.posterUrl.value shouldBe s"$base/media/5168/rbo-the-nutcracker-400x270.jpg"
    nutcracker.filmUrl.value shouldBe s"$base/events/whats-on/the-royal-ballet-the-nutcracker/"
    nutcracker.showtimes.flatMap(_.bookingUrl).distinct shouldBe Seq("https://bookings.pickaquoy.com/scuba6/stellar2/centreStageBooking.php")
  }

  it should "read a bracketed year after a title as the production year and keep the printed title as the raw one" in {
    val wonderful = film("Christmas Classic: It’s A Wonderful Life")
    wonderful.movie.releaseYear shouldBe Some(1946)
    wonderful.movie.rawTitle shouldBe Some("Christmas Classic: It’s A Wonderful Life (1946)")
    films.filterNot(_ eq wonderful).map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out days before the day it is asked on" in {
    val later = client("2026-12-14T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 14)
  }

  it should "fail the scrape on a page with no film blocks" in {
    val shell = new FakeHttpFetch("pickaquoy-kirkwall") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new PickaquoyKirkwallClient(shell, base, UkRoster("PhoenixKirkwallOkneyIslands"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
  }

  "The Pickaquoy film page" should "add the running time, trailer and synopsis, read once a film by the detail enrichment" in {
    val detail = scraper.fetchFilmDetail(film("The Royal Ballet: The Nutcracker").filmUrl.value).value
    detail.runtimeMinutes shouldBe Some(140)
    detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=ivOTLuG0I6c"
    detail.synopsis.value should startWith ("Discover the enchantment of ballet")
    detail.ageRating shouldBe Some("PG")
    scraper.fetchFilmDetail("https://www.flicks.co.uk/movie/x/").value.runtimeMinutes shouldBe None
  }
}
