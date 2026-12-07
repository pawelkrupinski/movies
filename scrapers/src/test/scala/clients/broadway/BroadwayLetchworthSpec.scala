package clients.broadway

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.BroadwayLetchworthClient

import scala.jdk.CollectionConverters.*

/**
 * Broadway Cinema & Theatre, Letchworth, moved off the retired flicks.co.uk onto its own site, replayed from a REAL capture (2026-12-07,
 * the what's-on page and every day its date list names, then one film's page) with scripts, styles and comments removed. NEVER hits the network.
 */
class BroadwayLetchworthSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://www.broadway-letchworth.com"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("broadway-letchworth") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new BroadwayLetchworthClient(http, base, UkRoster("BroadwayLetchworth"), () => Instant.parse(now))
  private val scraper = client("2026-12-07T10:00:00Z")
  private val films: Seq[CinemaMovie] = scraper.fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Broadway's scrape" should "ask the what's-on page and one page for each other day of its date list, never a blind walk" in {
    val days = asked.asScala.toSeq
    days.head shouldBe s"$base/cinema/whats-on/"
    days.tail should have size 16
    days.tail should not contain s"$base/cinema/whats-on/2026/12/09/"
    days.tail should contain allOf (s"$base/cinema/whats-on/2026/12/24/", s"$base/cinema/whats-on/2027/01/03/")
    days.tail should not contain s"$base/cinema/whats-on/2026/12/25/"
  }

  it should "give every film once with every day it shows, from the first day to the last of the list" in {
    films.map(_.movie.title).distinct should have size films.size
    films.map(_.movie.title) should contain allOf ("Ebenezer", "Hexed", "The Cat In The Hat", "The Hunger Games: Sunrise on the Reaping")
    films.flatMap(_.showtimes).map(_.dateTime).min.toLocalDate shouldBe LocalDate.of(2026, 12, 9)
    films.flatMap(_.showtimes).map(_.dateTime).max.toLocalDate shouldBe LocalDate.of(2027, 1, 3)
    film("The Hunger Games: Sunrise on the Reaping").showtimes.map(_.dateTime).take(4) shouldBe
      Seq(LocalDateTime.of(2026, 12, 9, 14, 20), LocalDateTime.of(2026, 12, 9, 16, 45), LocalDateTime.of(2026, 12, 9, 20, 0), LocalDateTime.of(2026, 12, 10, 12, 45))
  }

  it should "give each showing's booking link" in {
    film("The Hunger Games: Sunrise on the Reaping").showtimes.head.bookingUrl.value shouldBe s"$base/shows/book/9999/51129/"
  }

  it should "read the certificate, poster, synopsis and film page off the teaser" in {
    val hunger = film("The Hunger Games: Sunrise on the Reaping")
    hunger.ageRating shouldBe Some("12A")
    hunger.posterUrl.value should startWith ("https://booking.broadway-letchworth.com/CDN/media/entity/get/FilmPosterGraphic/A000005341")
    hunger.synopsis.value should startWith ("Revisit the world of Panem")
    hunger.filmUrl.value shouldBe s"$base/cinema/whats-on/the-hunger-games-sunrise-on-the-reaping/"
  }

  it should "take a screening's kind out of the title into the showings' format, one film under the film's title" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes.flatMap(_.format).distinct should contain ("Subtitled Screening")
    ebenezer.showtimes.filter(_.format.isEmpty) should not be empty
    films.map(_.movie.title) should not contain "Subtitled Screening: Ebenezer"
    film("Focker In Law").showtimes.flatMap(_.format).distinct should contain ("Babies Screening")
  }

  it should "carry no production year: the site prints none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out days before the day it is asked on" in {
    val later = client("2026-12-20T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 20)
  }

  it should "fail the scrape on a page that prints no day" in {
    val shell = new FakeHttpFetch("broadway-letchworth") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new BroadwayLetchworthClient(shell, base, UkRoster("BroadwayLetchworth"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
  }

  "Broadway's film page" should "add the full synopsis, certificate, running time and trailer, read once a film by the detail enrichment" in {
    val detail = scraper.fetchFilmDetail(film("The Hunger Games: Sunrise on the Reaping").filmUrl.value).value
    detail.runtimeMinutes shouldBe Some(158)
    detail.ageRating shouldBe Some("12A")
    detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=lYXtL5TreOE"
    detail.synopsis.value should startWith ("Revisit the world of Panem")
    scraper.fetchFilmDetail("https://www.flicks.co.uk/movie/ebenezer/").value.runtimeMinutes shouldBe None
  }
}
