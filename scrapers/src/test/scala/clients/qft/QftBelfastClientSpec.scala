package clients.qft

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.QftBelfastClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of Queen's Film Theatre's own site (2026-12-04: the all-films page trimmed to four of its 60
 * cards, and those four films' pages, scripts, styles and comments removed). NEVER hits the network.
 */
class QftBelfastClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://queensfilmtheatre.com"
  private val venue  = UkRoster("QueenSFilmTheatreBelfast")
  private def client(at: String, asked: ConcurrentLinkedQueue[String]) = new QftBelfastClient(new FakeHttpFetch("qft") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }, origin, venue, () => Instant.parse(at))

  private val asked = new ConcurrentLinkedQueue[String]
  private val films: Seq[CinemaMovie] = client("2026-12-04T10:00:00Z", asked).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "QFT Belfast" should "ask the programme once and each film's own page once, never a day" in {
    val requests = asked.asScala.toSeq
    requests.head shouldBe s"$origin/whats-on/all-films"
    requests.tail.toSet shouldBe Set("You-Can-See-Everything", "Behemoth", "A-Fistful-of-Dollars", "Conversations-in-Bed").map(slug => s"$origin/whats-on/$slug")
    requests should have size 5
  }

  it should "list every day a film shows, past the two weeks the site's own day pages cover" in {
    val everything = film("You Can See Everything").showtimes.map(_.dateTime.toLocalDate)
    everything.max shouldBe LocalDate.of(2026, 12, 31)
    everything.distinct.size should be > 10
    film("Behemoth!").showtimes.map(_.dateTime.toLocalDate).distinct.size shouldBe 6
  }

  it should "give each time its booking link" in {
    val behemoth = film("Behemoth!")
    behemoth.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 5, 12, 50)).value.bookingUrl.value shouldBe s"$origin/cart/addBooking/21209"
    behemoth.showtimes.map(_.dateTime) should contain (LocalDateTime.of(2026, 12, 10, 18, 0))
  }

  it should "carry the film's details: year, genre, director, country, runtime, certificate, synopsis, trailer, poster" in {
    val behemoth = film("Behemoth!")
    behemoth.movie.releaseYear shouldBe Some(2026)
    behemoth.movie.genres shouldBe Seq("Drama")
    behemoth.director shouldBe Seq("Tony Gilroy")
    behemoth.movie.countries shouldBe Seq("USA")
    behemoth.movie.runtimeMinutes shouldBe Some(124)
    behemoth.ageRating shouldBe Some("15")
    behemoth.synopsis.value should startWith ("Michael Clayton director Tony Gilroy returns")
    behemoth.synopsis.value should include ("Alex Serian (Pascal), a gifted cellist")
    behemoth.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=I6tMFYT9s7E"
    behemoth.posterUrl.value should startWith (s"$origin/download/images/")
    behemoth.filmUrl.value shouldBe s"$origin/whats-on/Behemoth"
  }

  it should "keep a repertory film's own year and several countries, and a film without a certificate" in {
    val fistful = film("A Fistful of Dollars")
    fistful.movie.releaseYear shouldBe Some(1964)
    fistful.movie.countries shouldBe Seq("Italy", "Spain", "West Germany")
    fistful.movie.runtimeMinutes shouldBe Some(96)
    film("Conversations in Bed + introduction").ageRating shouldBe None
  }

  it should "not ask for a film whose runs have all ended" in {
    val later = new ConcurrentLinkedQueue[String]
    val movies = client("2026-12-20T10:00:00Z", later).fetch()
    movies.map(_.movie.title) shouldBe Seq("You Can See Everything")
    later.asScala.toSeq should have size 2
  }

  it should "fail the scrape on a page without film cards" in {
    val shell = new FakeHttpFetch("qft") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    an[IllegalArgumentException] should be thrownBy new QftBelfastClient(shell, origin, venue, () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
