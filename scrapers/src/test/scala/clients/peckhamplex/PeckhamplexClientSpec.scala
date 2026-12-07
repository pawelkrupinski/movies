package clients.peckhamplex

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.FilmDetail
import services.cinemas.uk.PeckhamplexClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of Peckhamplex's own site (2026-12-04: `/api/v1/film/by/dates` whole, the home page with
 * its scripts, styles and comments removed). NEVER hits the network.
 */
class PeckhamplexClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-04T10:00:00Z")
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("peckhamplex") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new PeckhamplexClient(http, "https://www.peckhamplex.london", UkRoster("Peckhamplex"), () => at).fetch()

  private def days: Seq[LocalDate] = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

  "Peckhamplex" should "be two requests, never one per day: the by-dates API and the home page" in {
    asked.asScala.toSeq shouldBe Seq("https://www.peckhamplex.london/api/v1/film/by/dates", "https://www.peckhamplex.london/")
  }

  it should "cover every day the API lists, event cinema months ahead included" in {
    days.head shouldBe LocalDate.of(2026, 12, 4)
    days.last shouldBe LocalDate.of(2027, 5, 11)
    days should have size 23
    films.flatMap(_.showtimes) should have size 166
    films.find(_.movie.title.startsWith("EXHIBITION ON SCREEN: Monet")).value.showtimes.map(_.dateTime) should contain (LocalDateTime.of(2027, 5, 11, 19, 0))
  }

  it should "link each session to its Veezi checkout and flag a hard-of-hearing one" in {
    val hunger = films.find(_.movie.title == "The Hunger Games: Sunrise on the Reaping").value
    val first  = hunger.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 4, 14, 15)).value
    first.bookingUrl.value shouldBe "https://ticketing.eu.veezi.com/purchase/85003?siteToken=f3d16dvfdem7nzemve42hxwj68"
    first.format shouldBe List("Hard of Hearing")
    hunger.showtimes.find(_.dateTime == LocalDateTime.of(2026, 12, 4, 20, 15)).value.format shouldBe Nil
  }

  it should "carry the home page's certificate, poster and film page for a film it shows" in {
    val behemoth = films.find(_.movie.title == "Behemoth!").value
    behemoth.ageRating shouldBe Some("15")
    behemoth.posterUrl.value shouldBe "https://www.peckhamplex.london/imgs/posters/medium/behemoth.jpg"
    behemoth.filmUrl.value shouldBe "https://www.peckhamplex.london/film/behemoth"
  }

  it should "fail the scrape on a home page without its film slider" in {
    val shell = new FakeHttpFetch("peckhamplex") { override def get(url: String): String = if (url.endsWith("/")) "<html></html>" else super.get(url) }
    an[IllegalArgumentException] should be thrownBy new PeckhamplexClient(shell, "https://www.peckhamplex.london", UkRoster("Peckhamplex"), () => at).fetch()
  }

  it should "read a film's page once for every detail the listing lacks, and nothing for a link off its own site" in {
    val client = new PeckhamplexClient(http, "https://www.peckhamplex.london", UkRoster("Peckhamplex"), () => at)
    val detail = client.fetchFilmDetail("https://www.peckhamplex.london/film/behemoth").value
    detail.synopsis.value should startWith ("A gifted cellist, Alex Serian (Pedro Pascal)")
    detail.synopsis.value should include ("begins to carry Alex on an adventure that will change him forever.")
    detail.director shouldBe Seq("Tony Gilroy")
    detail.cast.take(3) shouldBe Seq("Olivia Wilde", "Will Arnett", "Pedro Pascal")
    detail.runtimeMinutes shouldBe Some(124)
    detail.genres shouldBe Seq("Drama")
    detail.ageRating shouldBe Some("15")
    detail.posterUrl.value shouldBe "https://www.peckhamplex.london/imgs/posters/large/behemoth.jpg"
    detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=I6tMFYT9s7E"
    detail.releaseYear shouldBe None
    client.fetchFilmDetail("https://www.flicks.co.uk/movie/behemoth/") shouldBe Some(FilmDetail())
  }
}
