package clients.sjt

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SjtScarboroughClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of the Stephen Joseph Theatre's own site (2026-12-04): its events page trimmed to two theatre
 * and three cinema cards, and the page of each cinema event. NEVER hits the network.
 */
class SjtScarboroughClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://sjt.uk.com"
  private val now    = () => Instant.parse("2026-12-04T10:00:00Z")
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("sjt") { override def get(url: String): String = { asked.add(url); super.get(url) } }
  private val films  = new SjtScarboroughClient(http, origin, UkRoster("StephenJosephTheatreScarborough"), now).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "SJT Scarborough" should "ask the events page once, then the page of each cinema event only, never a day or a stage show" in {
    asked.asScala.toSeq shouldBe Seq(s"$origin/events", s"$origin/events/ghosts-the-possession-of-button-house-pg", s"$origin/events/home-alone-1990-pg", s"$origin/events/ebenezer-12a")
    films.map(_.movie.title) should contain theSameElementsAs Seq("Ghosts: The Possession of Button House", "Home Alone (1990)", "Ebenezer")
  }

  it should "list every showing of an event with its booking link, to the end of the programme" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 21, 18, 45), LocalDateTime.of(2026, 12, 22, 18, 45), LocalDateTime.of(2026, 12, 26, 18, 45),
      LocalDateTime.of(2026, 12, 28, 18, 45), LocalDateTime.of(2026, 12, 29, 13, 45), LocalDateTime.of(2026, 12, 30, 18, 45))
    ebenezer.showtimes.flatMap(_.bookingUrl).foreach(_ should include ("add-to-basket?EventInstanceId="))
    ebenezer.showtimes.flatMap(_.bookingUrl) should have size 6
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 30)
    film("Ghosts: The Possession of Button House").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 18, 45), LocalDateTime.of(2026, 12, 7, 19, 45))
  }

  it should "carry the certificate, in either of the card's forms" in {
    film("Ghosts: The Possession of Button House").ageRating shouldBe Some("PG")
    film("Ebenezer").ageRating shouldBe Some("12A")
    film("Home Alone (1990)").ageRating shouldBe Some("PG")
  }

  it should "take a repertory title's year as the film's own" in {
    film("Home Alone (1990)").movie.releaseYear shouldBe Some(1990)
    film("Ebenezer").movie.releaseYear shouldBe None
  }

  it should "carry the running time, director, synopsis, poster, page and trailer" in {
    val ghosts = film("Ghosts: The Possession of Button House")
    ghosts.movie.runtimeMinutes shouldBe Some(97)
    ghosts.director shouldBe Seq("Simon Hynd")
    ghosts.synopsis.value should not be empty
    ghosts.posterUrl.value should startWith (s"$origin/img/")
    ghosts.filmUrl shouldBe Some(s"$origin/events/ghosts-the-possession-of-button-house-pg")
    ghosts.trailerUrl shouldBe Some("https://www.youtube-nocookie.com/embed/iLKGXt5JHKk")
    film("Home Alone (1990)").movie.runtimeMinutes shouldBe Some(105)
  }

  it should "fail the scrape on an events page without events" in {
    val shell = new FakeHttpFetch("sjt") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    an[IllegalArgumentException] should be thrownBy new SjtScarboroughClient(shell, origin, UkRoster("StephenJosephTheatreScarborough"), now).fetch()
  }
}
