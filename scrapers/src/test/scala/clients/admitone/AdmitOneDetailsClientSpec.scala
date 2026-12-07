package clients.admitone

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.AdmitOneDetailsClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captures (2026-12-05; scripts, styles and comments removed, the home page cut to its first three films) of Brunswick
 * Moviebowl Londonderry's Admit One site: its home page and the `details/?eventCode=` page of each of those films. NEVER hits the network.
 */
class AdmitOneDetailsClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at     = Instant.parse("2026-12-05T09:00:00Z")
  private val origin = "https://brunswickmoviebowl.admit-one.eu"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("admit-one-details") {
      override def getBytes(url: String): Array[Byte] = { log.add(url); super.getBytes(url) }
    }
    (new AdmitOneDetailsClient(http, origin, UkRoster("BrunswickMoviebowlLondonderry"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "AdmitOneDetailsClient.fetch" should "read the home page, then each film's details page, never a request for a day" in {
    asked shouldBe Seq(s"$origin/", s"$origin/details/?eventCode=114404", s"$origin/details/?eventCode=116467", s"$origin/details/?eventCode=105952")
  }

  it should "give each film once with every day its page lists" in {
    films.map(_.cinema).toSet shouldBe Set(UkRoster("BrunswickMoviebowlLondonderry"))
    films.map(_.movie.title).toSet shouldBe Set("It’s A Wonderful Life - 80th Anniversary", "Arthur Christmas 15th Anniversary", "Avengers: Doomsday")
    val avengers = byTitle("Avengers: Doomsday")
    avengers.showtimes should have size 24
    avengers.showtimes.map(_.dateTime.toLocalDate).distinct.map(_.getDayOfMonth) shouldBe Seq(16, 17, 18, 19, 20, 24)
    avengers.showtimes.head.bookingUrl.value should startWith (s"$origin/seats/?perfCode=")
    byTitle("Arthur Christmas 15th Anniversary").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 6, 11, 20))
  }

  it should "carry the facts the page states" in {
    val avengers = byTitle("Avengers: Doomsday")
    avengers.movie.runtimeMinutes shouldBe Some(160)
    avengers.ageRating shouldBe Some("12A")
    avengers.director shouldBe Seq("Joe Russo", "Anthony Russo")
    avengers.movie.genres shouldBe Seq("Science Fiction", "Action")
    avengers.synopsis.value should startWith ("The Avengers, Wakandans")
    avengers.posterUrl.value shouldBe "https://images.admit-one.eu//filmimages/small/105952.jpg"
    avengers.filmUrl.value shouldBe s"$origin/details/?eventCode=105952"
    avengers.externalIds shouldBe Map("admitone" -> "105952")
    byTitle("Arthur Christmas 15th Anniversary").movie.genres shouldBe Seq("Comedy", "Family")
  }

  it should "take the release date for an upper bound of the year, never the year" in {
    byTitle("It’s A Wonderful Life - 80th Anniversary").movie.releaseYear shouldBe None
    byTitle("It’s A Wonderful Life - 80th Anniversary").movie.releaseYearUpperBound shouldBe Some(2026)
  }

  it should "not offer a cast, a trailer or a country" in {
    val film = byTitle("Avengers: Doomsday")
    film.cast shouldBe empty
    film.trailerUrl shouldBe None
    film.movie.countries shouldBe empty
  }
}
