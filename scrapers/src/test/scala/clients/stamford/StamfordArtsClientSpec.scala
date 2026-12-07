package clients.stamford

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.StamfordArtsClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of Stamford Arts Centre's own site (2026-12-04): its three cinema listing pages each trimmed to
 * some of their cards (the scroll's `?page=N` links kept), and five film pages whole but for scripts, styles and comments.
 * NEVER hits the network.
 */
class StamfordArtsClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.stamfordartscentre.com"
  private val asked  = new ConcurrentLinkedQueue[String]
  // The fixture tree names a listing's later pages `cinema/page-N` where the site says `cinema/?page=N`.
  private val http   = new FakeHttpFetch("stamford") {
    override def get(url: String): String = { asked.add(url); super.get(url.replace("/?page=", "/page-")) }
  }
  private val films: Seq[CinemaMovie] = new StamfordArtsClient(http, origin, UkRoster("ArtsCentreStamford"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Stamford Arts Centre" should "follow the listing's own pages, then ask each film's page once, never a day" in {
    asked.asScala.toSeq.take(3) shouldBe Seq(s"$origin/whats-on/cinema/", s"$origin/whats-on/cinema/?page=2", s"$origin/whats-on/cinema/?page=3")
    asked.asScala.drop(3).toSeq.map(_.stripPrefix(s"$origin/whats-on/all-shows/").takeWhile(_ != '/')).toSet shouldBe
      Set("la-bola-negra", "the-royal-ballet-the-nutcracker", "behemoth", "exhibition-on-screen-renoir-and-love", "exhibition-on-screen-monet")
    asked should have size 8
    films should have size 5
  }

  it should "list every day of a film with its booking link, to the end of the programme" in {
    val bola = film("LA BOLA NEGRA")
    bola.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 7, 19, 30), LocalDateTime.of(2026, 12, 12, 16, 0))
    bola.showtimes.map(_.bookingUrl.value) shouldBe Seq(s"$origin/bookevent/la-bola-negra/1071806", s"$origin/bookevent/la-bola-negra/1071807")
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 5, 11)
    film("The Royal Ballet: THE NUTCRACKER").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 14, 0))
  }

  it should "carry the credits line: director, countries, year and running time" in {
    val bola = film("LA BOLA NEGRA")
    bola.director shouldBe Seq("Javier Calvo", "Javier Ambrossi")
    bola.movie.countries shouldBe Seq("Spain", "France")
    bola.movie.releaseYear shouldBe Some(2026)
    bola.movie.runtimeMinutes shouldBe Some(159)
  }

  it should "carry the cast, synopsis, certificate, poster, trailer and film page" in {
    val bola = film("LA BOLA NEGRA")
    bola.cast should contain allOf ("Guitarricadelafuente", "Glenn Close")
    bola.synopsis.value should startWith ("Oscar winner Penelope Cruz")
    bola.synopsis.value should not include "ACCESSIBILITY"
    bola.ageRating shouldBe Some("15")
    bola.posterUrl.value should startWith (s"$origin/media/9448/")
    bola.trailerUrl.value should startWith ("https://www.youtube.com/embed/lBVxKt0gKDY")
    bola.filmUrl.value shouldBe s"$origin/whats-on/all-shows/la-bola-negra/15408"
  }

  it should "read an event cinema page, which has no credits line, by its approximate runtime" in {
    val nutcracker = film("The Royal Ballet: THE NUTCRACKER")
    nutcracker.movie.runtimeMinutes shouldBe Some(140)
    nutcracker.movie.releaseYear shouldBe None
    nutcracker.synopsis.value should startWith ("At a cosy Christmas party")
  }

  it should "fail the scrape on a listing without film cards" in {
    val shell = new FakeHttpFetch("stamford") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    an[IllegalArgumentException] should be thrownBy new StamfordArtsClient(shell, origin, UkRoster("ArtsCentreStamford"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
