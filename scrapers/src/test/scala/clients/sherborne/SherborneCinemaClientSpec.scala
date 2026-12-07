package clients.sherborne

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SherborneCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of the Sherborne Cinema's own site (2026-12-04): the programme trimmed to three of its 27 days,
 * and the film-info page with its scripts, styles and comments removed. NEVER hits the network.
 */
class SherborneCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.sherbornecinema.co.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("sherborne") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new SherborneCinemaClient(http, origin, UkRoster("SherborneCinemaGloucester"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Sherborne Cinema" should "ask the programme and the film-info page once each, however many days and films" in {
    asked.asScala.toSeq shouldBe Seq(s"$origin/programme", s"$origin/film-info")
  }

  it should "list every showing of each day, a film's several times and its booking links, and leave out a slot with no film yet" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 13, 0), LocalDateTime.of(2026, 12, 11, 14, 30), LocalDateTime.of(2026, 12, 13, 18, 0))
    ebenezer.showtimes.head.bookingUrl.value shouldBe "https://www.ticketsource.com/sherborne-cinema/ebenezer-12a-128-mins/e-pkezgbk"
    film("Hexed").showtimes.map(_.dateTime) should contain (LocalDateTime.of(2026, 12, 11, 17, 0))
    films.map(_.movie.title) should not contain "Film tbc"
    film("Andre rieu's 2026 christmas concert: let it snow").showtimes.map(_.dateTime.toLocalTime.toString) shouldBe Seq("15:30", "19:30")
  }

  it should "read the certificate, running time and poster of a slot, and the verbatim title it recased" in {
    val ebenezer = film("Ebenezer")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.movie.rawTitle shouldBe Some("EBENEZER")
    ebenezer.posterUrl.value shouldBe "https://secure.toolkitfiles.co.uk/clients/29131/siteimages/small/Ebeneezer.jpg"
  }

  it should "carry the synopsis, director, cast and trailer the film-info page offers" in {
    val hexed = film("Hexed")
    hexed.synopsis should not be empty
    hexed.synopsis.value should not include "BOOK NOW"
    hexed.director should not be empty
    hexed.trailerUrl.value should startWith ("https://www.youtube.com/embed/")
  }
}
