package clients.capitol

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.CapitolHorshamClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of The Capitol Horsham's own site (2026-12-04): the WordPress events API trimmed to six of its
 * 71 events (five screenings or stage shows beside a stage show), and five event pages with their scripts, styles and
 * comments removed. NEVER hits the network.
 */
class CapitolHorshamClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.thecapitolhorsham.com"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("capitol") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new CapitolHorshamClient(http, origin, UkRoster("CapitolHorsham"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Capitol Horsham" should "ask the API once and each screening's page once, never a stage show's, never a day" in {
    asked.asScala.toSeq.head should startWith (s"$origin/wp-json/wp/v2/events")
    asked.asScala.toSeq.tail.toSet shouldBe Set("the-holiday-12a", "hexed", "met-opera-live-otello", "cinema-test-event", "nt-live-the-misanthrope").map(slug => s"$origin/events/$slug/")
    asked should have size 6
  }

  it should "list every day on sale with each time's booking link, and drop an event with no session" in {
    films.map(_.movie.title).toSet shouldBe Set("The Holiday", "Hexed", "Met Opera Live: Otello", "NT Live: The Misanthrope")
    val hexed = film("Hexed")
    hexed.showtimes should have size 17
    hexed.showtimes.map(_.dateTime.toLocalDate).distinct should have size 6
    hexed.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 5, 10, 0)
    hexed.showtimes.head.bookingUrl.value shouldBe s"$origin/book-tickets/?id=1638832"
    film("NT Live: The Misanthrope").showtimes.map(_.dateTime.toLocalDate) shouldBe Seq(LocalDate.of(2026, 12, 10))
  }

  it should "carry the certificate, synopsis, trailer, poster and runtime an event page offers" in {
    val hexed = film("Hexed")
    hexed.ageRating shouldBe Some("PG")
    hexed.synopsis.value should startWith ("In DISNEY’S HEXED")
    hexed.synopsis.value should not include "Watch the official trailer"
    hexed.trailerUrl.value shouldBe "https://www.youtube.com/embed/UzCSjtS8RgU"
    hexed.posterUrl.value shouldBe s"$origin/wp-content/uploads/2026/11/Hexed.jpg"
    hexed.filmUrl.value shouldBe s"$origin/events/hexed/"
    film("Met Opera Live: Otello").movie.runtimeMinutes shouldBe Some(200)
  }

  it should "read an opera's cast and director lines, and a title's trailing certificate off the title" in {
    val otello = film("Met Opera Live: Otello")
    otello.cast should contain allOf ("Ailyn Pérez", "Brian Jagde")
    otello.director shouldBe Seq("Bartlett Sher")
    otello.synopsis.value should not include "ESTIMATED RUNTIME"
    film("The Holiday").ageRating shouldBe Some("12A")
  }

  it should "fail the scrape on an answer without events" in {
    val shell = new FakeHttpFetch("capitol") { override def get(url: String): String = "[]" }
    an[IllegalArgumentException] should be thrownBy new CapitolHorshamClient(shell, origin, UkRoster("CapitolHorsham"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }

  "a Horsham Film Society screening" should "read its 'Director:' line as the director and keep only the prose as the synopsis" in {
    // captured 2026-12-05; its one session (2027-05-10) is read from a day within the horizon of it
    val page   = new FakeHttpFetch("capitol").get(s"$origin/events/hfs-the-secret-agent-o-agente-secreto/")
    val agent  = services.cinemas.uk.CapitolHorshamParser.film(page, s"$origin/events/hfs-the-secret-agent-o-agente-secreto/", UkRoster("CapitolHorsham"),
      java.time.LocalDate.of(2027, 5, 1)).value
    agent.director shouldBe Seq("Kleber Mendonça Filho")
    agent.synopsis.value shouldBe ("Brazil, 1977. An academic is on the run from mercenaries after being targeted by a dictator amid a ruthless, " +
      "political tumult. With help from the underground resistance, he tries to flee the country with his young son, but soon discovers " +
      "that Recife during Carnival is not a safe haven.")
  }
}
