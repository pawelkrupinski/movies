package clients.wixcinema

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.WixEventsCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays the REAL events data of Empire Cinema Sandwich's Wix home page (2026-12-04): its `wix-warmup-data` events, each
 * without its registration and calendar settings, and the page's nine TicketSource links. NEVER hits the network.
 */
class WixEventsCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://www.empiresandwich.co.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("wixcinema") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new WixEventsCinemaClient(http, origin, UkRoster("EmpireCinemaSandwich"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Empire Cinema Sandwich" should "read the whole programme off one request" in {
    asked.asScala.toSeq shouldBe Seq(origin)
    films.map(_.movie.title) should contain theSameElementsAs Seq("Ghosts: The Possession of Button House", "National Theatre Live: Hay Fever")
  }

  it should "list every screening in the venue's time, each with its TicketSource booking page found by day and time" in {
    val ghosts = film("Ghosts: The Possession of Button House")
    ghosts.showtimes should have size 8
    ghosts.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 4, 19, 45)
    ghosts.showtimes.head.bookingUrl.value shouldBe "https://www.ticketsource.com/empiresandwich/ghosts-the-possession-of-button-house-12a/2026-12-04/19:45/t-plyedge"
    ghosts.showtimes.map(_.dateTime).contains(LocalDateTime.of(2026, 12, 5, 14, 15)) shouldBe true
    film("National Theatre Live: Hay Fever").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 14, 19, 30))
  }

  it should "take the certificate off the title, the running time and synopsis off the description, and the poster and page of the event" in {
    val ghosts = film("Ghosts: The Possession of Button House")
    ghosts.ageRating shouldBe Some("12A")
    ghosts.movie.rawTitle shouldBe Some("Ghosts: The Possession of Button House (12A)")
    ghosts.movie.runtimeMinutes shouldBe Some(97)
    ghosts.synopsis.value should startWith ("Based on the BBC sitcom")
    ghosts.synopsis.value should not include "Runtime"
    ghosts.posterUrl.value should startWith ("https://static.wixstatic.com/media/")
    ghosts.filmUrl.value shouldBe s"$origin/event-details-1/ghosts-the-possession-of-button-house-12a-2026-12-04-19-45"
    film("National Theatre Live: Hay Fever").movie.runtimeMinutes shouldBe None
  }

  it should "fail the scrape on a page that holds no Wix events data" in {
    val shell = new FakeHttpFetch("wixcinema") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalStateException] should be thrownBy new WixEventsCinemaClient(shell, origin, UkRoster("EmpireCinemaSandwich"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
