package clients.holyhead

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.HolyheadCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured pages of the Empire Cinema Holyhead (`www.holyheadcinema.co.uk`, 2026-12-05): its what's-on, coming-soon and
 * events pages and the page of each film they link, each cut to its `main` and its JSON-LD (scripts, styles, head and footer
 * removed, nothing else altered). NEVER hits the network.
 */
class HolyheadCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at    = Instant.parse("2026-12-05T09:00:00Z")
  private val site  = "https://www.holyheadcinema.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("holyhead-cinema") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new HolyheadCinemaClient(http, site, UkRoster("EmpireCinemaHolyhead"), () => at).fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "the Empire Holyhead" should "read its three listing pages and the page of each film they link, once each" in {
    val requests = asked.asScala.toSeq.map(_.stripPrefix(site))
    requests.take(3) shouldBe Seq("/whats-on/", "/coming-soon/", "/events/")
    requests.drop(3) should have size 9
    requests.drop(3).foreach(_ should startWith("/films/"))
    requests.distinct shouldBe requests
  }

  it should "give every screening a film's page lists, the days past the week the what's-on page shows included" in {
    val hexed = film("Hexed")
    hexed.showtimes.map(_.dateTime).head shouldBe LocalDateTime.of(2026, 12, 5, 12, 30)
    hexed.showtimes should have size 8
    hexed.showtimes.head.bookingUrl.value shouldBe s"$site/book/12167/"
    films.flatMap(_.showtimes).map(_.bookingUrl.value).distinct should have size films.flatMap(_.showtimes).size
  }

  it should "list a film or event with nothing on sale (coming soon, fully booked) as no listing" in {
    films.map(_.movie.title) should not contain "Werwulf"
    films.map(_.movie.title) should not contain "The Polar Express Pyjama Experience"   // fully booked: its page prints no time
  }

  it should "carry the facts the film's page states: runtime, certificate, synopsis, poster" in {
    val hexed = film("Hexed")
    hexed.movie.runtimeMinutes shouldBe Some(99)
    hexed.ageRating.value shouldBe "PG"
    hexed.synopsis.value should startWith("An impulsive and unconventional teenage girl named Billie")
    hexed.posterUrl.value shouldBe s"$site/posters/hexed-800.webp"
    hexed.filmUrl.value shouldBe s"$site/films/hexed/"
    hexed.movie.releaseYear shouldBe None
    film("Focker In-Law").ageRating.value shouldBe "12A"
  }
}
