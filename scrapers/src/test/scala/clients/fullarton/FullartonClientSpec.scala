package clients.fullarton

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.FullartonClient

import scala.jdk.CollectionConverters.*

/**
 * Replays a REAL captured home page of The Fullarton's own site (2026-12-04), trimmed to six of its 22 event cards, scripts and
 * styles removed. NEVER hits the network.
 */
class FullartonClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://thefullarton.co.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("fullarton") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new FullartonClient(http, origin, UkRoster("TheFullartonCastleDouglas"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Fullarton" should "read the whole programme off one request, however many films or days" in {
    asked.asScala.toSeq shouldBe Seq(origin)
    films.map(_.movie.title) should contain theSameElementsAs Seq("Merry Christmas Aubrey Flint", "Ebenezer", "Andre Rieu's 2026 Christmas Concert: Let It Snow", "Ntlive: Hay Fever", "Jumanji: Open World", "Rbo: Götterdämmerung")
  }

  it should "list every date on sale, a year-less one placed in its year, each with the event's TicketSource link" in {
    val aubrey = film("Merry Christmas Aubrey Flint")
    aubrey.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 19, 0), LocalDateTime.of(2026, 12, 6, 19, 0))
    aubrey.showtimes.flatMap(_.bookingUrl).distinct shouldBe Seq("https://www.ticketsource.com/thefullarton/e-rvdobby")
    film("Ntlive: Hay Fever").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 14, 19, 0))
    film("Andre Rieu's 2026 Christmas Concert: Let It Snow").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 27, 14, 0))
  }

  it should "carry the certificate, running time, genres, synopsis, trailer, poster and page of an event" in {
    val aubrey = film("Merry Christmas Aubrey Flint")
    aubrey.ageRating shouldBe Some("PG")
    aubrey.movie.runtimeMinutes shouldBe Some(98)
    aubrey.movie.genres shouldBe Seq("Comedy")
    aubrey.synopsis.value should startWith ("Aubrey Flint, a reclusive man on community service")
    aubrey.trailerUrl.value shouldBe "https://youtube.com/embed/tXTjMR-zac0"
    aubrey.posterUrl.value should startWith ("https://thefullarton.co.uk/media/pages/events/merry-christmas-aubrey-flint/")
    aubrey.filmUrl.value shouldBe s"$origin/events/merry-christmas-aubrey-flint"
    film("Ebenezer").movie.genres shouldBe Seq("Fantasy", "Adventure")
    film("Ebenezer").movie.runtimeMinutes shouldBe Some(115)
  }

  it should "read hours and minutes, none for a time to be advised, and no genre of a filmed live event" in {
    film("Rbo: Götterdämmerung").movie.runtimeMinutes shouldBe Some(350)
    film("Ntlive: Hay Fever").movie.runtimeMinutes shouldBe Some(126)
    film("Jumanji: Open World").movie.runtimeMinutes shouldBe None
    film("Rbo: Götterdämmerung").movie.genres shouldBe empty
  }

  it should "fail the scrape on a page with no event cards" in {
    val shell = new FakeHttpFetch("fullarton") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new FullartonClient(shell, origin, UkRoster("TheFullartonCastleDouglas"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
