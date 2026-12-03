package clients.glitterfish

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.atomic.AtomicInteger

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.{GlitterfishGuideClient, GlitterfishGuideParser}
import tools.HttpFetch

/**
 * Replays REAL captured Glitterfish miniguide scripts (2026-12-03; whole films removed from the Walsall one, nothing
 * else altered): The Light Walsall (`walsall.thelight.co.uk`) and Parkway Louth (`louth.parkwaycinemas.co.uk`), the two
 * shapes the platform prints a day in. NEVER hits the network.
 */
class GlitterfishGuideClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at       = Instant.parse("2026-12-03T10:00:00Z")
  private val fixtures = new FakeHttpFetch("glitterfish")

  private def client(origin: String, venue: String, http: HttpFetch = fixtures) =
    new GlitterfishGuideClient(http, origin, UkRoster(venue), () => at)

  private val walsall = client("https://walsall.thelight.co.uk", "TheLightWalsall").fetch()
  private val louth   = client("https://louth.parkwaycinemas.co.uk", "ParkwayCinemaLouth").fetch()

  "The Light's script" should "read every film with every day it publishes, from one request" in {
    val requests = new AtomicInteger
    val counting = new FakeHttpFetch("glitterfish") { override def get(url: String): String = { requests.incrementAndGet(); super.get(url) } }
    val films = client("https://walsall.thelight.co.uk/", "TheLightWalsall", counting).fetch()
    requests.get shouldBe 1
    films should have size 5
    films.flatMap(_.showtimes) should have size 45
    val hunger = films.find(_.movie.title.startsWith("The Hunger Games")).value
    hunger.showtimes.map(_.dateTime.toLocalDate).distinct should have size 8
    hunger.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 3, 18, 40)
    films.find(_.movie.title == "Elf").value.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 11, 19, 30))
  }

  it should "carry the film's runtime, certificate and page, and book a screening on the film's page" in {
    val hunger = walsall.find(_.movie.title.startsWith("The Hunger Games")).value
    hunger.movie.runtimeMinutes shouldBe Some(158)
    hunger.ageRating shouldBe Some("12A")
    hunger.filmUrl.value shouldBe "https://walsall.thelight.co.uk/the-hunger-games-sunrise-on-the-reaping"
    hunger.showtimes.map(_.bookingUrl.value).distinct shouldBe Seq("https://walsall.thelight.co.uk/the-hunger-games-sunrise-on-the-reaping")
  }

  it should "decode the entities the script prints titles with" in {
    walsall.map(_.movie.title) should contain allOf ("Bing's Christmas and other stories", "André Rieu’s 2026 Christmas Concert: Let It Snow")
  }

  it should "tag the screen format and the accessibility collections ScreeningTokens keeps, and no programme strand" in {
    val formats = walsall.flatMap(_.showtimes).flatMap(_.format).distinct
    formats should contain allOf ("2D", "Audio Described")
    formats should contain noneOf ("Toddler Time", "Rewind", "Music", "Christmas Films at The Light")
  }

  "Parkway's script" should "read each day's sessions out of its format groups, with the ticket page it names" in {
    louth should have size 9
    louth.flatMap(_.showtimes) should have size 46
    val hunger = louth.find(_.movie.title.startsWith("The Hunger Games")).value
    hunger.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 3, 18, 30)
    hunger.showtimes.head.bookingUrl.value shouldBe "https://tickets.parkwaycinemas.co.uk/Ticketing/visSelectTickets.aspx?cinemacode=1003&txtsessionid=21942"
    hunger.movie.runtimeMinutes shouldBe Some(158)
  }

  it should "leave a film with no certificate unrated and treat a to-be-confirmed one alike" in {
    louth.find(_.movie.title.startsWith("The MET")).value.ageRating shouldBe None
    louth.find(_.movie.title.startsWith("Andre Rieu")).value.ageRating shouldBe None
    louth.find(_.movie.title.startsWith("Andre Rieu")).value.movie.title shouldBe "Andre Rieu's 2026 Christmas Concert: Let It Snow"
  }

  it should "not tag a programme type (event cinema) as a screen format" in {
    louth.flatMap(_.showtimes).flatMap(_.format).distinct shouldBe List("2D")
  }

  "the parser" should "cut a day beyond the horizon and one already past" in {
    val script = fixtures.get("https://walsall.thelight.co.uk/resource/services/miniguide/data.ashx")
    val origin = "https://walsall.thelight.co.uk"
    GlitterfishGuideParser.parse(script, origin, UkRoster("TheLightWalsall"), LocalDate.of(2026, 12, 5))
      .flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 5)
    GlitterfishGuideParser.parse(script, origin, UkRoster("TheLightWalsall"), LocalDate.of(2029, 1, 1)) shouldBe empty
  }

  it should "throw on a script that is not the miniguide: a template change is no empty programme" in {
    an[IllegalArgumentException] should be thrownBy
      GlitterfishGuideParser.parse("<html>Page not found</html>", "https://x", UkRoster("TheLightWalsall"), LocalDate.of(2026, 12, 3))
    an[IllegalArgumentException] should be thrownBy
      GlitterfishGuideParser.parse("var __gfminiguidedata = {\"Days\":[]};", "https://x", UkRoster("TheLightWalsall"), LocalDate.of(2026, 12, 3))
  }
}
