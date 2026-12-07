package clients.glitterfish

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{GlitterfishGuideClient, GlitterfishGuideParser}
import tools.HttpFetch

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured Glitterfish pages (2026-12-03; whole films removed, nothing else altered): the miniguide scripts
 * and the listings that name what the venue sells beyond them, of The Light Walsall (`walsall.thelight.co.uk`: the
 * miniguide, `/cinema/comingsoon`, the pages of The Hunger Games and The Nightmare Before Christmas) and Parkway Louth
 * (`louth.parkwaycinemas.co.uk`: the miniguide, `/film/`, `/film/coming-soon/`), the two shapes the platform prints a day
 * in. NEVER hits the network.
 */
class GlitterfishGuideClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at       = Instant.parse("2026-12-03T10:00:00Z")
  private val fixtures = new FakeHttpFetch("glitterfish")

  private def client(origin: String, venue: String, http: HttpFetch = fixtures) =
    new GlitterfishGuideClient(http, origin, UkRoster(venue), () => at, http)

  private val walsall = client("https://walsall.thelight.co.uk", "TheLightWalsall").fetch()
  private val louth   = client("https://louth.parkwaycinemas.co.uk", "ParkwayCinemaLouth").fetch()

  private def requestsOf(origin: String, venue: String): (Seq[models.CinemaMovie], Seq[String]) = {
    val asked    = new ConcurrentLinkedQueue[String]
    val counting = new FakeHttpFetch("glitterfish") { override def get(url: String): String = { asked.add(url); super.get(url) } }
    (client(origin, venue, counting).fetch(), asked.asScala.toSeq)
  }

  "The Light's site" should "read the miniguide, the coming-soon listing and the page of each miniguide film the listing leaves out" in {
    val (films, asked) = requestsOf("https://walsall.thelight.co.uk/", "TheLightWalsall")
    asked.map(_.stripPrefix("https://walsall.thelight.co.uk")) shouldBe Seq(
      "/resource/services/miniguide/data.ashx", "/cinema/comingsoon",
      "/the-hunger-games-sunrise-on-the-reaping", "/the-nightmare-before-christmas")
    films should have size 8
    films.flatMap(_.showtimes) should have size 51
    val hunger = films.find(_.movie.title.startsWith("The Hunger Games")).value
    hunger.showtimes.map(_.dateTime.toLocalDate).distinct should have size 8
    hunger.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 3, 18, 40)
    films.find(_.movie.title == "Elf").value.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 11, 19, 30))
  }

  it should "cover the screenings the miniguide's window ends before: an advance-sale event, a late date of a film in the window" in {
    val swan = walsall.find(_.movie.title == "RBO Cinema Season 2026-27: Swan Lake").value
    swan.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 4, 22, 19, 15), LocalDateTime.of(2027, 4, 25, 14, 0))
    swan.filmUrl.value shouldBe "https://walsall.thelight.co.uk/rbo-cinema-season-202627-swan-lake"
    swan.movie.runtimeMinutes shouldBe Some(205)
    swan.ageRating shouldBe None
    walsall.find(_.movie.title == "The Nightmare Before Christmas").value.showtimes.map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 24)
    walsall.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 4, 25)
  }

  it should "list a screening once, whichever of the pages names it" in {
    val elf = walsall.find(_.movie.title == "Elf").value
    elf.showtimes should have size 1
    walsall.flatMap(_.showtimes).map(s => (s.dateTime, s.bookingUrl)).distinct should have size walsall.flatMap(_.showtimes).size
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

  "Parkway's site" should "read the miniguide and its two film listings, three requests" in {
    val (_, asked) = requestsOf("https://louth.parkwaycinemas.co.uk", "ParkwayCinemaLouth")
    asked.map(_.stripPrefix("https://louth.parkwaycinemas.co.uk")) shouldBe Seq("/resource/services/miniguide/data.ashx", "/film/", "/film/coming-soon/")
  }

  it should "cover the dates and the advance-sale events past the miniguide's week" in {
    val focker = louth.find(_.movie.title.startsWith("Focker")).value
    focker.showtimes.map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 10)
    louth.find(_.movie.title.contains("Swan Lake")).value.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 4, 22, 19, 15))
    louth.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 4, 22)
  }

  it should "read each day's sessions out of its format groups, with the ticket page it names" in {
    louth should have size 11
    louth.flatMap(_.showtimes) should have size 52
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
