package clients.imc

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.ImcCinemasClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured full-schedule pages of IMC Cinemas' own site (2026-12-04, `imc.ie/Schedule/Ballymena/` and
 * `/Banbridge/`; scripts, styles, comments, the header and the footer removed, nothing else altered). NEVER hits the network.
 */
class ImcCinemasClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at = Instant.parse("2026-12-04T10:00:00Z")

  private def read(town: String, cinema: String): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("imc") {
      override def get(url: String): String = { asked.add(url); super.get(url) }
    }
    (new ImcCinemasClient(http, s"https://imc.ie/Schedule/$town", UkRoster(cinema), () => at).fetch(), asked.asScala.toSeq)
  }

  private val (ballymena, ballymenaAsked) = read("Ballymena", "IMCCinemaBallymena")
  private val (banbridge, _)              = read("Banbridge", "IveaghMovieStudioIMCBanbridge")

  private def days(films: Seq[CinemaMovie]): Seq[LocalDate] = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted

  "an IMC venue" should "be one request: its full-schedule page, never a request a day" in {
    ballymenaAsked shouldBe Seq("https://imc.ie/Schedule/Ballymena/")
  }

  it should "cover every day the page prints, to the end of the booking window" in {
    days(ballymena).head shouldBe LocalDate.of(2026, 12, 4)
    days(ballymena).last shouldBe LocalDate.of(2026, 12, 31)
    days(banbridge).last shouldBe LocalDate.of(2026, 12, 23)
    ballymena should have size 20
  }

  it should "read each time as a booking link on its day, a film's days in order" in {
    val buddy = ballymena.find(_.movie.title == "Buddy").value
    buddy.showtimes.map(_.dateTime).take(2) shouldBe Seq(LocalDateTime.of(2026, 12, 4, 20, 45), LocalDateTime.of(2026, 12, 5, 20, 45))
    buddy.showtimes.map(_.bookingUrl.value).foreach(_ should include ("stage=tickets&perf="))
    val bookings = ballymena.flatMap(_.showtimes).map(_.bookingUrl.value)
    bookings.distinct.size shouldBe bookings.size
  }

  it should "carry every fact the card offers: runtime, release year, certificate, people, synopsis, poster and trailer" in {
    val buddy = ballymena.find(_.movie.title == "Buddy").value
    buddy.movie.runtimeMinutes shouldBe Some(96)
    buddy.movie.releaseYear shouldBe None
    buddy.movie.releaseYearUpperBound shouldBe Some(2026)
    buddy.ageRating shouldBe Some("15")
    buddy.director shouldBe Seq("Casper Kelly")
    buddy.cast shouldBe Seq("Cristin Milioti", "Delaney Quinn", "Topher Grace")
    buddy.synopsis.value should startWith ("A brave girl")
    buddy.posterUrl.value should startWith ("https://imc.ie/wp-content/uploads/posters/")
    ballymena.find(_.movie.title == "Avengers Doomsday Galactic").value.trailerUrl.value shouldBe "https://www.youtube.com/embed/irVNGjRFZGk?rel=0"
  }

  it should "never take a re-release's release date for the film's year (Elf, 2003, is released again in 2026)" in {
    val elf = ballymena.find(_.movie.title == "Elf - 2003").value
    elf.movie.releaseYear shouldBe None
    elf.movie.releaseYearUpperBound shouldBe Some(2026)
  }

  it should "carry each screening's hall and format from its classes" in {
    val buddyFirst = ballymena.find(_.movie.title == "Buddy").value.showtimes.head
    buddyFirst.room.value should startWith ("Screen ")
    val formats = ballymena.flatMap(_.showtimes).flatMap(_.format).toSet
    formats should contain ("LUXX")
  }

  it should "keep a premium screening's card as its own film, as the venue bills it" in {
    ballymena.map(_.movie.title) should contain allOf ("Avengers: Doomsday LUXX", "Focker-In-Law", "Focker-In-Law Luxx")
  }

  it should "fail the scrape on a page without its schedule shell" in {
    val shell = new FakeHttpFetch("imc") { override def get(url: String): String = "<html><body>challenge</body></html>" }
    an[IllegalArgumentException] should be thrownBy new ImcCinemasClient(shell, "https://imc.ie/Schedule/Ballymena", UkRoster("IMCCinemaBallymena"), () => at).fetch()
  }
}
