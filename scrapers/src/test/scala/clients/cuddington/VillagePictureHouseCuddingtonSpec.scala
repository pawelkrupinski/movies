package clients.cuddington

import clients.tools.ListedFilms.*
import java.time.{Instant, LocalDate, LocalDateTime}

import clients.tools.{AskedHttpFetch, FakeHttpFetch}
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{VillagePictureHouseCuddingtonClient, VillagePictureHouseCuddingtonParser}

import scala.jdk.CollectionConverters.*

/**
 * The Village Picture House, Cuddington, moved off the retired flicks.co.uk onto the village's own cinema page, replayed from a REAL
 * capture (2026-12-07) with its scripts, styles and comments removed. NEVER hits the network.
 */
class VillagePictureHouseCuddingtonSpec extends AnyFlatSpec with Matchers with OptionValues with org.scalatest.LoneElement with _root_.clients.tools.FilmsByTitle {

  private val base  = "https://cuddingtonvillage.com"
  private val http  = new AskedHttpFetch("village-picture-house-cuddington")
  private val asked = http.asked
  private def client(now: String) = new VillagePictureHouseCuddingtonClient(http, base, UkRoster("VillagePictureHouseCuddington"), () => Instant.parse(now))
  protected val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()

  "The Village Picture House's page" should "be one request, however many films" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/cinema")
  }

  it should "give every announced film once with its day, in the year its weekday falls in" in {
    films.map(_.movie.title) should contain allOf ("Midwinter Break", "500 Miles", "The Grinch", "Hay Fever", "Sense And Sensibility")
    film("Midwinter Break").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 10, 20, 0))
    film("The Grinch").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 18, 14, 0))
    film("Hay Fever").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 14, 19, 0))
  }

  it should "link each showing to the film's own ticket page" in {
    film("Midwinter Break").showtimes.flatMap(_.bookingUrl) shouldBe Seq(s"$base/book-tickets.php?articleid=4177")
  }

  it should "read the year, certificate and running time of the meta line" in {
    val midwinter = film("Midwinter Break")
    midwinter.movie.releaseYear shouldBe Some(2026)
    midwinter.ageRating shouldBe Some("12A")
    midwinter.movie.runtimeMinutes shouldBe Some(88)
    film("The Grinch").movie.releaseYear shouldBe Some(2022)
    film("The Grinch").ageRating shouldBe Some("U")
  }

  it should "read the cast, directors, synopsis, poster and trailer" in {
    val grinch = film("The Grinch")
    grinch.director shouldBe Seq("Peter Candeland", "Yarrow Cheney")
    grinch.cast.take(2) shouldBe Seq("Benedict Cumberbatch", "Angela Lansbury")
    val midwinter = film("Midwinter Break")
    midwinter.director shouldBe Seq("Polly Findlay")
    midwinter.cast shouldBe Seq("Lesley Manville", "Ciarán Hinds", "Niamh Cusack")
    midwinter.synopsis.value should startWith ("Gerry and Stella Gilmore")
    midwinter.synopsis.value should not include "Doors open"
    midwinter.synopsis.value should not include "★"
    midwinter.posterUrl.value shouldBe s"$base/page-content/graphics/large/473d83234a88bd47270b4bf05e73bfdc.jpg"
    midwinter.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=CbyNeGn3ZCE"
  }

  it should "read a live broadcast with no year, cast or director line, its first paragraph the synopsis" in {
    val hayFever = film("Hay Fever")
    hayFever.movie.releaseYear shouldBe None
    hayFever.movie.runtimeMinutes shouldBe Some(126)
    hayFever.director shouldBe Nil
    hayFever.synopsis.value should startWith ("Emmy and Tony winner Christine Baranski")
  }

  it should "carry no upper bound: the page prints no release date" in {
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out a day before the day it is asked on" in {
    val later = client("2026-12-14T10:00:00Z").fetch()
    later.map(_.movie.title) should not contain "Midwinter Break"
    later.firstDay shouldBe LocalDate.of(2026, 12, 17)
  }

  it should "fail the scrape on a page with no film articles" in {
    val shell = new FakeHttpFetch("village-picture-house-cuddington") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    (the[IllegalArgumentException] thrownBy new VillagePictureHouseCuddingtonClient(shell, base, UkRoster("VillagePictureHouseCuddington"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch())
      .getMessage should include (s"$base/view-page has no film articles")
  }

  it should "keep every synopsis paragraph, a blank line between them" in {
    film("Midwinter Break").synopsis.value should include ("add some adventure.\n\nBut from underneath the surface")
  }

  // The article's own shapes the capture never shows: two days in one paragraph split by a line break, a meta line broken over two lines,
  // a director on the first line (no cast line before it), and the doors and content notes with no review stars to end the synopsis first.
  private val oddArticle =
    """<table><tr><td><h1>Odd</h1><div class="articlebody">
      <p>Thursday 10th December&nbsp;&nbsp; 8.00 pm<br />Friday 11th December&nbsp;&nbsp; 8.00 pm</p>
      <p>2026&nbsp; Cert. 12A<br />88 min.</p><p>Director: Cy Dee</p><p>Synopsis one.</p><p>Synopsis two.</p>
      <p>Doors open 7.30 pm</p><p>Contains strong language</p></div><a href="book-tickets.php?articleid=1" id="bookings">Book</a></td></tr></table>"""

  it should "read days split by a line break, a meta line over two lines and a director with no cast before it, ending the synopsis before the notes" in {
    val odd = VillagePictureHouseCuddingtonParser.films(oddArticle, base, UkRoster("VillagePictureHouseCuddington"), LocalDate.of(2026, 12, 7)).loneElement
    odd.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 10, 20, 0), LocalDateTime.of(2026, 12, 11, 20, 0))
    odd.movie.releaseYear shouldBe Some(2026)
    odd.ageRating shouldBe Some("12A")
    odd.movie.runtimeMinutes shouldBe Some(88)
    odd.director shouldBe Seq("Cy Dee")
    odd.cast shouldBe Nil
    odd.synopsis.value shouldBe "Synopsis one.\n\nSynopsis two."
  }
}
