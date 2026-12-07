package clients.cuddington

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.VillagePictureHouseCuddingtonClient

import scala.jdk.CollectionConverters.*

/**
 * The Village Picture House, Cuddington, moved off the retired flicks.co.uk onto the village's own cinema page, replayed from a REAL
 * capture (2026-12-07) with its scripts, styles and comments removed. NEVER hits the network.
 */
class VillagePictureHouseCuddingtonSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://cuddingtonvillage.com"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("village-picture-house-cuddington") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new VillagePictureHouseCuddingtonClient(http, base, UkRoster("VillagePictureHouseCuddington"), () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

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
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 17)
  }

  it should "fail the scrape on a page with no film articles" in {
    val shell = new FakeHttpFetch("village-picture-house-cuddington") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new VillagePictureHouseCuddingtonClient(shell, base, UkRoster("VillagePictureHouseCuddington"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
  }
}
