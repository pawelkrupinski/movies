package clients.drayton

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.FestivalDraytonClient

import scala.jdk.CollectionConverters.*

/**
 * The Festival Drayton Centre moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-07: the cinema page
 * and each film it links) with scripts, styles and comments removed. NEVER hits the network.
 */
class FestivalDraytonSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://www.festivaldraytoncentre.com"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("festival-drayton") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new FestivalDraytonClient(http, base, UkRoster("FestivalDraytonCentre"), () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Festival Drayton Centre's scrape" should "be the cinema page and one request for each film it links, never one for a day" in {
    val requests = asked.asScala.toSeq
    requests.head shouldBe s"$base/whatson/cinema/"
    requests.tail should have size 12
    requests.tail should contain (s"$base/whatson/cinema/cinemaFeature.php?EBENEZER-601")
  }

  it should "give every film once with each performance's day (the year its weekday falls in) and time" in {
    films should have size 12
    film("EBENEZER").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 21, 18, 0), LocalDateTime.of(2026, 12, 23, 18, 0), LocalDateTime.of(2026, 12, 29, 14, 30))
    film("HEXED").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 2, 16, 10, 30))
    film("Frozen: Sing-Along").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 24, 10, 0))
  }

  it should "take the certificate out of the title" in {
    film("EBENEZER").ageRating shouldBe Some("12A")
    film("HEXED").ageRating shouldBe Some("PG")
    film("BEHEMOTH!").ageRating shouldBe Some("18")
    film("Arthur Christmas").ageRating shouldBe Some("U")
  }

  it should "read the cast, synopsis, poster, trailer and booking link" in {
    val ebenezer = film("EBENEZER")
    ebenezer.cast shouldBe Seq("Johnny Depp", "Rupert Grint", "Andrea Riseborough")
    ebenezer.synopsis.value should include ("Ebenezer follows a cold-hearted Victorian businessman")
    ebenezer.posterUrl.value shouldBe s"$base/_cmsb/uploads/ebenezer969.jpg"
    ebenezer.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=l_Ozo1xUgbU"
    ebenezer.showtimes.flatMap(_.bookingUrl).distinct shouldBe Seq("https://uk.web.patrontools.com/_FestivalDraytonCentre/Productions/WR/Performances")
  }

  it should "not carry the running time: the page's includes the adverts" in {
    films.map(_.movie.runtimeMinutes).distinct shouldBe Seq(None)
  }

  it should "carry no production year: the pages print none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out a film whose last day is before the day it is asked on" in {
    val later = client("2026-12-22T10:00:00Z").fetch()
    later.map(_.movie.title) should not contain "Arthur Christmas"
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 23)
  }
}
