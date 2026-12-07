package clients.lanntair

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.AnLanntairStornowayClient

import scala.jdk.CollectionConverters.*

/**
 * An Lanntair, Stornoway, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-07: the On Screen
 * category page and each event it links) with scripts, styles and comments removed. NEVER hits the network.
 */
class AnLanntairStornowaySpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://lanntair.com"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("an-lanntair-stornoway") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new AnLanntairStornowayClient(http, base, UkRoster("AnLanntairArtsCentreStornowayIsleOfLewis"), () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "An Lanntair's scrape" should "be the category page and one request for each event it links, never one for a day" in {
    val requests = asked.asScala.toSeq
    requests.head shouldBe s"$base/events/category/onscreen/"
    requests.tail should have size 14
    requests.tail.foreach(_ should startWith (s"$base/events/event/"))
  }

  it should "read a performance's own day (the year its weekday falls in) and time" in {
    film("Hexed").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 29, 14, 0), LocalDateTime.of(2026, 12, 30, 15, 0), LocalDateTime.of(2026, 12, 31, 12, 0),
      LocalDateTime.of(2027, 1, 8, 17, 0), LocalDateTime.of(2027, 1, 9, 13, 0))
    film("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 22, 20, 0), LocalDateTime.of(2026, 12, 23, 18, 0))
  }

  it should "give a time-only performance the one day of its date line" in {
    film("Clayface").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 17, 19, 0))
  }

  it should "link every performance to the venue's ticket page and keep a note as the format" in {
    film("Ebenezer").showtimes.flatMap(_.bookingUrl).distinct shouldBe Seq("https://tickets.lanntair.com/Sales/Categories/cinema/ebenezer")
    film("Godzilla Minus Zero").showtimes.flatMap(_.format).distinct shouldBe Seq("Japanese with subtitles")
  }

  it should "read the certificate, running time, synopsis, director, poster and trailer" in {
    val ebenezer = film("Ebenezer")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.synopsis.value shouldBe "Miserly businessman Ebenezer Scrooge faces his past, present and future as he fights for a second chance at redemption."
    ebenezer.director shouldBe Seq("Ti West")
    ebenezer.posterUrl.value shouldBe "https://lanntair.com/wp-content/uploads/2026/10/Ebenezer-WEB-image.jpg"
    ebenezer.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=D-n-lqKVr78"
    ebenezer.filmUrl.value shouldBe s"$base/events/event/ebenezer/"
    film("Clayface").ageRating shouldBe Some("18")
  }

  it should "carry no production year: the pages print none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out a film whose last day is before the day it is asked on" in {
    val later = client("2026-12-30T10:00:00Z").fetch()
    later.map(_.movie.title) should not contain "Clayface"
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 30)
  }
}
