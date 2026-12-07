package clients.crosshands

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{CrossHandsHallClient, CrossHandsHallParser}

import scala.jdk.CollectionConverters.*

/**
 * The Cross Hands Hall & Cinema, moved off the retired flicks.co.uk onto its own Squarespace films shop, replayed from a REAL capture
 * of `/store/films?format=json` (2026-12-07; the site-wide settings that no parser reads are removed). NEVER hits the network.
 */
class CrossHandsHallSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://crosshandshallandcinema.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("cross-hands-hall") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val cinema = UkRoster("CrossHandsHallCinema")
  private def client(now: String) = new CrossHandsHallClient(http, base, cinema, () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Cross Hands films shop" should "be one request, however many films and days" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/store/films?format=json")
  }

  it should "give every film once, with the days before the day it is asked on dropped" in {
    films.map(_.movie.title) shouldBe Seq("I Play Rocky", "Ebenezer", "The Hunger Games: Sunrise on the Reaping", "All About Eve", "Brief Encounter",
      "To Kill a Mockingbird", "The Ladykillers", "The African Queen", "Only Two Can Play")
    film("I Play Rocky").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 7, 19, 0), LocalDateTime.of(2026, 12, 8, 19, 0))
  }

  it should "read each day and time said in words, the minutes optional, to the end of the programme" in {
    film("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 11, 19, 0), LocalDateTime.of(2026, 12, 12, 14, 0), LocalDateTime.of(2026, 12, 14, 19, 0), LocalDateTime.of(2026, 12, 15, 19, 0))
    film("Only Two Can Play").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 6, 10, 10, 30))
  }

  it should "give the certificate, running time, synopsis, poster, film page and booking link" in {
    val ebenezer = film("Ebenezer")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.synopsis.value should startWith ("Haunted by three spirits on Christmas Eve")
    ebenezer.posterUrl.value should startWith ("https://images.squarespace-cdn.com/content/v1/69e14611168ede53dd23da16/458d1ab0-cc43-4c57-9713-fe6b64be9d5c/")
    ebenezer.filmUrl.value shouldBe s"$base/store/p/ebenezer"
    ebenezer.showtimes.flatMap(_.bookingUrl).distinct shouldBe Seq(s"$base/store/p/ebenezer")
    film("All About Eve").ageRating shouldBe Some("U")
    film("Brief Encounter").movie.runtimeMinutes shouldBe Some(86)
  }

  it should "keep no year of its own: its films print none" in {
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "leave out the days before the day it is asked on and the films left with none" in {
    val later = client("2026-12-12T10:00:00Z").fetch()
    later.map(_.movie.title) should not contain "I Play Rocky"
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 12)
  }

  it should "fail the scrape on an answer that is no store collection, and on a collection with a next page" in {
    val shell = new FakeHttpFetch("cross-hands-hall") { override def get(url: String): String = """{"collection":{}}""" }
    an[IllegalArgumentException] should be thrownBy new CrossHandsHallClient(shell, base, cinema, () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
    an[IllegalArgumentException] should be thrownBy CrossHandsHallParser.films("""{"items":[],"pagination":{"nextPage":true}}""", base, cinema, LocalDate.of(2026, 12, 7))
  }
}
