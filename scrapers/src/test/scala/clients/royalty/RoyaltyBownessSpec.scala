package clients.royalty

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.RoyaltyBownessClient

import scala.jdk.CollectionConverters.*

/**
 * The Royalty, Bowness-on-Windermere, moved off the retired flicks.co.uk onto its own films page, replayed from a REAL capture
 * (2026-12-07) with its scripts, styles and comments removed. NEVER hits the network.
 */
class RoyaltyBownessSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://www.theroyaltybowness.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("royalty-bowness") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new RoyaltyBownessClient(http, base, UkRoster("RoyaltyBownessOnWindemere"), () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Royalty's films page" should "be one request, however many films and days" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/films/")
  }

  it should "give every film once with every day it shows" in {
    films.map(_.movie.title) should contain allOf ("HEXED", "Ebenezer", "The Polar Express", "ELF", "Home Alone", "Die Hard")
    films.map(_.movie.title).distinct should have size films.size
    films.flatMap(_.showtimes) should have size 29
    films.flatMap(_.showtimes).map(_.dateTime).min shouldBe LocalDateTime.of(2026, 12, 7, 19, 30)
    films.flatMap(_.showtimes).map(_.dateTime).max shouldBe LocalDateTime.of(2026, 12, 31, 14, 0)
  }

  it should "read each showing's day (its year printed) and 24-hour time" in {
    film("HEXED").showtimes.map(_.dateTime).take(3) shouldBe Seq(LocalDateTime.of(2026, 12, 7, 19, 30), LocalDateTime.of(2026, 12, 8, 17, 0), LocalDateTime.of(2026, 12, 8, 19, 30))
    film("Ebenezer").showtimes.map(_.dateTime).take(2) shouldBe Seq(LocalDateTime.of(2026, 12, 15, 19, 0), LocalDateTime.of(2026, 12, 16, 19, 0))
  }

  it should "read the certificate off the badge, the running time, the people and the trailer" in {
    val hexed = film("HEXED")
    hexed.ageRating shouldBe Some("PG")
    hexed.movie.runtimeMinutes shouldBe Some(109)
    hexed.director shouldBe Seq("Fawn Veerasunthorn", "Jason Hand", "Josie Trinidad")
    hexed.cast.take(3) shouldBe Seq("Hailee Steinfeld", "Rashida Jones", "Stephen Fry")
    hexed.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=KXO21xZdUaM"
    hexed.synopsis.value should startWith ("In Walt Disney Animation Studios'")
    film("Ebenezer").ageRating shouldBe Some("12A")
  }

  it should "give the poster and the film's block on the page as its link" in {
    film("Ebenezer").posterUrl.value should startWith (s"$base/wp-content/uploads/2026/11/")
    film("Ebenezer").filmUrl.value shouldBe s"$base/films/#ebenezer"
  }

  it should "read a year in brackets after the title the synopsis opens with, and no other" in {
    film("Home Alone").movie.releaseYear shouldBe Some(1990)
    film("HEXED").movie.releaseYear shouldBe None
    films.flatMap(_.movie.releaseYearUpperBound).distinct shouldBe Nil
  }

  it should "leave out days before the day it is asked on" in {
    val later = client("2026-12-20T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 20)
    later.map(_.movie.title) should not contain "HEXED"
  }

  it should "fail the scrape on a page with no film blocks" in {
    val shell = new FakeHttpFetch("royalty-bowness") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new RoyaltyBownessClient(shell, base, UkRoster("RoyaltyBownessOnWindemere"), () => Instant.parse("2026-12-07T10:00:00Z")).fetch()
  }
}
