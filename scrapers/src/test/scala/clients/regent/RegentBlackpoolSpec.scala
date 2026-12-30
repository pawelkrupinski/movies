package clients.regent

import java.time.{Instant, LocalDateTime}

import clients.tools.{AskedHttpFetch, FakeHttpFetch}
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.RegentBlackpoolClient

import scala.jdk.CollectionConverters.*

/**
 * The Regent, Blackpool, moved off the retired flicks.co.uk onto its own cinema page, replayed from a REAL capture (2026-12-06) with
 * its scripts, styles, headers and comments removed. NEVER hits the network.
 */
class RegentBlackpoolSpec extends AnyFlatSpec with Matchers with OptionValues with _root_.clients.tools.FilmsByTitle {

  private val base  = "https://theregentblackpool.co.uk"
  private val http  = new AskedHttpFetch("regent-blackpool")
  private val asked = http.asked
  private def client(now: String) = new RegentBlackpoolClient(http, base, UkRoster("RegentBlackpool"), () => Instant.parse(now))
  protected val films: Seq[CinemaMovie] = client("2026-12-06T10:00:00Z").fetch()

  "The Regent's cinema page" should "be one request" in {
    asked.asScala.toSeq shouldBe Seq(s"$base/cinema")
  }

  it should "give each film card once, and leave out the meal deals and the advertising" in {
    films.map(_.movie.title) shouldBe Seq("Elf", "National Lampoons Christmas Vacation", "Paddington", "The Muppets Christmas Carol")
  }

  it should "give the printed day and the time the film starts, not the doors" in {
    film("The Muppets Christmas Carol").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 11, 19, 30))
    film("Elf").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 23, 19, 30))
  }

  it should "trust the printed day and time over the booking link's, where they differ" in {
    film("National Lampoons Christmas Vacation").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 18, 19, 30))
    film("National Lampoons Christmas Vacation").showtimes.flatMap(_.bookingUrl) shouldBe Seq("https://www.ticketsource.com/the-regent/national-lampoons-christmas-vacation-at-the-regent-cinema/2026-12-19/19:30/t-plyoljn")
    film("Paddington").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 27, 18, 0))
  }

  it should "link each screening to its TicketSource page, never fetching it" in {
    film("Elf").showtimes.flatMap(_.bookingUrl) shouldBe Seq("https://www.ticketsource.com/the-regent/elf-at-the-regent-cinema/2026-12-23/19:30/t-rzajqlm")
    asked.asScala.toSeq.filter(_.contains("ticketsource")) shouldBe Nil
  }

  it should "give the synopsis, and the year, director and star its text names" in {
    val elf = film("Elf")
    elf.synopsis.value should startWith ("Elf is a 2003 American Christmas comedy film")
    elf.movie.releaseYear shouldBe Some(2003)
    elf.director shouldBe Seq("Jon Favreau")
    elf.cast shouldBe Seq("Will Ferrell")
    film("The Muppets Christmas Carol").movie.releaseYear shouldBe Some(1992)
    film("The Muppets Christmas Carol").director shouldBe Seq("Brian Henson")
    film("Paddington").synopsis.value should startWith ("Looking for an evening of family fun?")
    film("National Lampoons Christmas Vacation").movie.releaseYear shouldBe None
    film("National Lampoons Christmas Vacation").director shouldBe Nil
  }

  it should "carry no certificate, running time or poster: the page prints none (its pictures are a banner)" in {
    films.flatMap(_.ageRating) shouldBe Nil
    films.flatMap(_.movie.runtimeMinutes) shouldBe Nil
    films.flatMap(_.posterUrl) shouldBe Nil
  }

  it should "leave out days before the day it is asked on" in {
    client("2026-12-20T10:00:00Z").fetch().map(_.movie.title) shouldBe Seq("Elf", "Paddington")
  }

  it should "be an empty programme once the film cards are down and only the meal deals and the advertising are left" in {
    val between = new FakeHttpFetch("regent-blackpool-between-programmes") // the real page of 2026-12-30, three days after its last film
    new RegentBlackpoolClient(between, base, UkRoster("RegentBlackpool"), () => Instant.parse("2026-12-30T10:00:00Z")).fetch() shouldBe Nil
  }

  it should "fail the scrape on a page with no cards at all" in {
    val shell = new FakeHttpFetch("regent-blackpool") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new RegentBlackpoolClient(shell, base, UkRoster("RegentBlackpool"), () => Instant.parse("2026-12-06T10:00:00Z")).fetch()
  }

  it should "name its own page as its source" in {
    client("2026-12-06T10:00:00Z").sourceUrl.value shouldBe s"$base/"
  }
}
