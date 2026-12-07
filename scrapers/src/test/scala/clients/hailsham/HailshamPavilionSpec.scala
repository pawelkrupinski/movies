package clients.hailsham

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.HailshamPavilionClient

import scala.jdk.CollectionConverters.*

/**
 * The Hailsham Pavilion, moved off the retired flicks.co.uk onto its own WordPress site (`hailshampavilion.co.uk`) and its Ticket Tailor
 * page, replayed from REAL captures (2026-12-06): the four programme pages, the page of each of its 21 screenings and the Ticket
 * Tailor `/select-date` page of each that links one, with their scripts, styles, headers and comments removed. NEVER hits the network.
 */
class HailshamPavilionSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T10:00:00Z")
  private val base = "https://hailshampavilion.co.uk"

  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("hailsham-pavilion") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: Instant = at) = new HailshamPavilionClient(http, base, UkRoster("PavilionHailsham"), () => now)
  private val films: Seq[CinemaMovie] = client().fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Hailsham Pavilion" should "read the programme a page at a time, each screening's page once and each Ticket Tailor page once" in {
    val requests = asked.asScala.toSeq
    requests.take(4) shouldBe Seq(s"$base/", s"$base/page/2/?et_blog", s"$base/page/3/?et_blog", s"$base/page/4/?et_blog")
    requests.drop(4).distinct shouldBe requests.drop(4)
    requests.count(_.startsWith(s"$base/events/")) shouldBe 21
    requests.count(_.endsWith("/select-date")) shouldBe 13
  }

  it should "keep films, event cinema and the film club, and leave out concerts, talks and pantomime" in {
    films should have size 20
    films.map(_.movie.title) should contain allOf ("Die Hard", "Ebenezer", "ANDRÉ RIEU: LET IT SNOW", "The Royal Opera TOSCA", "Film Club – The Jazz Singer (1927)")
    films.map(_.movie.title) should not contain "The Copper Family supported by Liz Overs"
    films.map(_.movie.title).filter(_.contains("Pavilion Players")) shouldBe Nil
    films.flatMap(_.showtimes) should have size 64
  }

  it should "give a run of days its every day and time from Ticket Tailor, with the booking page" in {
    val ghosts = film("Ghosts: The Possession of Button House")
    ghosts.showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 8, 14, 15), LocalDateTime.of(2026, 12, 8, 19, 30), LocalDateTime.of(2026, 12, 9, 14, 15),
      LocalDateTime.of(2026, 12, 9, 19, 30), LocalDateTime.of(2026, 12, 10, 14, 15), LocalDateTime.of(2026, 12, 10, 19, 30))
    ghosts.showtimes.flatMap(_.bookingUrl).forall(_.startsWith("https://www.tickettailor.com/checkout/view-event/id/")) shouldBe true
    ghosts.showtimes.flatMap(_.bookingUrl) should have size 6
  }

  it should "give a film on one day the day and time its page prints, when it links no Ticket Tailor page" in {
    film("Die Hard").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 7, 19, 0))
    film("Die Hard").showtimes.map(_.bookingUrl) shouldBe Seq(None)
    film("The Beetlejuice Experience").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 17, 19, 30))
  }

  it should "reach to the last screening the programme announces" in {
    films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 5, 9)
  }

  it should "take the screening's formats out of its title and join a film's two events" in {
    val hexed = film("Disney’s Hexed")
    hexed.showtimes.filter(_.format == List("Relaxed Screening")).map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 30, 10, 30))
    hexed.showtimes.count(_.format.isEmpty) should be > 5
    film("Shaun the Sheep: The Beast of Mossy Bottom").showtimes.flatMap(_.format).distinct shouldBe List("Kids 4 A Quid", "Relaxed Screening")
    film("Jurassic Park").filmUrl.value shouldBe s"$base/events/jurassic-park-16-jan/"
  }

  it should "give the film page's details" in {
    val dieHard = film("Die Hard")
    dieHard.movie.runtimeMinutes shouldBe Some(160)
    dieHard.ageRating shouldBe Some("18")
    dieHard.director shouldBe Seq("John McTiernan")
    dieHard.cast shouldBe Seq("Bruce Willis", "Alan Rickman", "Bonnie Bedelia")
    dieHard.movie.genres shouldBe Seq("Action", "Thriller")
    dieHard.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=gYWvwkXreaI"
    dieHard.posterUrl.value shouldBe s"$base/wp-content/uploads/die-hard-poster-scaled.webp"
    dieHard.synopsis.value should include ("A New York City cop tries to save his wife")
    dieHard.filmUrl.value shouldBe s"$base/events/die-hard/"
  }

  it should "keep a house note on the page out of the synopsis" in {
    film("Ghosts: The Possession of Button House").synopsis.value should startWith ("They’re not back")
    film("Ghosts: The Possession of Button House").synopsis.value should not include "PLEASE NOTE"
  }

  it should "give the year its header prints as an upper bound only, never as the release year: it may be a re-release" in {
    film("Ghosts: The Possession of Button House").movie.releaseYearUpperBound shouldBe Some(2026)
    film("Die Hard").movie.releaseYearUpperBound shouldBe None
    films.map(_.movie.releaseYear).distinct shouldBe Seq(None)
  }

  it should "leave the venue's own tags (Kids 4 A Quid, Relaxed Screening) out of the genres" in {
    film("Shaun the Sheep: The Beast of Mossy Bottom").movie.genres should contain allOf ("Animation", "Comedy")
    film("Shaun the Sheep: The Beast of Mossy Bottom").movie.genres should not contain "K4AQ"
    film("Shaun the Sheep: The Beast of Mossy Bottom").movie.genres should not contain "Relaxed Screening"
  }

  it should "leave out days before the day it is asked on" in {
    val later = client(Instant.parse("2026-12-14T10:00:00Z")).fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 14)
    later.map(_.movie.title) should not contain "Die Hard"
  }

  it should "fail the scrape on a page with no screenings" in {
    val shell = new FakeHttpFetch("hailsham-pavilion") { override def get(url: String): String = "<html><body>maintenance</body></html>" }
    an[IllegalArgumentException] should be thrownBy new HailshamPavilionClient(shell, base, UkRoster("PavilionHailsham"), () => at).fetch()
  }

  it should "read its own host and Ticket Tailor's" in {
    client().scrapeHosts shouldBe Set("hailshampavilion.co.uk", "www.tickettailor.com")
  }
}
