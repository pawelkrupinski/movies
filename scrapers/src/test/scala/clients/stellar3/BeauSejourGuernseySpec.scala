package clients.stellar3

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.Stellar3CinemaClient

import scala.jdk.CollectionConverters.*

/**
 * The Beau Sejour cinema (Guernsey), moved off the retired flicks.co.uk onto its own Stellar3 box office, replayed from a REAL capture
 * of the app's event search (2026-12-07; the answer's six Beau Cinema screenings, the Frossard Theatre's Elf and three theatre shows
 * of its 49 records). NEVER hits the network.
 */
class BeauSejourGuernseySpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://sogscuba.gov.gg/stellar3"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("stellar3-beau-sejour") {
    override def post(url: String, body: String, contentType: String): String = { asked.add(s"POST $url"); super.post(url, body, contentType) }
  }
  private val cinema = UkRoster("BeauSejourLeisureCentreGuernsey")
  private def client(now: String) = new Stellar3CinemaClient(http, base, "Beau Cinema", cinema, () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Beau Sejour box office" should "be one event search, never a request a film or a day" in {
    asked.asScala.toSeq shouldBe Seq(s"POST $base/stellar3_cruds/crudS3Api.php")
  }

  it should "give the cinema's films only: its theatre shows and the Frossard Theatre's Elf are not this screen" in {
    films.map(_.movie.title) shouldBe Seq("The Grinch", "Santa Claus The Movie", "The Polar Express", "National Lampoons Christmas Vacation", "Muppets Christmas Carol", "Home Alone 2: Lost in New York")
  }

  it should "give each screening's time and its own booking page" in {
    val muppets = film("Muppets Christmas Carol")
    muppets.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 9, 16, 0))
    muppets.showtimes.head.bookingUrl.value shouldBe s"$base/stellar3/#/bookShow/select/2434/2434"
  }

  it should "read a bracketed year after a title as the production year and keep the printed title as the raw one" in {
    val grinch = film("The Grinch")
    grinch.movie.releaseYear shouldBe Some(2018)
    grinch.movie.rawTitle shouldBe Some("The Grinch (2018)")
    films.filterNot(_ eq grinch).map(_.movie.releaseYear).distinct shouldBe Seq(None)
    films.map(_.movie.releaseYearUpperBound).distinct shouldBe Seq(None)
  }

  it should "give the certificate, running time, genres, synopsis and trailer of the venue's write-up" in {
    val muppets = film("Muppets Christmas Carol")
    muppets.ageRating shouldBe Some("U")
    muppets.movie.runtimeMinutes shouldBe Some(85)
    muppets.movie.genres shouldBe Seq("Holiday family", "comedy", "musical")
    muppets.synopsis.value should startWith ("Charles Dickens’ timeless Christmas story is retold with music")
    muppets.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=pNo-Q0IDJi0"
    film("National Lampoons Christmas Vacation").ageRating shouldBe Some("12")
    film("Home Alone 2: Lost in New York").movie.runtimeMinutes shouldBe Some(120)
  }

  it should "leave out the screenings before the day it is asked on and the films left with none" in {
    client("2026-12-09T10:00:00Z").fetch().map(_.movie.title) shouldBe Seq("Muppets Christmas Carol", "Home Alone 2: Lost in New York")
  }

  it should "fail on an answer that is no event search" in {
    an[IllegalArgumentException] should be thrownBy services.cinemas.uk.Stellar3CinemaParser.films("""{"error":"session"}""", "Beau Cinema", cinema, java.time.LocalDate.of(2026, 12, 7))
  }
}
