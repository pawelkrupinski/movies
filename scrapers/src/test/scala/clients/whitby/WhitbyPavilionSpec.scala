package clients.whitby

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.WhitbyPavilionClient

import scala.jdk.CollectionConverters.*

/**
 * The Whitby Pavilion's cinema, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-06): the
 * cinema archive (`/event-type/cinema/`, an event card for each film with a modal listing every screening and its Ticketmaster link;
 * cut to its cards) and the event page of each of its two films. NEVER hits the network.
 */
class WhitbyPavilionSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://whitbypavilion.co.uk"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("whitby-pavilion") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new WhitbyPavilionClient(http, base, UkRoster("PavilionCinemaWhitby"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the Whitby Pavilion's cinema archive" should "be one request and one page for each film, never one for a day" in {
    asked shouldBe Seq(s"$base/event-type/cinema/", s"$base/event/ebenezer/", s"$base/event/oasis-dont-look-back-in-anger-4/")
  }

  it should "give each film once, its certificate off its title" in {
    byTitle.keySet shouldBe Set("Ebenezer", "The Cat In The Hat")
    byTitle("Ebenezer").ageRating.value shouldBe "12A"
    byTitle("The Cat In The Hat").ageRating shouldBe None
  }

  it should "give every screening with the Ticketmaster page of its own, to the last day the archive lists" in {
    byTitle("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 13, 14, 0), LocalDateTime.of(2026, 12, 14, 14, 0), LocalDateTime.of(2026, 12, 15, 19, 0), LocalDateTime.of(2026, 12, 16, 19, 0))
    byTitle("Ebenezer").showtimes.map(_.bookingUrl.value) shouldBe Seq(
      "https://www.ticketmaster.co.uk/event/35006563A5F24BE1", "https://www.ticketmaster.co.uk/event/35006563A5F44BED",
      "https://www.ticketmaster.co.uk/event/35006563A5FC4BFE", "https://www.ticketmaster.co.uk/event/35006563A6034C18")
    byTitle("The Cat In The Hat").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 18, 17, 0), LocalDateTime.of(2026, 12, 20, 17, 0), LocalDateTime.of(2026, 12, 21, 14, 0),
      LocalDateTime.of(2026, 12, 22, 14, 0), LocalDateTime.of(2026, 12, 23, 14, 0), LocalDateTime.of(2026, 12, 24, 13, 0))
  }

  it should "read the synopsis, the full poster and the event page from the film's page" in {
    val film = byTitle("The Cat In The Hat")
    film.synopsis.value should startWith("The Cat in the Hat—an agent for the Institution of Imagination and Inspiration")
    film.posterUrl.value shouldBe "https://whitbypavilion.co.uk/wp-content/uploads/2026/11/cat-in-hat-1024x578.jpg"
    film.filmUrl.value shouldBe s"$base/event/oasis-dont-look-back-in-anger-4/"
    byTitle("Ebenezer").synopsis.value should startWith("This November, Johnny Depp is Ebenezer Scrooge.")
  }

  it should "not offer a running time, director, cast, genres, trailer or year" in {
    val film = byTitle("Ebenezer")
    film.movie.runtimeMinutes shouldBe None
    film.director shouldBe empty
    film.cast shouldBe empty
    film.movie.genres shouldBe empty
    film.trailerUrl shouldBe None
    film.movie.releaseYear shouldBe None
  }
}
