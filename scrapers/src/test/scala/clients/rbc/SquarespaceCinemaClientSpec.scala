package clients.rbc

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SquarespaceCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Replays a REAL captured answer of the Robert Burns Centre Film Theatre's Squarespace events collection (2026-12-04, `/all-listings?format=json`),
 * trimmed to ten of its 35 upcoming events and, of each, the fields the reader uses (the page blocks cut to the one script that names
 * the TicketSource shop). NEVER hits the network.
 */
class SquarespaceCinemaClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://rbcfilmtheatre.co.uk"
  private val asked  = new ConcurrentLinkedQueue[String]
  private val http   = new FakeHttpFetch("rbc") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val films: Seq[CinemaMovie] = new SquarespaceCinemaClient(http, origin, "/all-listings", UkRoster("RobertBurnsCentreFilmTheatre"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Robert Burns Centre" should "read the whole programme off one request" in {
    asked.asScala.toSeq shouldBe Seq(s"$origin/all-listings?format=json")
  }

  it should "clean the venue's decoration off a title and read the certificate it carried" in {
    films.map(_.movie.title) should contain theSameElementsAs Seq("André Rieu’s 2026 Christmas Concert: Let it Snow", "When the Night Falls", "Ebenezer", "Wild Horse Nine", "Disney’s Hexed",
      "The Royal Ballet The Nutcracker (Encore)", "Andy Goldsworthy…in conversation with…Andrew Graham-Dixon", "Stick Man & Tabby McTat")
    film("André Rieu’s 2026 Christmas Concert: Let it Snow").ageRating shouldBe Some("PG")
    film("When the Night Falls").ageRating shouldBe Some("15")
    film("The Royal Ballet The Nutcracker (Encore)").ageRating shouldBe None
    film("Wild Horse Nine").movie.rawTitle shouldBe Some("Wild Horse Nine (15) | Monday Night Film Club")
  }

  it should "list each event as a showing, a film's events as one film, and leave out a school screening" in {
    film("Wild Horse Nine").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 7, 19, 0), LocalDateTime.of(2026, 12, 8, 19, 30))
    film("Disney’s Hexed").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 12, 12, 15))
    film("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 5, 19, 15))
  }

  it should "carry the TicketSource shop as the booking link, the genres of the tags, the synopsis, poster and page" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes.head.bookingUrl.value should startWith ("https://www.ticketsource.co.uk/ticketshop/")
    ebenezer.movie.genres shouldBe Seq("Drama")
    film("Disney’s Hexed").movie.genres shouldBe Seq("Family", "Animation")
    ebenezer.synopsis should not be empty
    ebenezer.posterUrl.value should startWith ("https://images.squarespace-cdn.com/")
    ebenezer.filmUrl.value shouldBe s"$origin/all-listings/ebenezer-dec"
  }

  it should "fail the scrape on an answer that is no events collection" in {
    val shell = new FakeHttpFetch("rbc") { override def get(url: String): String = """{"items":[]}""" }
    an[IllegalArgumentException] should be thrownBy new SquarespaceCinemaClient(shell, origin, "/all-listings", UkRoster("RobertBurnsCentreFilmTheatre"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }
}
