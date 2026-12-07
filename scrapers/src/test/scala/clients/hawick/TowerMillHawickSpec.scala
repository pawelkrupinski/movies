package clients.hawick

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.DigiticketsCinemaClient

import scala.jdk.CollectionConverters.*

/**
 * Tower Mill, Heart of Hawick, moved off the retired flicks.co.uk onto Live Borders' own Digitickets portal, replayed from REAL captures
 * (2026-12-07): the Films category's page and the nine event pages it links, with their styles and scripts removed. NEVER hits the network.
 */
class TowerMillHawickSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base     = "https://liveborders.digitickets.co.uk"
  private val category = "/category/62476?branches.branchID=3567"
  private val asked    = new ConcurrentLinkedQueue[String]
  private val http     = new FakeHttpFetch("tower-mill-hawick") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private val cinema = UkRoster("TowerMillHeartOfHawick")
  private def client(now: String) = new DigiticketsCinemaClient(http, base, category, cinema, () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Live Borders portal" should "be the category's page and one page an event, under the branch it was asked for" in {
    asked.asScala.toSeq.sorted shouldBe (Seq(s"$base$category") ++ Seq(83996, 83998, 84005, 84006, 84020, 84022, 84023, 84026, 84708).map(id => s"$base/event-tickets/$id?catID=62476&branches.branchID=3567")).sorted
  }

  it should "give every film with a day still to come, each with every day and time of its write-up" in {
    films.map(_.movie.title).sorted shouldBe Seq("Ebenezer", "Festive Fivers: Die Hard", "Festive Fivers: Gremlins", "Festive Fivers: Love Actually", "Forgotten Island", "Hexed", "Onwards and Sideways", "The Cat in the Hat", "Wild Horse Nine")
    film("Onwards and Sideways").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 9, 19, 0), LocalDateTime.of(2026, 12, 10, 19, 0))
    film("Ebenezer").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 11, 14, 0), LocalDateTime.of(2026, 12, 11, 19, 0), LocalDateTime.of(2026, 12, 12, 14, 0), LocalDateTime.of(2026, 12, 17, 19, 0))
    film("Forgotten Island").showtimes should have size 5
    film("Hexed").showtimes.map(_.dateTime).last shouldBe LocalDateTime.of(2027, 1, 5, 13, 0)
    film("Ebenezer").showtimes.head.bookingUrl.value shouldBe s"$base/event-tickets/83998?catID=62476&branches.branchID=3567"
  }

  it should "give the certificate, running time, cast, synopsis, poster and event page the write-up and the page carry" in {
    val ebenezer = film("Ebenezer")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.cast shouldBe Seq("Johnny Depp", "Daisy Ridley", "Sam Claflin")
    ebenezer.synopsis.value should startWith ("A thrilling ghost story set in Dickens' London")
    ebenezer.posterUrl.value should startWith ("https://app.digitickets.co.uk/userfiles/eventcats/image-")
    ebenezer.filmUrl.value shouldBe s"$base/event-tickets/83998?catID=62476&branches.branchID=3567"
    film("The Cat in the Hat").ageRating shouldBe Some("PG")
    film("Hexed").synopsis.value should startWith ("An awkward teen and her Type-A mother")
  }

  it should "read a bracketed year after a title as the production year, and a run's opening day only as an upper bound" in {
    val loveActually = film("Festive Fivers: Love Actually")
    loveActually.movie.releaseYear shouldBe Some(2003)
    loveActually.movie.rawTitle shouldBe Some("Festive Fivers: Love Actually (2003)")
    film("Festive Fivers: Gremlins").movie.releaseYear shouldBe Some(1984)
    films.filterNot(_.movie.rawTitle.isDefined).map(_.movie.releaseYear).distinct shouldBe Seq(None)
    film("Ebenezer").movie.releaseYearUpperBound shouldBe Some(2026)
    film("Hexed").movie.releaseYearUpperBound shouldBe Some(2027)
  }

  it should "leave out the days before the day it is asked on and the films left with none" in {
    val later = client("2026-12-18T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 18)
    later.map(_.movie.title) should not contain "Onwards and Sideways"
    later.map(_.movie.title) should contain ("Festive Fivers: Die Hard")
  }

  it should "fail on an event page with no title" in {
    an[IllegalArgumentException] should be thrownBy services.cinemas.uk.DigiticketsCinemaParser.event("<html>maintenance</html>", base, cinema, LocalDate.of(2026, 12, 7))
  }
}
