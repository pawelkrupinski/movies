package clients.redcarpet

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.RedCarpetBartonClient

import scala.jdk.CollectionConverters.*

/**
 * The Red Carpet Cinema & Cafe Bar, Barton Marina, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures
 * (2026-12-07: the Now Booking page and the page of every id it names) with scripts, styles and form state removed. NEVER hits the network.
 */
class RedCarpetBartonSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val base  = "https://redcarpetcinema.co.uk"
  private val asked = new ConcurrentLinkedQueue[String]
  private val http  = new FakeHttpFetch("red-carpet-barton") {
    override def get(url: String): String = { asked.add(url); super.get(url) }
  }
  private def client(now: String) = new RedCarpetBartonClient(http, base, UkRoster("RedCarpetBartonMarina"), () => Instant.parse(now))
  private val films: Seq[CinemaMovie] = client("2026-12-07T10:00:00Z").fetch()
  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "The Red Carpet's scrape" should "be the Now Booking page and one request for each id it names, never one for a day" in {
    val requests = asked.asScala.toSeq
    requests.head shouldBe s"$base/FilmSearch.aspx"
    requests.tail should have size 38
    requests.tail.foreach(_ should startWith (s"$base/FilmDetail.aspx?ID="))
  }

  it should "leave out the ids that are no film: opening hours and notices have no running time" in {
    films should have size 35
    films.map(_.movie.title) should not contain "Christmas & New Year Opening Hours"
  }

  it should "give every day a film plays, to the end of the booked weeks, in the year its weekday falls in" in {
    val ebenezer = film("Ebenezer")
    ebenezer.showtimes should have size 30
    ebenezer.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 7, 12, 5)
    ebenezer.showtimes.last.dateTime shouldBe LocalDateTime.of(2027, 1, 3, 13, 25)
    ebenezer.showtimes.map(_.dateTime).distinct should have size 30
  }

  it should "link each showing's seat plan" in {
    film("Ebenezer").showtimes.head.bookingUrl.value shouldBe s"$base/ViewSeats2.aspx?ID=49111"
  }

  it should "read the certificate, running time, cast, director, synopsis and trailer" in {
    val ebenezer = film("Ebenezer")
    ebenezer.ageRating shouldBe Some("12A")
    ebenezer.movie.runtimeMinutes shouldBe Some(120)
    ebenezer.cast shouldBe Seq("Johnny Depp", "Daisy Ridley", "Sam Claflin", "Ian McKellen", "Rupert Grint")
    ebenezer.synopsis.value should startWith ("Dickens’ most famous Christmas story returns to the big screen")
    ebenezer.synopsis.value should include ("\n\nSet amid the wintry streets of Victorian London")
    ebenezer.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=l_Ozo1xUgbU"
    ebenezer.filmUrl.value shouldBe s"$base/FilmDetail.aspx?ID=3200"
  }

  it should "read a bracketed year closing a title as the production year and keep the printed title as the raw one" in {
    val elf = film("Elf")
    elf.movie.releaseYear shouldBe Some(2003)
    elf.movie.rawTitle shouldBe Some("Elf (2003)")
    film("Ebenezer").movie.releaseYear shouldBe None
    films.flatMap(_.movie.releaseYearUpperBound) shouldBe Nil
  }

  it should "leave out days before the day it is asked on" in {
    val later = client("2026-12-20T10:00:00Z").fetch()
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 20)
    later.size should be < films.size
  }
}
