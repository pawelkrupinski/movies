package clients.savoy

import java.time.{LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SavoyClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured `WhatsOn` pages (2026-12-05; scripts, styles and comments removed, the films cut to the three each
 * below) of the Savoy venues whose template renders one block per film instead of a `var Events` literal: Cannock's
 * Electric Palace, Kinema in the Woods (Woodhall Spa) and Movie Starr (Canvey Island), plus the film pages the cut-short
 * synopses lead to. NEVER hits the network.
 */
class SavoyFilmBlocksSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val cannockBase = "https://cannockcinema.co.uk/ElectricPalaceCannock.dll/"
  private val kinemaBase  = "https://thekinemainthewoods.co.uk/KinemaInTheWoods.dll/"
  private val starrBase   = "https://moviestarr.co.uk/MovieStarr.dll/"
  private val today       = LocalDate.of(2026, 12, 5)

  private def read(base: String, venue: String, on: LocalDate = today, rewrite: String => String = identity): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http  = new FakeHttpFetch("savoy") {
      override def get(url: String): String = { asked.add(url); rewrite(super.get(url)) }
    }
    (new SavoyClient(http, base, UkRoster(venue), on).fetch(), asked.asScala.toSeq)
  }

  private val (cannock, cannockAsked) = read(cannockBase, "CannockCinema")
  private val (kinema, kinemaAsked)   = read(kinemaBase, "KinemaInTheWoods")
  private val (starr, starrAsked)     = read(starrBase, "MovieStarrCanveyIsland")

  private def titled(films: Seq[CinemaMovie], title: String) = films.find(_.movie.title == title).value

  "a Savoy venue whose WhatsOn page has no Events literal" should "give each film once with every performance the page lists" in {
    cannock.map(_.movie.title).toSet shouldBe Set("The Cat in the Hat", "Hexed", "Ebenezer")
    cannock.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map("The Cat in the Hat" -> 7, "Hexed" -> 5, "Ebenezer" -> 2)
    kinema.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map("CBeebies Panto: Treasure Island" -> 1, "Hexed" -> 9, "Focker-In-Law" -> 12)
    starr.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map("Ebenezer" -> 13, "Hexed" -> 15, "Focker-in-Law" -> 14)
    cannock.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 10)
  }

  it should "read each performance's time and booking link, the year coming from the film's first day" in {
    val hat = titled(cannock, "The Cat in the Hat")
    hat.showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 5, 14, 0), LocalDateTime.of(2026, 12, 5, 16, 45), LocalDateTime.of(2026, 12, 6, 12, 0),
      LocalDateTime.of(2026, 12, 6, 15, 0), LocalDateTime.of(2026, 12, 8, 17, 15), LocalDateTime.of(2026, 12, 9, 17, 15),
      LocalDateTime.of(2026, 12, 10, 17, 15))
    hat.showtimes.head.bookingUrl.value shouldBe
      s"${cannockBase}Booking?Booking=TSelectItems.waSelectItemsPrompt.TcsWebMenuItem_0.TcsWebTab_0.TcsPerformance_10414364.TcsSection_5565239"
  }

  it should "carry the facts the page states: runtime, certificate, poster, page and the box office's id" in {
    val hat = titled(cannock, "The Cat in the Hat")
    hat.movie.runtimeMinutes shouldBe Some(108)
    hat.ageRating shouldBe Some("U")
    hat.posterUrl shouldBe Some("https://images.savoysystems.co.uk/EPC/10414341.jpg")
    hat.filmUrl shouldBe Some(s"${cannockBase}WhatsOn?Film=10414343")
    hat.externalIds shouldBe Map("savoy" -> "10414343")
    titled(cannock, "Hexed").ageRating shouldBe Some("PG")
    titled(cannock, "Ebenezer").ageRating shouldBe Some("12A")
  }

  it should "read the whole synopsis off the film's page where the listing cuts it short, and only there" in {
    val hat = titled(cannock, "The Cat in the Hat")
    hat.synopsis.value should (startWith("Assigned his toughest mission yet") and not endWith "...")
    hat.synopsis.value.length should be > 220
    // Kinema's CBeebies panto is listed whole: its page is never asked for.
    titled(kinema, "CBeebies Panto: Treasure Island").synopsis.value should startWith("Featuring a cinema exclusive song")
    kinemaAsked should not contain s"${kinemaBase}WhatsOn?Film=41640017"
    kinemaAsked should contain (s"${kinemaBase}WhatsOn?Film=42301390")
    cannockAsked should have size 4
    cannockAsked.head shouldBe s"${cannockBase}WhatsOn"
    starrAsked should have size 4
  }

  it should "list no performance that is already over, nor a printed day that fell on another weekday last year" in {
    val (later, _) = read(cannockBase, "CannockCinema", on = LocalDate.of(2026, 12, 8))
    later.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map("The Cat in the Hat" -> 3, "Hexed" -> 3)
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 12, 8)
    // read in February, "Sat 5 Dec" would be 2027's, a Sunday: the page is stale, and nothing is listed
    read(cannockBase, "CannockCinema", on = LocalDate.of(2027, 2, 10))._1 shouldBe empty
  }

  it should "not offer what the template does not: director, cast, year, genres, trailer" in {
    val film = titled(cannock, "The Cat in the Hat")
    film.director shouldBe empty
    film.cast shouldBe empty
    film.movie.releaseYear shouldBe None
    film.movie.genres shouldBe empty
    film.trailerUrl shouldBe None
  }
}
