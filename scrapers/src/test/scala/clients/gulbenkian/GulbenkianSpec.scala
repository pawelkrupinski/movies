package clients.gulbenkian

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.GulbenkianClient

import scala.jdk.CollectionConverters.*

/**
 * The Gulbenkian, Canterbury, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-06): the
 * theme's what's-on fragment (`wp-admin/admin-ajax.php?action=whatson_loop_handler`, which answers the WHOLE programme in one
 * request, 119 events; cut to five films, a live show and a festival) and the five film pages. NEVER hits the network.
 */
class GulbenkianSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://thegulbenkian.co.uk"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("gulbenkian") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new GulbenkianClient(http, base, UkRoster("GulbenkianTheatre"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the Gulbenkian's what's-on fragment" should "be one request for the whole programme and one page for each film, never one for a day" in {
    asked.head shouldBe s"$base/wp-admin/admin-ajax.php?action=whatson_loop_handler"
    asked.tail.toSet shouldBe Set("family-film-the-muppet-christmas-carol-4", "you-can-see-everything", "prima-facie", "rbo-live-the-nutcracker-2",
      "your-mother-your-mother-your-mother").map(slug => s"$base/events/$slug/")
    asked should have size 6
  }

  it should "keep the events labelled Film only, never a live show or a festival, and drop the 'Family Film:' prefix of a title" in {
    byTitle.keySet shouldBe Set("The Muppet Christmas Carol", "You Can See Everything", "Prima Facie", "RBO Live: The Nutcracker", "Your Mother Your Mother Your Mother")
  }

  it should "give every screening with the ticket page of its own" in {
    byTitle("You Can See Everything").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 6, 19, 0), LocalDateTime.of(2026, 12, 9, 19, 0))
    byTitle("You Can See Everything").showtimes.map(_.bookingUrl.value) shouldBe Seq("https://basket.thegulbenkian.co.uk/24706/24707", "https://basket.thegulbenkian.co.uk/24706/24708")
    byTitle("Your Mother Your Mother Your Mother").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 13, 19, 0), LocalDateTime.of(2026, 12, 17, 19, 0))
    byTitle("The Muppet Christmas Carol").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 6, 15, 0))
  }

  it should "carry the certificate and running time of the card, none for a broadcast that states no certificate" in {
    byTitle("You Can See Everything").ageRating.value shouldBe "15"
    byTitle("You Can See Everything").movie.runtimeMinutes shouldBe Some(174)
    byTitle("The Muppet Christmas Carol").ageRating.value shouldBe "U"
    byTitle("The Muppet Christmas Carol").movie.runtimeMinutes shouldBe Some(88)
    byTitle("RBO Live: The Nutcracker").ageRating shouldBe None
    byTitle("RBO Live: The Nutcracker").movie.runtimeMinutes shouldBe Some(140)
  }

  it should "read from each film's page the whole synopsis, the director, the trailer, the poster and the page itself" in {
    val film = byTitle("You Can See Everything")
    film.synopsis.value should startWith("Thirty-four days before she’s sent to prison")
    film.synopsis.value should include("From boundary-pushing directors Nathan Fielder and Lance Oppenheim comes You Can See Everything.")
    film.synopsis.value should not include "captioned screening"
    film.director shouldBe Seq("Nathan Fielder", "Lance Oppenheim")
    film.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=HvW_N5p1q44"
    film.posterUrl.value should startWith("https://thegulbenkian.co.uk/wp-content/uploads/2026/10/")
    film.filmUrl.value shouldBe s"$base/events/you-can-see-everything/"
  }

  it should "read the card's summary and the page's paragraphs once, a summary that opens the first paragraph not twice" in {
    byTitle("Prima Facie").synopsis.value.split("A young, ambitious trial lawyer") should have size 2
    byTitle("Prima Facie").synopsis.value should not include "captioned screening"
    byTitle("The Muppet Christmas Carol").director shouldBe Seq("Brian Henson")
    byTitle("RBO Live: The Nutcracker").director shouldBe empty
    byTitle("RBO Live: The Nutcracker").trailerUrl shouldBe None
  }

  it should "not offer a year, cast or genres" in {
    byTitle("Prima Facie").movie.releaseYear shouldBe None
    byTitle("Prima Facie").cast shouldBe empty
    byTitle("Prima Facie").movie.genres shouldBe empty
  }
}
