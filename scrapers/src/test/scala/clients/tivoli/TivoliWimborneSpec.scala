package clients.tivoli

import java.time.{Instant, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.UkRoster
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.{TivoliWimborneClient, TivoliWimborneParser}

import scala.jdk.CollectionConverters.*

/**
 * The Tivoli Theatre, Wimborne, moved off the retired flicks.co.uk onto its own site, replayed from REAL captures (2026-12-06): the
 * "Film & Satellite" category page (nine upcoming events as schema.org Event JSON-LD, which the site's page 2 and 3 repeat; cut to five)
 * and the event page of each. The venue types a film's screenings as free text ("Monday 11th, Tuesday 12th & Wednesday 13th January
 * 7.30pm / Matinee Tuesday 12th January 2.30pm"), read against the event's own first and last day. NEVER hits the network.
 */
class TivoliWimborneSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at   = Instant.parse("2026-12-06T09:00:00Z")
  private val base = "https://www.tivoliwimborne.co.uk"

  private val (films, asked) = {
    val log  = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("tivoli-wimborne") {
      override def get(url: String): String = { log.add(url); super.get(url) }
    }
    (new TivoliWimborneClient(http, base, UkRoster("TivoliTheatreWimborne"), () => at).fetch(), log.asScala.toSeq)
  }
  private val byTitle = films.map(f => f.movie.title -> f).toMap

  "the Tivoli's film category" should "be one request and one page for each event, never one for a day" in {
    asked shouldBe s"$base/event-category/film-satellite/" +: Seq("i-play-rocky", "wild-horse-nine", "hay-fever-nt-recorded-screening", "ink", "banff-2027-red").map(slug => s"$base/events/$slug/")
  }

  it should "give each event once under its name less the certificate in brackets" in {
    byTitle.keySet shouldBe Set("I Play Rocky", "Wild Horse Nine", "Ink", "Hay Fever – National Theatre Recorded Screening", "Banff Mountain Film Festival World Tour 2027 RED PROGRAMME")
  }

  it should "read the screenings the venue types, an evening line and a matinee line, against the event's days" in {
    byTitle("I Play Rocky").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2027, 1, 8, 19, 30), LocalDateTime.of(2027, 1, 9, 19, 30), LocalDateTime.of(2027, 1, 13, 14, 30))
    byTitle("Wild Horse Nine").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2027, 1, 11, 19, 30), LocalDateTime.of(2027, 1, 12, 14, 30), LocalDateTime.of(2027, 1, 12, 19, 30), LocalDateTime.of(2027, 1, 13, 19, 30))
  }

  it should "place a matinee whose month the venue mistyped on the event's own day: Wednesday the 17th, in an event running to 17 February" in {
    byTitle("Ink").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2027, 2, 15, 19, 30), LocalDateTime.of(2027, 2, 16, 19, 30), LocalDateTime.of(2027, 2, 17, 13, 30))
  }

  it should "give a single-night event its one screening, as the event dates it" in {
    byTitle("Hay Fever – National Theatre Recorded Screening").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 19, 19, 30))
    byTitle("Banff Mountain Film Festival World Tour 2027 RED PROGRAMME").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 4, 16, 20, 30))
  }

  it should "book every screening on the event's ticket page" in {
    byTitle("I Play Rocky").showtimes.map(_.bookingUrl.value).distinct shouldBe Seq("https://mpv.tickets.com/schedule/?agency=TIVV_MPV&orgid=55015#event=i%20play%20rocky")
  }

  it should "carry the certificate (a provisional one as none), the running time and the cast" in {
    byTitle("I Play Rocky").ageRating.value shouldBe "12A"
    byTitle("I Play Rocky").movie.runtimeMinutes shouldBe Some(128)
    byTitle("I Play Rocky").cast shouldBe Seq("Anthony Ippolito", "AnnaSophia Robb", "P.J. Byrne", "Toby Kebbell", "Tracy Letts")
    byTitle("Wild Horse Nine").ageRating.value shouldBe "15"
    byTitle("Wild Horse Nine").movie.runtimeMinutes shouldBe Some(117)
    byTitle("Hay Fever – National Theatre Recorded Screening").ageRating shouldBe None
    byTitle("Banff Mountain Film Festival World Tour 2027 RED PROGRAMME").ageRating.value shouldBe "12A"
  }

  it should "carry the synopsis without the tickets, notes and credits, the trailer, the poster and the event page" in {
    val rocky = byTitle("I Play Rocky")
    rocky.synopsis.value shouldBe "In this biographical drama, struggling actor Sylvester Stallone has a once-in-a-lifetime opportunity to sell his script for ROCKY but risks it all for a chance to play the lead."
    rocky.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=V_g_Ut0jO-0"
    rocky.posterUrl.value shouldBe "https://www.tivoliwimborne.co.uk/wp-content/uploads/2026/11/I-Play-Rocky-film-poster.png"
    rocky.filmUrl.value shouldBe s"$base/events/i-play-rocky/"
    byTitle("Ink").synopsis.value should startWith("An explosive cinematic rollercoaster")
    byTitle("Ink").synopsis.value should not include "Starring"
    byTitle("Hay Fever – National Theatre Recorded Screening").synopsis.value should include("Filmed live from the West End")
    byTitle("Hay Fever – National Theatre Recorded Screening").synopsis.value should not include "Cert 12a"
  }

  it should "read a recorded play's director, and offer no director, year or genres for a film" in {
    byTitle("Hay Fever – National Theatre Recorded Screening").director shouldBe Seq("Emily Burns")
    byTitle("Hay Fever – National Theatre Recorded Screening").trailerUrl shouldBe None
    byTitle("I Play Rocky").director shouldBe empty
    byTitle("I Play Rocky").movie.releaseYear shouldBe None
    byTitle("I Play Rocky").movie.genres shouldBe empty
  }

  // Shapes the captured events never show, built from the page's own markup.
  private val cinema = UkRoster("TivoliTheatreWimborne")
  private val today  = java.time.LocalDate.of(2026, 12, 6)
  private def eventOf(name: String) =
    TivoliWimborneParser.Event(name, s"$base/events/odd/", None, LocalDateTime.of(2027, 1, 8, 19, 30), java.time.LocalDate.of(2027, 1, 10))
  private def pageOf(divs: String*) = s"""<div class="mec-single-event-description">${divs.map(d => s"<div>$d</div>").mkString}</div>"""

  "an event page" should "keep a line that only looks like a screening, and drop notes, credits, the title and a bare running time" in {
    val odd = TivoliWimborneParser.film(eventOf("Odd"), pageOf(
      "Friday 8th at 7.30pm", "Saturday 9 doors open", "Film starts 8pm sharp", "Starring Ann Lee, Bo Ray (95 mins)",
      "Directed by Cy Dee", "odd", "(95 mins)", "First line.", "Second line."), cinema, today).value
    odd.synopsis.value shouldBe "Saturday 9 doors open\nFilm starts 8pm sharp\nFirst line.\nSecond line."
    odd.cast shouldBe Seq("Ann Lee", "Bo Ray")
    odd.movie.runtimeMinutes shouldBe Some(95)
    odd.director shouldBe Seq("Cy Dee")
    odd.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 8, 19, 30))
  }

  it should "offer no running time of zero minutes" in {
    TivoliWimborneParser.film(eventOf("Odd"), pageOf("Starring Ann Lee", "(0 mins)"), cinema, today).value.movie.runtimeMinutes shouldBe None
  }

  it should "screen on the event's first day when the typed weekday and day of the month name no day of it, keeping that line" in {
    val odd = TivoliWimborneParser.film(eventOf("Odd"), pageOf("Saturday 10 at 7.30pm", "Body."), cinema, today).value
    odd.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 8, 19, 30))
    odd.synopsis.value shouldBe "Saturday 10 at 7.30pm\nBody."
  }

  "the category page" should "accept an event whose start is exactly the 19 characters of a local date-time" in {
    val page = """<script type="application/ld+json">{"@context":"https://schema.org","@type":"Event","name":"Odd","url":"https://x.test/e/","startDate":"2027-01-08T19:30:00","endDate":"2027-01-09"}</script>"""
    TivoliWimborneParser.events(page).map(_.first) shouldBe Seq(LocalDateTime.of(2027, 1, 8, 19, 30))
  }
}
