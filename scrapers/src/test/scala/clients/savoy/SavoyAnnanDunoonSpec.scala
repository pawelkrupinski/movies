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
 * Lonsdale City Cinema Annan and Studio Cinema Dunoon, moved off the retired flicks.co.uk onto Savoy Systems, replayed from REAL
 * captures (2026-12-06; scripts, styles and comments removed, the films cut to the first three each): Annan's own `WhatsOn` page
 * (one block a film, no `var Events` literal) with the two film pages its cut-short synopses lead to, and Dunoon's booking-only
 * box office (the venue's own site is studiocinema.co.uk). NEVER hits the network.
 */
class SavoyAnnanDunoonSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val annanBase  = "https://annancinema.co.uk/LonsdaleAnnan.dll/"
  private val dunoonBase = "https://studiocinema.savoysystems.co.uk/StudioCinema.dll/"
  private val today      = LocalDate.of(2026, 12, 6)

  private def read(base: String, venue: String, listing: SavoyClient.Listing): (Seq[CinemaMovie], Seq[String]) = {
    val asked = new ConcurrentLinkedQueue[String]
    val http = new FakeHttpFetch("savoy") {
      override def get(url: String): String = { asked.add(url); super.get(url) }
    }
    (new SavoyClient(http, base, UkRoster(venue), today, listing).fetch(), asked.asScala.toSeq)
  }

  private val (annan, annanAsked)   = read(annanBase, "LonsdaleCityCinemaAnnan", SavoyClient.WhatsOn)
  private val (dunoon, dunoonAsked) = read(dunoonBase, "StudioCinemaDunoon", SavoyClient.BoxOffice)

  private def titled(films: Seq[CinemaMovie], title: String) = films.find(_.movie.title == title).value

  "Annan's WhatsOn page" should "give each film once with every performance it lists, to the last day it sells" in {
    annan.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map("Disney's Hexed" -> 6, "Ebenezer" -> 4, "The Cat In The Hat" -> 6)
    annan.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 10)
    val hexed = titled(annan, "Disney's Hexed")
    hexed.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 6, 12, 0)
    hexed.showtimes.head.bookingUrl.value shouldBe
      s"${annanBase}Booking?Booking=TSelectItems.waSelectItemsPrompt.TcsWebMenuItem_0.TcsWebTab_0.TcsPerformance_12115749.TcsSection_6091225"
  }

  it should "carry the facts the page states: runtime, certificate, poster, film page, box office id and the whole synopsis" in {
    val ebenezer = titled(annan, "Ebenezer")
    ebenezer.movie.runtimeMinutes shouldBe Some(116)
    ebenezer.ageRating.value shouldBe "12A"
    ebenezer.posterUrl.value shouldBe "https://images.savoysystems.co.uk/LAN/12081860.jpg"
    ebenezer.filmUrl.value shouldBe s"${annanBase}WhatsOn?Film=12057590"
    ebenezer.externalIds shouldBe Map("savoy" -> "12057590")
    val cat = titled(annan, "The Cat In The Hat")
    cat.synopsis.value should startWith("In the wonderfully whimsical tradition of Dr. Seuss")
    cat.synopsis.value should not endWith "..."
    annanAsked should contain (s"${annanBase}WhatsOn?Film=12091364")
  }

  it should "not offer what the template does not: director, cast, year, genres, trailer" in {
    val film = titled(annan, "Disney's Hexed")
    film.director shouldBe empty
    film.cast shouldBe empty
    film.movie.releaseYear shouldBe None
    film.movie.genres shouldBe empty
    film.trailerUrl shouldBe None
  }

  "Dunoon's box office" should "read the programme from its root page alone, every date it sells" in {
    dunoonAsked shouldBe Seq(dunoonBase)
    dunoon.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map("Hexed" -> 20, "The Cat In The Hat" -> 23, "Behemoth" -> 16)
    dunoon.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2026, 12, 30)
    val hexed = titled(dunoon, "Hexed")
    hexed.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 6, 13, 30)
    hexed.showtimes.head.bookingUrl.value should include ("TcsPerformance_4256103")
  }

  it should "carry the certificate, synopsis, film page and id, and none of what the box office leaves blank: poster, runtime" in {
    val behemoth = titled(dunoon, "Behemoth")
    behemoth.ageRating.value shouldBe "15"
    behemoth.synopsis.value should startWith("Follows a musician from a family of musicians")
    behemoth.filmUrl.value should endWith ("TcsProgramme_4255709")
    behemoth.externalIds shouldBe Map("savoy" -> "4255709")
    behemoth.posterUrl shouldBe None
    behemoth.movie.runtimeMinutes shouldBe None
  }
}
