package clients.veezisessions

import java.time.{Instant, LocalDateTime}

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.VeeziSessionsClient

/**
 * The Palace Cinema (Douglas, Isle of Man) and Curzon Sea Containers (the Mondrian, London), moved off the retired flicks.co.uk
 * onto Veezi's sessions pages, replayed from REAL captures (2026-12-06; scripts, styles, comments and the by-date panel removed,
 * nothing else altered). NEVER hits the network.
 */
class VeeziIsleOfManCurzonSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val at          = Instant.parse("2026-12-06T09:00:00Z")
  private val origin      = "https://ticketing.eu.veezi.com"
  private val palaceToken = "njvxyxv49n49mrr4xgetqrpfrw"
  private val curzonToken = "2nCgk/HqU0+U8Yyr8O2GXA=="

  private def read(token: String, venue: String): Seq[CinemaMovie] =
    new VeeziSessionsClient(new FakeHttpFetch("veezi-sessions"), origin, token, UkRoster(venue), () => at).fetch()

  private val palace = read(palaceToken, "PalaceCinemasIsleOfMan")
  private val curzon = read(curzonToken, "CurzonCinemaSeaContainersMondrian")

  private def titled(films: Seq[CinemaMovie], title: String) = films.find(_.movie.title == title).value

  "the Palace page" should "give each film once with every session it lists, to the last day it sells" in {
    palace.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map(
      "The Cat in the Hat" -> 3, "Disney's Hexed" -> 6, "Ebenezer" -> 1, "Focker-in-Law" -> 5, "Violent Night 2" -> 3, "Avengers: Doomsday" -> 7)
    palace.flatMap(_.showtimes).map(_.dateTime).max shouldBe LocalDateTime.of(2026, 12, 24, 11, 0)
    val hat = titled(palace, "The Cat in the Hat")
    hat.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 6, 14, 30)
    hat.showtimes.head.bookingUrl.value shouldBe s"$origin/purchase/11491?siteToken=$palaceToken"
  }

  it should "carry the facts the page states: certificate, synopsis and poster, and a session not yet on sale has no link" in {
    val ebenezer = titled(palace, "Ebenezer")
    ebenezer.ageRating.value shouldBe "12A"
    ebenezer.synopsis.value should startWith("This November, Johnny Depp is Ebenezer Scrooge.")
    ebenezer.posterUrl.value shouldBe s"$origin/Media/Poster?siteToken=$palaceToken&code=0000001887"
    titled(palace, "Avengers: Doomsday").showtimes.head.bookingUrl shouldBe None
    titled(palace, "Avengers: Doomsday").showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 18, 19, 0)
  }

  "the Curzon Sea Containers page" should "give each film once with its sessions, the site token read off Veezi's own spelling" in {
    curzon.map(f => f.movie.title -> f.showtimes.size).toMap shouldBe Map(
      "You Can See Everything" -> 6, "I See Buildings Fall Like Lightning" -> 5, "Wild Horse Nine" -> 2, "Dune: Part Three" -> 17, "Werwulf" -> 5)
    curzon.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe java.time.LocalDate.of(2027, 1, 3)
    val buildings = titled(curzon, "I See Buildings Fall Like Lightning")
    buildings.ageRating.value shouldBe "15"
    buildings.synopsis.value should startWith("Childhood friends Patrick, Shiv, Rian, Oli, and Conor played together")
    buildings.showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 11, 18, 0)
    buildings.showtimes.head.bookingUrl.value should startWith (s"$origin/purchase/20659?siteToken=")
  }

  "both pages" should "not offer runtime, director, cast, genre, year or trailer" in {
    (palace ++ curzon).foreach { film =>
      film.movie.runtimeMinutes shouldBe None
      film.movie.releaseYear shouldBe None
      film.movie.genres shouldBe empty
      film.director shouldBe empty
      film.cast shouldBe empty
      film.trailerUrl shouldBe None
    }
  }
}
