package clients.saffron

import java.time.{Instant, LocalDate, LocalDateTime}
import java.util.concurrent.ConcurrentLinkedQueue

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SaffronScreenClient

import scala.jdk.CollectionConverters.*

/**
 * Replays REAL captured answers of Saffron Screen's WordPress REST API (2026-12-04): the screening collection's two pages
 * whole (100 and 21 screenings, past ones included) and the film collection's films that have a screening on sale (30 of
 * its 127, one short page). NEVER hits the network.
 */
class SaffronScreenClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val origin = "https://saffronscreen.com"
  private val asked  = new ConcurrentLinkedQueue[String]
  // The fixture tree names a collection's page `<collection>/page-N` where the API says `<collection>?per_page=100&page=N&_fields=…`.
  private val http   = new FakeHttpFetch("saffron") {
    override def get(url: String): String = { asked.add(url); super.get(url.replaceAll("""\?.*page=(\d+).*""", "/page-$1")) }
  }
  private val films: Seq[CinemaMovie] = new SaffronScreenClient(http, origin, UkRoster("SaffronScreen"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()

  private def film(title: String): CinemaMovie = films.find(_.movie.title == title).value

  "Saffron Screen" should "read each collection a page at a time, a short page being the last, never a film or a day alone" in {
    asked.asScala.toSeq.map(_.replaceAll("""\&_fields=.*""", "")) shouldBe Seq(
      s"$origin/wp-json/wp/v2/screening?per_page=100&page=1", s"$origin/wp-json/wp/v2/screening?per_page=100&page=2", s"$origin/wp-json/wp/v2/film?per_page=100&page=1")
  }

  it should "list every screening on sale to the end of the programme and none already past" in {
    films should have size 30
    val days = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate)
    days.min should be >= LocalDate.of(2026, 12, 4)
    days.max shouldBe LocalDate.of(2027, 6, 6)
    films.flatMap(_.showtimes) should have size 41
  }

  it should "give each screening its Veezi booking link" in {
    val bola = film("La Bola Negra")
    bola.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 1, 2, 10, 0))
    bola.showtimes.head.bookingUrl.value shouldBe "https://ticketing.eu.veezi.com/purchase/5156?siteToken=xeedt0a30ajs3a2r1gwqdkd4kr"
  }

  it should "carry the film's year, runtime, people, certificate, synopsis, poster, trailer and page" in {
    val bola = film("La Bola Negra")
    bola.movie.releaseYear shouldBe Some(2026)
    bola.movie.runtimeMinutes shouldBe Some(159)
    bola.director shouldBe Seq("Javier Ambrossi", "Javier Calvo")
    bola.cast shouldBe Seq("Guitarricadelafuente", "Lorenzo Zurzolo", "Javier Butler")
    bola.ageRating shouldBe Some("15")
    bola.synopsis.value should startWith ("LA BOLA NEGRA tells the story of three men")
    bola.posterUrl.value should endWith ("EN-US_LaBolaNegra_Teaser-Statue_4x5_RGB_UK.jpg")
    bola.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=Yn-UxPIwTsU"
    bola.filmUrl.value shouldBe "https://saffronscreen.com/film/la-bola-negra/"
  }

  it should "read a certificate sent as a lower-case word, a title's entities and a synopsis' markup" in {
    val muppets = films.find(_.movie.title.startsWith("The Muppet Christmas Carol")).value
    muppets.ageRating shouldBe Some("U")
    muppets.movie.title should include ("– Christmas Classics Season all tickets £8!")
    muppets.synopsis.value should not include "<p"
    muppets.cast should contain ("Michael Caine")
  }

  it should "fail the scrape on an empty collection" in {
    val shell = new FakeHttpFetch("saffron") { override def get(url: String): String = "[]" }
    an[IllegalArgumentException] should be thrownBy new SaffronScreenClient(shell, origin, UkRoster("SaffronScreen"), () => Instant.parse("2026-12-04T10:00:00Z")).fetch()
  }

  it should "stop a collection at a short page or at the page bound, never before" in {
    import services.cinemas.uk.SaffronScreenClient.{isLast, MaxPages, PageSize}
    isLast(PageSize, 1) shouldBe false
    isLast(PageSize - 1, 1) shouldBe true
    isLast(PageSize, MaxPages) shouldBe true
  }
}
