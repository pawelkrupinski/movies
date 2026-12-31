package clients.kino_kozienice

import java.time.{LocalDate, LocalDateTime}

import clients.tools.FakeHttpFetch
import models.{CinemaMovie, KinoKozienickiDomKultury}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoKozieniceClient

/** The Kozienicki Dom Kultury's cinema, replayed from its own site's REAL programme and one film's page (captured 2026-12-30,
 *  scripts removed), on a day its ticket portal listed nothing. */
class KinoKozieniceClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val client = new KinoKozieniceClient(new FakeHttpFetch("kino-kozienice"), KinoKozienickiDomKultury, LocalDate.of(2026, 12, 30))
  private lazy val films: Seq[CinemaMovie] = client.fetch()
  private def film(title: String) = films.find(_.movie.title == title).value

  "The Kozienice programme" should "list every screening of every day it prints" in {
    films.map(_.movie.title).toSet shouldBe Set("Jumanji: Wielka ucieczka", "Ebenezer Scrooge. Opowieść wigilijna", "Camino dla opornych",
      "Przez ścianę", "Diuna: Część trzecia", "Między słowami", "Notting Hill")
    films.flatMap(_.showtimes) should have size 21
  }

  it should "place its yearless days in the year they are coming in" in {
    film("Ebenezer Scrooge. Opowieść wigilijna").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 12, 30, 14, 10))
    film("Notting Hill").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2027, 2, 14, 17, 0))
  }

  it should "badge each screening with its own version and link its day on the ticket portal" in {
    val today = film("Jumanji: Wielka ucieczka").showtimes.take(2)
    today.map(_.format) shouldBe Seq(List("2D", "DUB"), List("2D", "NAP"))
    today.flatMap(_.bookingUrl).distinct shouldBe Seq("https://bilety.dkkozienice.pl/msi/mvc/pl?sort=Flow&date=2026-12-30&datestart=0")
  }

  it should "give the minutes, countries, year, genres and minimum age it prints beside a film" in {
    val lost = film("Między słowami")
    lost.movie.runtimeMinutes.value shouldBe 103
    lost.movie.countries shouldBe Seq("Japonia", "USA")
    lost.movie.releaseYear.value shouldBe 2003
    lost.movie.genres shouldBe Seq("Komedia", "Dramat")
    lost.ageRating.value shouldBe "12+"
  }

  "A film's line of facts" should "state only the minutes when it prints no year to tell a country from a genre" in {
    val yearless = new FakeHttpFetch("kino-kozienice") { override def get(url: String): String = super.get(url).replace("USA, 2003, ", "USA, ") }
    val lost = new KinoKozieniceClient(yearless, KinoKozienickiDomKultury, LocalDate.of(2026, 12, 30)).fetch().find(_.movie.title == "Między słowami").value
    lost.movie.runtimeMinutes.value shouldBe 103
    lost.movie.releaseYear shouldBe None
    lost.movie.countries shouldBe Nil
    lost.movie.genres shouldBe Nil
  }

  it should "still list a film whose screening prints no line of facts" in {
    val bare = new FakeHttpFetch("kino-kozienice") { override def get(url: String): String = super.get(url).replace("span class=\"dopisek\"", "span class=\"other\"") }
    val lost = new KinoKozieniceClient(bare, KinoKozienickiDomKultury, LocalDate.of(2026, 12, 30)).fetch().find(_.movie.title == "Między słowami").value
    lost.movie.runtimeMinutes shouldBe None
    lost.movie.releaseYear shouldBe None
  }

  "A film's own page" should "give its director, cast, synopsis, poster and trailer" in {
    val detail = client.fetchFilmDetail(film("Camino dla opornych").filmUrl.value).value
    detail.director shouldBe Seq("Yann Samuell")
    detail.cast shouldBe Seq("Alexandra Lamy", "Julien Le Berre", "Eric Métayer")
    detail.synopsis.value should startWith("Francuska komedia z sercem i humorem")
    detail.posterUrl.value shouldBe "https://www.kinokozienice.pl/plakaty/665.jpg"
    detail.trailerUrl.value shouldBe "https://www.youtube.com/watch?v=fZS6UPrn88c"
  }

  "A page without the site's programme heading" should "fail the scrape" in {
    val maintenance = new FakeHttpFetch("kino-kozienice") { override def get(url: String): String = "<html><body>przerwa techniczna</body></html>" }
    an[IllegalArgumentException] should be thrownBy new KinoKozieniceClient(maintenance, KinoKozienickiDomKultury, LocalDate.of(2026, 12, 30)).fetch()
  }
}
