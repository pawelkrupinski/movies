package clients.kino_grunwald

import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import models.KinoGrunwald
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoGrunwaldClient

import java.time.LocalDate
import java.time.LocalDateTime

/** Replays the recorded `kino.olsztynek.com.pl/data/repertuar.json` (the feed the
 *  rebuilt site's own app reads since 2026-11-28, captured 2026-12-02) through the client. */
class OlsztynekClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val movies = new KinoGrunwaldClient(new FakeHttpFetch("kino-grunwald"), today = LocalDate.of(2026, 12, 2)).fetch()

  "KinoGrunwaldClient" should "read the published programme from the site's JSON feed" in {
    movies.map(_.cinema).toSet shouldBe Set(KinoGrunwald)
    movies.flatMap(_.showtimes) should have size 98
  }

  it should "give each film its screenings and poster" in {
    val film = movies.find(_.movie.title == "Hokus. Królestwo magii").value
    film.showtimes.map(_.dateTime) should contain allOf (LocalDateTime.of(2026, 12, 4, 15, 0), LocalDateTime.of(2026, 12, 15, 17, 0))
    film.showtimes should have size 20
    film.posterUrl shouldBe Some("https://kino.olsztynek.com.pl/images/hokus.jpg")
  }

  it should "leave out the weeks the cinema has not published yet, as its own page does" in {
    movies.map(_.movie.title) should not contain "Asteriks i Obeliks: Królestwo Nubii"
    movies.flatMap(_.showtimes).map(_.dateTime.toLocalDate).filter(d => !d.isBefore(LocalDate.of(2027, 1, 13)) && d.isBefore(LocalDate.of(2027, 1, 20))) shouldBe empty
  }

  it should "drop screenings before today" in {
    movies.flatMap(_.showtimes).map(_.dateTime.toLocalDate).filter(_.isBefore(LocalDate.of(2026, 12, 2))) shouldBe empty
  }
}
