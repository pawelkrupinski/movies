package clients.art_kino_krosno

import models.KinoArtKino
import org.scalatest.OptionValues
import clients.tools.FakeHttpFetch
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.ArtKinoKrosnoClient

import java.time.{LocalDate, LocalDateTime}

/** Replays the recorded `artkino.rckp.krosno.pl/strona-375-repertuar.html`
 *  article for artKino (Krosno) through the client. `today` is pinned to each
 *  capture's date so the year-less page dates resolve deterministically.
 *
 *  Two captures, because the venue has published its screening lines in two
 *  different shapes and the parser has to read both:
 *   - `art-kino-krosno` (2026-08-04) — each time sits in its OWN coloured
 *     `<span>` and the anchor is sometimes buried several spans deeper, so the
 *     time is nowhere near the anchor's previous sibling.
 *   - `art-kino-krosno-plain-time-lines` (2026-06-23) — the older, flat
 *     `HH:MM - <a>TITLE</a>` line.
 *
 *  Previously scraped from Filmweb, which had silently gone empty for it. */
class ArtKinoKrosnoClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val movies =
    new ArtKinoKrosnoClient(new FakeHttpFetch("art-kino-krosno"), today = LocalDate.of(2026, 8, 4)).fetch()

  "ArtKinoKrosnoClient" should "return a non-empty, single-cinema film list" in {
    movies should not be empty
    movies.map(_.cinema).toSet shouldBe Set(KinoArtKino)
    all(movies.map(_.showtimes)) should not be empty
  }

  it should "pair every screening on the page with a time" in {
    // 34 film anchors across the 12 day headers, each with its own HH:MM.
    movies.flatMap(_.showtimes) should have size 34
  }

  it should "date the December days of a page read at New Year to the December just gone" in {
    // Captured 2027-01-02: one article from "28 grudnia" to "7 stycznia".
    val days = new ArtKinoKrosnoClient(new FakeHttpFetch("art-kino-krosno-new-year-2027"), today = LocalDate.of(2027, 1, 2)).fetch()
      .flatMap(_.showtimes).map(_.dateTime.toLocalDate)
    days.min shouldBe LocalDate.of(2026, 12, 28)
    days.max shouldBe LocalDate.of(2027, 1, 7)
    // "6 stycznia" and "7 stycznia" share one paragraph: four screenings, then three.
    days.count(_ == LocalDate.of(2027, 1, 6)) shouldBe 4
    days.count(_ == LocalDate.of(2027, 1, 7)) shouldBe 3
  }

  it should "sentence-case the ALL-CAPS titles off the repertoire" in {
    movies.map(_.movie.title) should contain allOf ("Zaproszenie", "Kronika wypadków miłosnych")
  }

  it should "read a time out of its own <span>, not just the anchor's previous sibling" in {
    val film = movies.find(_.movie.title == "Pucio").value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 8, 2, 13, 45))
  }

  it should "read the '/2D dubbing/' and '/napisy/' notes after a title as the screening's version tokens" in {
    movies.find(_.movie.title == "Pucio").value.showtimes.find(_.dateTime == LocalDateTime.of(2026, 8, 2, 13, 45)).value.format shouldBe List("2D", "DUB")
    movies.find(_.movie.title == "Ojczyzna").value.showtimes.find(_.dateTime == LocalDateTime.of(2026, 8, 5, 17, 45)).value.format shouldBe List("NAP")
  }

  it should "pin a concrete screening run" in {
    val film = movies.find(_.movie.title == "Zaproszenie").value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 8, 7, 19, 15))
    film.showtimes should have size 7
  }

  it should "still date a day whose header misspells the month" in {
    // The venue published "4 sieprnia (wtorek)" — a transposed "sierpnia".
    val film = movies.find(_.movie.title == "Dobry chłopiec").value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 8, 4, 19, 40))
  }

  it should "keep reading the older flat 'HH:MM - <a>' screening lines" in {
    val older =
      new ArtKinoKrosnoClient(new FakeHttpFetch("art-kino-krosno-plain-time-lines"),
                              today = LocalDate.of(2026, 6, 23)).fetch()

    older.map(_.movie.title) should contain allOf ("Toy story 5", "Ojczyzna")
    val film = older.find(_.movie.title == "Toy story 5").value
    film.showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 6, 26, 14, 15))
    film.showtimes should have size 17
  }
}
