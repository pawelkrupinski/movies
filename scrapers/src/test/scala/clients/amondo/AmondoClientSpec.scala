package clients.amondo

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import clients.tools.{FakeHttpFetch, FixtureFile}
import models.{KinoAmondo, Showtime}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.FilmDetail
import services.cinemas.pl.AmondoClient

import java.time.LocalDateTime

class AmondoClientSpec extends AnyFlatSpec with Matchers with _root_.clients.tools.ResultsAndDetailsByTitle[AmondoClient] {

  protected val client  = new AmondoClient(new FakeHttpFetch("kino-amondo"))
  protected val results = client.fetch()

  "AmondoClient.fetch" should "return 29 films and 32 showtimes" in {
    results.size shouldBe 29
    results.flatMap(_.showtimes).size shouldBe 32
  }

  it should "assign Kino Amondo to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(KinoAmondo)
  }

  it should "take genre from the listing and runtime/year/countries/director from the detail page" in {
    val m = byTitle("Aftersun")
    m.movie.genres         shouldBe Seq("Dramat")
    val d = detailFor("Aftersun")
    d.runtimeMinutes shouldBe Some(98)
    d.releaseYear    shouldBe Some(2022)
    d.countries      shouldBe Seq("Wielka Brytania", "USA")
    m.posterUrl.getOrElse("") should startWith ("https://kinoamondo.pl")
    d.synopsis.getOrElse("").length should be > 20
  }

  it should "read each poster's full-size original, not the listing's small WordPress copy" in {
    results.flatMap(_.posterUrl).filter(models.ResizedPoster.isSmall) shouldBe empty
  }

  it should "carry the room and booking URL on each showtime" in {
    byTitle("Aftersun").showtimes.head shouldBe
      Showtime(
        LocalDateTime.of(2026, 6, 5, 18, 15),
        Some("https://biletomat.pl/embeddables/repertoire?organizerId=1772&showId=30561"),
        Some("Sala II"), Nil
      )
  }

  // Regression: the "KUP BILET" booking anchor sits next to (or inside) the
  // plot block; it must not prefix the synopsis.
  it should "keep the KUP BILET booking prefix out of synopses" in {
    val synopses = results.flatMap(_.filmUrl).flatMap(client.fetchFilmDetail).flatMap(_.synopsis)
    synopses.exists(_.contains("Julie wkrótce kończy trzydzieści lat")) shouldBe true // prose preserved
    synopses.foreach(_ should not include "KUP BILET")
  }

  // Amondo writes the label in caps on some pages, and Java's `(?i)` folds ASCII
  // only — so `REŻYSERIA` never matched the lowercase `reżyseria` the stripper was
  // given, and the label rode into the value. Prod stored the director of
  // "Płomienie" as "REŻYSERIA Lee Chang-dong", which then read as a director
  // disagreement and masked the real finding underneath: Płomienie is the Polish
  // title of Lee Chang-dong's "Burning", and the row had resolved to Ryszard
  // Czekała's 1977 film of the same name.
  it should "strip an UPPERCASE label whose diacritic ASCII case-folding cannot match" in {
    val html =
      """<html><body><ul class="movie-info">
        |<li>REŻYSERIA Lee Chang-dong</li>
        |<li>CZAS TRWANIA 148 min</li>
        |</ul></body></html>""".stripMargin
    val detail = AmondoClient.parseDetail(html)
    detail.director       shouldBe Seq("Lee Chang-dong")
    detail.runtimeMinutes shouldBe Some(148)
  }

  it should "read the certificate badge and the venobox trailer link of a film page" in {
    val detail = AmondoClient.parseDetail(FixtureFile.read("test/resources/fixtures/kino-amondo/kinoamondo.pl/movies/aftersun"))
    detail.ageRating shouldBe Some("15")
    detail.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=wOCwr17kDfk")
  }

  private def recordedDetail(slug: String): FilmDetail = AmondoClient.parseDetail(
    FixtureFile.read(s"test/resources/fixtures/amondo-detail/$slug"))

  // Recorded 2026-09-25 (Record scrape fixtures 36181020153). Amondo's page for "Miłość,
  // śmierć i dojrzewanie w Camp Miasma" carries Jane Schoenbrun's film in its header, but its
  // "Szczegóły" block is another film's — Paolo Cognetti's "Kwiat ośmiu gór", Italy/Belgium
  // 2024, 80 min. Read as this film's, that crew walked TMDB to Cognetti's "Fiore mio", and
  // the Klub Filmowy Urania screening of Camp Miasma was served as it.
  it should "not take a details block that describes another film than the page's own header" in {
    val detail = recordedDetail("milosc-smierc-i-dojrzewanie-w-camp-miasma")
    detail.director       shouldBe empty
    detail.releaseYear    shouldBe None
    detail.runtimeMinutes shouldBe None
    detail.synopsis.getOrElse("") should not include "Cognetti"
  }

  it should "still take the details block when it describes the header's film" in {
    val detail = recordedDetail("oslo-31-sierpnia")
    detail.director should not be empty
    detail.releaseYear shouldBe defined
  }

  it should "group its film details under its own name" in {
    client.detailGroup shouldBe "amondo"
  }

  "AmondoClient.roomAndTime" should "split a showtime's text into the room before its last comma and the clock after it" in {
    AmondoClient.roomAndTime("Sala II, 20:00") shouldBe ((Some("Sala II"), Some("20:00")))
    AmondoClient.roomAndTime("Sala A, Sala B, 20:00") shouldBe ((Some("Sala A, Sala B"), Some("20:00")))
  }

  it should "give no room when the text is the clock alone, and no clock when it is blank" in {
    AmondoClient.roomAndTime("20:00") shouldBe ((None, Some("20:00")))
    AmondoClient.roomAndTime(" , ") shouldBe ((None, None))
  }

  "AmondoClient.absoluteUrl" should "keep an absolute URL, give a protocol-relative one the scheme, and join a path to the host" in {
    AmondoClient.absoluteUrl("https://cdn.example/a.jpg", "https://kinoamondo.pl") shouldBe "https://cdn.example/a.jpg"
    AmondoClient.absoluteUrl("//cdn.example/a.jpg", "https://kinoamondo.pl") shouldBe "https://cdn.example/a.jpg"
    AmondoClient.absoluteUrl("/wp/a.jpg", "https://kinoamondo.pl") shouldBe "https://kinoamondo.pl/wp/a.jpg"
    AmondoClient.absoluteUrl("wp/a.jpg", "https://kinoamondo.pl") shouldBe "https://kinoamondo.pl/wp/a.jpg"
  }
}
