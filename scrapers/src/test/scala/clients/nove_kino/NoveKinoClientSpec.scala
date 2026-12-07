package clients.nove_kino

import org.scalatest.matchers.should.Matchers
import models.{KinoAtlantic, Showtime}
import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.FilmDetail
import services.cinemas.pl.NoveKinoClient

import java.time.LocalDateTime

class NoveKinoClientSpec extends AnyFlatSpec with Matchers {

  private val client  = new NoveKinoClient(new FakeHttpFetch("kino-atlantic"), "atlantic", KinoAtlantic)
  private val results = client.fetch()
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  private def detailFor(title: String): FilmDetail =
    client.fetchFilmDetail(
      byTitle(title).filmUrl.getOrElse(fail(s"no filmUrl for $title"))
    ).getOrElse(fail(s"no detail for $title"))

  "NoveKinoClient.fetch" should "walk the per-day pages and return 29 films / 142 showtimes" in {
    results.size shouldBe 29
    results.flatMap(_.showtimes).size shouldBe 142
  }

  it should "assign Kino Atlantic to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(KinoAtlantic)
  }

  it should "strip the presentation suffix into the showtime format and merge by clean title" in {
    results.map(_.movie.title) should contain ("Diabeł ubiera się u Prady 2")
    results.map(_.movie.title).foreach(_ should not include "- napisy")
    byTitle("Diabeł ubiera się u Prady 2").showtimes.size shouldBe 17
    byTitle("Zawodowcy").showtimes.size shouldBe 16
    byTitle("Diabeł ubiera się u Prady 2").showtimes.head shouldBe
      Showtime(
        LocalDateTime.of(2026, 6, 5, 17, 30),
        Some("https://atlantic.novekino.pl/msi/default.aspx?event_id=45780&typetran=0&ReturnLink=https://www.novekino.pl/kina/atlantic/dziekujemy.php"),
        None, List("NAP")
      )
  }

  it should "read the cast list and the YouTube trailer off the film detail page" in {
    val d = detailFor("Diabeł ubiera się u Prady 2")
    d.cast       shouldBe Seq("Meryl Streep", "Emily Blunt", "Anne Hathaway", "Stanley Tucci")
    d.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=CdoTYdt4GQE")
  }

  it should "read the director off the film page's 'Reżyseria' row, whose <dt> the page never closes" in {
    // `<dt>Reżyseria<dt><dd>David Frankel</dd>`: jsoup reads an empty second <dt> between the label and its value
    detailFor("Diabeł ubiera się u Prady 2").director shouldBe Seq("David Frankel")
  }

  it should "read the runtime off the film page's 'Czas trwania' row, and none where the page omits it" in {
    // The same film's two presentation pages: the subtitled one (id=19692) lists
    // "Czas trwania: 120 minut"; the dubbed one (id=19185) has no such row.
    client.fetchFilmDetail("https://www.novekino.pl/kina/atlantic/film.php?id=19692")
      .getOrElse(fail("no detail for id=19692")).runtimeMinutes shouldBe Some(120)
    client.fetchFilmDetail("https://www.novekino.pl/kina/atlantic/film.php?id=19185")
      .getOrElse(fail("no detail for id=19185")).runtimeMinutes shouldBe None
  }

  it should "keep every paragraph of the synopsis, not just the first" in {
    // `section.text_panel` wraps an "Opis filmu" header `<div>` followed by the
    // prose paragraphs; the old `selectFirst("section.text_panel p")` kept only
    // the FIRST `<p>`, dropping the rest of a multi-paragraph plot.
    val synopsis = detailFor("Diabeł ubiera się u Prady 2").synopsis.getOrElse(fail("no synopsis"))
    synopsis should include ("Miranda Priestly powraca!")  // first paragraph
    synopsis should include ("David Frankel")              // second paragraph (was dropped)
    synopsis should include ("\n")                          // joined with a paragraph break
    synopsis should not include ("Opis filmu")             // the panel header is dropped
  }

}
