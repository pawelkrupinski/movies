package clients.kinomuzeum

import org.scalatest.matchers.should.Matchers
import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import models.{Kinomuzeum, Showtime}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.FilmDetail
import services.cinemas.pl.KinomuzeumClient

import java.time.{LocalDate, LocalDateTime}

class KinomuzeumClientSpec extends AnyFlatSpec with Matchers {

  private val today   = LocalDate.of(2026, 6, 5)
  private val client  = new KinomuzeumClient(new FakeHttpFetch("kinomuzeum"), today)
  private val results = client.fetch()
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  private def detailFor(title: String): FilmDetail =
    client.fetchFilmDetail(
      byTitle(title).filmUrl.getOrElse(fail(s"no filmUrl for $title"))
    ).getOrElse(fail(s"no detail for $title"))

  // The "Koncert i dyskusja …" listing is a live event, dropped by the mixed-in
  // OnlyMovieEventsFilter — fetch() returns films only.
  "KinomuzeumClient.fetch" should "return 15 films and 37 showtimes (the concert event is filtered)" in {
    results.size shouldBe 15
    results.flatMap(_.showtimes).size shouldBe 37
  }

  it should "assign KINOMUZEUM to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(Kinomuzeum)
  }

  it should "merge a film listed under several slugs into one title" in {
    byTitle("Ojczyzna").showtimes.size shouldBe 7
  }

  it should "carry the film page URL and listing poster on the bare fetch result" in {
    val m = byTitle("Milcząca przyjaciółka")
    m.filmUrl              shouldBe Some("https://artmuseum.pl/wydarzenia/milczaca-przyjaciolka-1")
    m.posterUrl.getOrElse("") should startWith ("https://api-sf.artmuseum.pl")
  }

  it should "enrich runtime / year / countries / director from the detail page" in {
    val d = detailFor("Milcząca przyjaciółka")
    d.runtimeMinutes shouldBe Some(147)
    d.releaseYear    shouldBe Some(2025)
    d.countries      shouldBe Seq("Niemcy", "Francja", "Węgry")
    d.director       shouldBe Seq("Ildiko Enyedi")
  }

  it should "bill a detail page's \"napisy polskie\" language line as NAP, and a Polish-language film as nothing" in {
    val formats = results.map(_.movie.title).map(detailFor).map(_.format).toSet
    formats shouldBe Set(List("NAP"), Nil)
  }

  it should "resolve section-header dates and build sklep booking URLs" in {
    byTitle("Milcząca przyjaciółka").showtimes.head shouldBe
      Showtime(
        LocalDateTime.of(2026, 6, 6, 14, 30),
        Some("https://sklep.artmuseum.pl/rezerwacja/rezerwacja/nienumerowane.html?id=21960&idt=fa5a8b1d69b04693cb728ad042e24275"),
        None, Nil
      )
  }
}

/** artmuseum.pl's December 2026 rebuild (a Next.js site): `/pl/repertuar` 308s to
 *  `/kino/strony/repertuar`, whose cards link `/kino/<slug>?term=<id>` instead of
 *  `/wydarzenia/<slug>`, and whose film page holds the synopsis in a
 *  `section.block-element.text`. Recorded 2026-12-05, when the venue had sat on the
 *  Filmweb fallback for two days with "primary returned no screenings". */
class KinomuzeumNextSiteSpec extends AnyFlatSpec with Matchers {

  private val client  = new KinomuzeumClient(new FakeHttpFetch("kinomuzeum-next-site-2026-12"), LocalDate.of(2026, 12, 5))
  private val results = client.fetch()
  private val byTitle = results.map(cm => cm.movie.title -> cm).toMap

  "KinomuzeumClient on the rebuilt site" should "read every film card of the programme" in {
    results.flatMap(_.showtimes).size should be >= 80
  }

  it should "date a card from its day header, rolling into the next year, and keep its booking URL" in {
    val showtimes = byTitle("Sekrety i kłamstwa").showtimes
    showtimes.head shouldBe Showtime(
      LocalDateTime.of(2026, 12, 17, 18, 0),
      Some("https://sklep.artmuseum.pl/rezerwacja/rezerwacja/nienumerowane.html?id=28632&idt=4fe9729b44a4fd62e317534f11153186"),
      None, Nil)
    showtimes.map(_.dateTime) should contain (LocalDateTime.of(2027, 1, 23, 13, 0))
  }

  it should "link the film page without the screening's term and read its details" in {
    val film = byTitle("Sekrety i kłamstwa")
    film.filmUrl shouldBe Some("https://artmuseum.pl/kino/sekrety-i-klamstwa")
    film.movie.runtimeMinutes shouldBe Some(142)
    val detail = client.fetchFilmDetail(film.filmUrl.get).getOrElse(fail("no detail"))
    detail.releaseYear shouldBe Some(1996)
    detail.countries shouldBe Seq("Wielka Brytania")
    detail.director shouldBe Seq("Mike Leigh")
    detail.synopsis.getOrElse("") should include ("Cynthia pracuje")
  }
}
