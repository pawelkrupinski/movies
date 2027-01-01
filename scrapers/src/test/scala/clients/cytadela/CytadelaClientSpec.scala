package clients.cytadela

import org.scalatest.matchers.should.Matchers
import clients.tools.{ConstantHttpFetch, FakeHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import models.{KinoCytadela, Showtime}
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.CytadelaClient

import java.time.LocalDateTime

class CytadelaClientSpec extends AnyFlatSpec with Matchers with _root_.clients.tools.ResultsByTitle {

  private val client  = new CytadelaClient(new FakeHttpFetch("kino-cytadela"))
  protected val results = client.fetch()

  "CytadelaClient.fetch" should "return 9 films and 10 showtimes from /repertuar" in {
    results.size shouldBe 9
    results.flatMap(_.showtimes).size shouldBe 10
  }

  it should "assign Kino Cytadela to every entry" in {
    results.map(_.cinema).toSet shouldBe Set(KinoCytadela)
  }

  it should "read genre/year/runtime off the listing and date off the day header" in {
    val m = byTitle("Pucio")
    m.movie.runtimeMinutes shouldBe Some(45)
    m.movie.releaseYear    shouldBe Some(2026)
    m.movie.genres         shouldBe Seq("Animacja")
    m.director             shouldBe Seq("Marta Stróżycka")
    m.showtimes.head shouldBe
      Showtime(LocalDateTime.of(2026, 6, 6, 11, 0), Some("https://sklep.muzhp.pl/rezerwacja/rezerwacja/numerowane.html?id=17404&idt=98dd73275f980753c878e6a513e22226"), None, List("DUB"))
  }

  // Each row badges its language version ("dubbing", "napisy", "polski lektor", "oryginalny") in its own
  // `li.repertoire-item__info__item`, which the title never repeats; it was not read, so no Cytadela
  // screening said whether it was dubbed or subtitled.
  it should "read each row's language version off its info badge" in {
    def formats(title: String) = byTitle(title).showtimes.map(_.format).distinct
    formats("Pucio")                                          shouldBe Seq(List("DUB"))
    formats("Amelia")                                         shouldBe Seq(List("NAP"))
    formats("Niesamowite przygody skarpetek 3. Ale kosmos!")  shouldBe Seq(List("LEK"))
    formats("Historanki z Maluchem")                          shouldBe Seq(Nil) // "oryginalny": the original, no badge
  }

  // Regression: the description tails into an inline "♦ Bilety: … / ◊ sprawdź
  // dojazd … / W programie:" venue footer; it must not leak into the synopsis.
  it should "truncate the inline ticket/venue footer from synopses" in {
    val synopses = results.flatMap(_.filmUrl).flatMap(client.fetchFilmDetail).flatMap(_.synopsis)
    synopses.exists(_.contains("Kultowy duet Tom i Jerry")) shouldBe true // prose preserved
    synopses.foreach { s =>
      s should not include "♦"
      s should not include "sprawdź dojazd"
      s should not include "W programie:"
    }
  }

  // ── A row's facts in the shapes the venue writes them, from a small listing of the captured markup ──

  private def listing(rows: String*) =
    new CytadelaClient(new ConstantHttpFetch(s"""<html><body><time class="repertoire-list__title" datetime="2026-06-21"></time>${rows.mkString}</body></html>""")).fetch()

  private def row(slug: String, time: String, spans: String*) =
    s"""<div class="repertoire-item"><h2 class="repertoire-item__content__title"><a href="/kino-film/$slug">$slug</a></h2>$time${
      spans.map(x => s"""<span class="text-with-sections-movies__item__content-text">$x</span>""").mkString}</div>"""

  it should "read the year, director and runtime whether or not the label is followed by a space" in {
    val spaced = listing(row("a", """<time class="repertoire-item__time" datetime="15:00"></time>""", "Rok produkcji: 2024", "Reżyseria: Jan Kowalski, Anna Nowak", "Czas: 90 min")).head
    val tight  = listing(row("b", """<time class="repertoire-item__time" datetime="15:00"></time>""", "Rok produkcji:2023", "Reżyseria:Jan Kowalski", "Czas:95min")).head
    (spaced.movie.releaseYear, spaced.director, spaced.movie.runtimeMinutes) shouldBe (Some(2024), Seq("Jan Kowalski", "Anna Nowak"), Some(90))
    (tight.movie.releaseYear, tight.director, tight.movie.runtimeMinutes) shouldBe (Some(2023), Seq("Jan Kowalski"), Some(95))
  }

  it should "read a showtime from the time's datetime, or from its text when it has no datetime" in {
    val shown = listing(
      row("a", """<time class="repertoire-item__time" datetime="15:00">wieczorem</time>"""),
      row("b", """<time class="repertoire-item__time">16:30</time>""")).flatMap(_.showtimes).map(_.dateTime)
    shown should contain theSameElementsAs Seq(LocalDateTime.of(2026, 6, 21, 15, 0), LocalDateTime.of(2026, 6, 21, 16, 30))
  }

  private def synopsisOf(body: String) =
    new CytadelaClient(new ConstantHttpFetch(s"""<div class="article-info__text description">$body</div>""")).fetchFilmDetail("https://muzhp.pl/kino-film/x").flatMap(_.synopsis)

  it should "keep a synopsis of 21 characters, cut at the footer, and drop one of 20" in {
    synopsisOf("a" * 20) shouldBe None
    synopsisOf("a" * 21) shouldBe Some("a" * 21)
    synopsisOf("a" * 30 + " ♦ Bilety: 20 zł") shouldBe Some("a" * 30)
  }

  it should "name its detail group" in {
    client.detailGroup shouldBe "cytadela"
  }
}
