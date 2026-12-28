package clients.kino_studio

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import models.{CinemaMovie, KinoStudio}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoStudioClient

import java.time.{LocalDate, LocalDateTime}
import java.util.regex.Matcher

/** Mutation-targeted edges of [[KinoStudioClient]]: the recorded `mdk.opole.pl/kino-studio` season page (2026-08-24)
 *  and its pre-rebuild capture with one value of a film's block cut or edited -- the `<hr>` between two blocks, the
 *  words that announce the times, a synopsis's length, a metadata line's markup -- and the dead pages' error. */
class KinoStudioParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today    = LocalDate.of(2026, 8, 24)
  private val recorded = new FakeHttpFetch("kino-studio-opole")
  private val Page     = recorded.get(KinoStudioClient.RepertoireUrl)

  private def read(edit: String => String): Seq[CinemaMovie] =
    new KinoStudioClient(new ScriptedByUrlHttpFetch(_ => edit(Page)), KinoStudio, today).fetch()

  private def film(movies: Seq[CinemaMovie], title: String) = movies.find(_.movie.title == title).value
  private lazy val whole = read(identity)

  private def replacing(pattern: String, by: String)(page: String): String =
    pattern.r.replaceAllIn(page, Matcher.quoteReplacement(by))

  "KinoStudioClient" should "end a film's block at the <hr> when the next block has no poster and no date of its own" in {
    val films = read(replacing("""<img src="[^"]*O%20czym[^>]*>""", "") andThen
      replacing("""<h3><strong>10\.09 \(czwartek\)</strong></h3><p>godziny[^<]*<strong>[^<]*</strong><br>bilety:[^<]*<strong>[^<]*</strong>&nbsp;</p>""", ""))
    films.size shouldBe 13
    film(films, "Drugie życie").showtimes.map(_.dateTime) should contain(LocalDateTime.of(2026, 9, 3, 18, 0))
    films.map(_.movie.title) should not contain "O czym sobie nie mówimy"
  }

  it should "read the times under any of the words that announce them" in {
    for announced <- Seq("seansów:", "godziny:", "seansow:") do {
      val films = read(_.replace("godziny seansów:", announced))
      films.size shouldBe 14
      all(films.map(_.showtimes.size)) shouldBe 2
    }
  }

  it should "give a film an image that is not an <img> no poster" in {
    val poster = film(whole, "Drugie życie").posterUrl
    film(read(_.replace("<h3><strong>03.09", """<iframe src="https://mdk.opole.pl/sites/default/files/frame.jpg"></iframe><h3><strong>03.09""")), "Drugie życie").posterUrl shouldBe poster
  }

  it should "give the synopsis the first <em> paragraph longer than 20 characters" in {
    val first = replacing("""<p><em>Nowy film Maryam Touzani[^<]*</em></p>""", _: String)
    film(read(first(s"<p><em>${"a" * 21}</em></p>")), "Drugie życie").synopsis shouldBe Some("a" * 21)
    film(read(first(s"<p><em>${"a" * 20}</em></p>")), "Drugie życie").synopsis.value should startWith("María Ángeles")
  }

  it should "read a film's production from the first produkcja line only, whichever of its parts that line states" in {
    val films = read(_.replace("produkcja:&nbsp;<strong>Hiszpania 2025</strong>", "produkcja:&nbsp;<strong>2025</strong><br>produkcja:&nbsp;<strong>Francja 2020</strong>"))
    film(films, "Drugie życie").movie.releaseYear shouldBe Some(2025)
    film(films, "Drugie życie").movie.countries shouldBe Nil
  }

  it should "normalise a no-break space inside a name, and read a line with no <strong> as stating nothing" in {
    val films = read(_.replace("<strong>Maryam Touzani</strong>", "<strong>Maryam&nbsp;Touzani</strong>")
      .replace("gatunek:&nbsp;<strong>komediodramat</strong>", "gatunek:&nbsp;komediodramat"))
    film(films, "Drugie życie").director shouldBe Seq("Maryam Touzani")
    film(films, "Drugie życie").movie.genres shouldBe Nil
  }

  it should "name the pages it read when neither renders the content block" in {
    val dead = new KinoStudioClient(new FakeHttpFetch("kino-studio-opole-dead"), KinoStudio, today)
    intercept[IllegalStateException](dead.fetch()).getMessage should startWith(
      "No repertoire content at any of https://mdk.opole.pl/kino-studio, https://mdk.opole.pl/kino-studio-przerwa ")
  }

  it should "read a poster from a paragraph holding only an image, and none from a paragraph with text beside it (pre-rebuild page)" in {
    val legacy = new FakeHttpFetch("kino-studio-opole-legacy-markup")
    def lolita(edit: String => String) = new KinoStudioClient(
      new ScriptedByUrlHttpFetch(url => edit(legacy.get(url))), KinoStudio, LocalDate.of(2026, 6, 21)).fetch()
      .find(_.movie.title.contains("Lolit")).value
    lolita(identity).posterUrl.value should endWith("Czytajac-Lolite-w-Teheranie.jpg")
    lolita(_.replace("<p><img alt=\"\"", "<p>Plakat <img alt=\"\"")).posterUrl shouldBe None
  }
}
