package clients.kinoport

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import models.{CinemaMovie, KinoPort}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.KinoPortClient

import java.time.LocalDate

/** Mutation-targeted edges of [[KinoPortClient]]: each recorded repertoire post (the heading run of July, the September
 *  relayout, the October cards) read with one value edited -- a month header's year, a month that goes backwards, a
 *  title split across two `<strong>`s, an archive accordion made readable, a card's meta line. */
class KinoPortParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def read(fixture: String, today: LocalDate)(edit: String => String): Seq[CinemaMovie] = {
    val recorded = new FakeHttpFetch(fixture)
    new KinoPortClient(new ScriptedByUrlHttpFetch(url => edit(recorded.get(url))), KinoPort, today).fetch()
  }

  private def july(edit: String => String) = read("kinoport", LocalDate.of(2026, 7, 31))(edit)
  private def september(edit: String => String) = read("kinoport-markup-change-2026-09", LocalDate.of(2026, 9, 8))(edit)
  private def cards(edit: String => String) = read("kinoport-card-layout-2026-10", LocalDate.of(2026, 10, 7))(edit)

  private def film(movies: Seq[CinemaMovie], title: String) = movies.find(_.movie.title == title).value
  private def dates(movies: Seq[CinemaMovie]) = movies.flatMap(_.showtimes).map(_.dateTime)

  // ── the heading run's calendar ──────────────────────────────────────────────────────────────────────────────────

  "KinoPortClient" should "re-anchor the year at a month header in an <h3> naming one" in {
    val movies = july(_.replace("Lipiec 2026", "Lipiec 2027"))
    dates(movies).filter(_.getMonthValue == 7).map(_.getYear).toSet shouldBe Set(2027)
  }

  it should "re-anchor the year at a month header in an <h4> naming one" in {
    val movies = september(_.replace("WRZESIE\\u0143", "WRZESIE\\u0143 2027"))
    dates(movies).filter(_.getMonthValue == 9).map(_.getYear).toSet shouldBe Set(2027)
  }

  it should "roll the year when a day's month goes backwards" in {
    val movies = july(_.replace("1.08 (sobota)", "1.01 (sobota)"))
    val wrapped = dates(movies).filter(_.getMonthValue == 1)
    wrapped should not be empty
    all(wrapped.map(_.getYear)) shouldBe 2027
    dates(movies).filter(_.getMonthValue == 7).map(_.getYear).toSet shouldBe Set(2026)
  }

  it should "join a title split across <strong>s with the space between them" in {
    val movies = july(_.replace("Arek. Mama. Panorama<\\/strong>", "Arek. Mama.<\\/strong> <strong>Panorama<\\/strong>"))
    movies.map(_.movie.title) should contain("Arek. Mama. Panorama")
  }

  // ── the archive accordion ───────────────────────────────────────────────────────────────────────────────────────

  private val Archived = "Głośniej od bomb"

  /** The archive's first screening written as the live ones are -- a `D.MM` day, the time and title in one `<strong>`. */
  private def readableArchive(page: String): String =
    page.replace("2 lipca (czwartek)", "2.07 (czwartek)")
      .replace("""18:00<\/strong> \u2013 <em data-start=\"1119\" data-end=\"1137\">G\u0142o\u015bniej od bomb<\/em>""", """18:00 \u2013 G\u0142o\u015bniej od bomb<\/strong>""")

  it should "leave the archive accordion's screenings out, as the live ones are kept" in {
    july(readableArchive).map(_.movie.title) should not contain Archived
  }

  it should "read an accordion that is not the archive" in {
    july(readableArchive(_).replace("ARCHIWALNE SEANSE", "REPERTUAR")).map(_.movie.title) should contain(Archived)
  }

  it should "read an accordion with no summary" in {
    july(readableArchive(_).replace("<summary", "<span").replace("<\\/summary>", "<\\/span>")).map(_.movie.title) should contain(Archived)
  }

  // ── a card's meta line ──────────────────────────────────────────────────────────────────────────────────────────

  private val Marmur = """152\u2019 \u00b7 1977 \u00b7 Andrzej Wajda \u00b7 dramat"""

  it should "read no director and no genre off a card meta line with no year" in {
    val marmur = film(cards(_.replace(Marmur, """152\u2019 \u00b7 Andrzej Wajda \u00b7 dramat""")), "Człowiek z marmuru")
    marmur.director shouldBe Nil
    marmur.movie.genres shouldBe Nil
    marmur.movie.runtimeMinutes shouldBe Some(152)
  }

  it should "read the genre of a card whose meta line opens with the year" in {
    film(cards(_.replace(Marmur, """1977 \u00b7 Andrzej Wajda \u00b7 dramat""")), "Człowiek z marmuru").movie.genres shouldBe Seq("Dramat")
  }

  it should "take no genre from a note with a plus or of six words, and one of five" in {
    def genres(segment: String) = film(cards(_.replace(Marmur, s"""152\\u2019 \\u00b7 1977 \\u00b7 Andrzej Wajda \\u00b7 $segment""")), "Człowiek z marmuru").movie.genres
    genres("dramat + dyskusja") shouldBe Nil
    genres("film o sztuce w kinie dziś") shouldBe Nil
    genres("film o sztuce w kinie") should have size 1
  }
}
