package clients.rialto

import clients.tools.ConstantHttpFetch
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.FilmDetail
import services.cinemas.pl.RialtoClient

/** The edges of Rialto's `span.text` description reader and its genre line that the recorded pages do not reach:
 *  a synopsis first or after a head, a paragraph of mixed labelled and plain lines, a prose line at the length limit,
 *  the genre line's spacing and its non-genre first segments, and the cycle prefix of a title. */
class RialtoDetailEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def detailOf(textHtml: String): FilmDetail =
    new RialtoClient(new ConstantHttpFetch(s"""<html><body><span class="text">$textHtml</span></body></html>"""))
      .fetchFilmDetail("https://www.kinorialto.poznan.pl/wydarzenie/x").value

  private val prose150 = "a" * 149 + "b"

  "RialtoClient.fetchFilmDetail" should "read a head, its credits and the synopsis after it" in {
    val d = detailOf(
      s"""„Tytuł”<br>Reż. Jan Kowalski, Ewa Nowak<br>Polska, Niemcy, 2026, 124 min<br><br>$prose150<br>drugi wiersz<br><br>""" +
        "Reżyseria: Ktoś<br>Obsada: A, B<br>***<br>English text")
    d.director       shouldBe Seq("Jan Kowalski", "Ewa Nowak")
    d.countries      shouldBe Seq("Polska", "Niemcy")
    d.runtimeMinutes shouldBe Some(124)
    d.releaseYear    shouldBe Some(2026)
    d.synopsis       shouldBe Some(s"$prose150\ndrugi wiersz")
  }

  it should "keep a synopsis that opens the description, whose only long line is 150 characters and whose other line is short" in {
    detailOf(s"$prose150<br>short line<br><br>Reżyseria: Ktoś<br>Obsada: A, B").synopsis shouldBe Some(s"$prose150\nshort line")
  }

  it should "drop the head when no line of it is as long as a prose line" in {
    val almost = "a" * 149
    detailOf(s"$almost<br><br>$prose150").synopsis shouldBe Some(prose150)
  }

  it should "keep a paragraph that mixes labelled and plain lines, dropping one that is all labelled" in {
    detailOf(s"$prose150<br><br>Uwaga: coś<br>zwykły wiersz<br><br>Reżyseria: Ktoś<br>Obsada: A").synopsis shouldBe
      Some(s"$prose150\nUwaga: coś\nzwykły wiersz")
  }

  "RialtoClient.parseGenres" should "read the genre line however it is spaced or attributed" in {
    val client = new RialtoClient(new ConstantHttpFetch(""))
    client.parseGenres("""<p class="movie-parameters">Dramat|120 min</p>""")                    shouldBe Seq("Dramat")
    client.parseGenres("""<p class="movie-parameters">   Dramat Komedia   | 120 min</p>""")      shouldBe Seq("Dramat", "Komedia")
    client.parseGenres("""<p class="movie-parameters" id="x" >Sci-Fi / Horror | 99 min</p>""")  shouldBe Seq("Sci-Fi", "Horror")
    client.parseGenres("""<p class="movie-parameters"
      |>
      |  Animowany
      |  | 55 min</p>""".stripMargin) shouldBe Seq("Animowany")
  }

  it should "read no genre from a first segment that is an age rating, a runtime or the unknown placeholder" in {
    val client = new RialtoClient(new ConstantHttpFetch(""))
    for segment <- Seq("Od lat 12", "od lat 7", "b.o.", "55 min", "120 min", "90min", "Gatunek nieznany", "Gatunek   nieznany") do
      withClue(segment) { client.parseGenres(s"""<p class="movie-parameters">$segment | 99 min</p>""") shouldBe empty }
  }

  "RialtoClient.normalizeTitle" should "strip the cycle prefix up to the first colon only, and only a short one" in {
    RialtoClient.normalizeTitle("Cykl Foo: Bar: Baz") shouldBe "Bar: Baz"
    RialtoClient.normalizeTitle("Filmowy Klub Seniora: Bar") shouldBe "Filmowy Klub Seniora: Bar"
    val longPrefix = "Abcdefghij Abcdefghij Abcdefghi"   // 31 characters: the colon sits past the limit
    RialtoClient.normalizeTitle(s"$longPrefix: Film") shouldBe s"$longPrefix: Film"
    val edgePrefix = "Abcdefghij Abcdefghij Abcdefgh"    // 30 characters: the colon sits at index 30, past the limit
    edgePrefix.length shouldBe 30
    RialtoClient.normalizeTitle(s"$edgePrefix: Film") shouldBe s"$edgePrefix: Film"
    val shortPrefix = "Abcdefghij Abcdefghij Abcdefg"   // 29 characters: within the limit
    RialtoClient.normalizeTitle(s"$shortPrefix: Film") shouldBe "Film"
  }
}
