package clients.amondo

import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.FilmDetail
import services.cinemas.pl.AmondoClient

import java.time.LocalDateTime

/** The edges of Amondo's detail page that the recorded pages do not reach: the "Szczegóły" block pasted from another
 *  film (judged only when both texts are substantial and overlap under 30%), the synopsis length floor and the
 *  one-digit hour of a screening time. */
class AmondoDetailEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def words(letters: Seq[Char]): Seq[String] = letters.map(c => c.toString * 5)

  private def page(header: Seq[String], plot: Seq[String], plotParagraph: String = ""): String =
    s"""<html><body><div><h1>Tytuł</h1><p>${header.mkString(" ")}</p></div>
       |<div><div class="filmPosterSection__plot">${plot.mkString(" ")}</div>$plotParagraph</div>
       |<ul class="movie-info"><li>Produkcja: Polska, Francja 2025</li><li>Czas trwania: 120 min</li><li>Reżyseria: Jan Kowalski, Ewa Nowak</li></ul>
       |<span class="certificate">12+</span></body></html>""".stripMargin

  /** The page with a second paragraph after the header's first, under the same heading. */
  private def twoParagraphPage(first: Seq[String], second: Seq[String], plot: Seq[String]): String =
    page(first, plot).replace("</p></div>", s"</p><p>${second.mkString(" ")}</p></div>")

  private val ten    = words('a' to 'j')
  private val twenty = words('a' to 't')

  "AmondoClient.parseDateTime" should "read a one-digit hour" in {
    AmondoClient.parseDateTime("2026-06-08", "9:30") shouldBe Some(LocalDateTime.of(2026, 6, 8, 9, 30))
    AmondoClient.parseDateTime("2026-06-08", "19:30") shouldBe Some(LocalDateTime.of(2026, 6, 8, 19, 30))
  }

  "AmondoClient.parseDetail" should "read the facts of a page whose header and details agree" in {
    val d = AmondoClient.parseDetail(page(ten, ten))
    d.countries      shouldBe Seq("Polska", "Francja")
    d.releaseYear    shouldBe Some(2025)
    d.runtimeMinutes shouldBe Some(120)
    d.director       shouldBe Seq("Jan Kowalski", "Ewa Nowak")
    d.ageRating      shouldBe Some("12+")
  }

  it should "state nothing when the details block shares under 30% of its words with the header" in {
    AmondoClient.parseDetail(page(ten, words('k' to 't'))) shouldBe FilmDetail()
  }

  it should "keep the page when exactly 30% of the words are shared" in {
    // 3 of 10 shared
    AmondoClient.parseDetail(page(ten, words('a' to 'c') ++ words('k' to 'q'))).runtimeMinutes shouldBe Some(120)
  }

  it should "judge the overlap against the shorter text" in {
    // 5 of the header's 10 words, 5 of the plot's 20: half of the shorter, a quarter of the longer
    AmondoClient.parseDetail(page(ten, words('a' to 'e') ++ words('k' to 'y'))).runtimeMinutes shouldBe Some(120)
  }

  it should "not judge a text of fewer than ten long words" in {
    val nine = words('a' to 'i')
    AmondoClient.parseDetail(page(nine, words('k' to 't'))).runtimeMinutes shouldBe Some(120)
    AmondoClient.parseDetail(page(ten, words('k' to 's'))).runtimeMinutes  shouldBe Some(120)
  }

  it should "keep a synopsis of more than twenty characters, joined with its sibling paragraph" in {
    val long = AmondoClient.parseDetail(page(twenty, twenty, "<p>Kolejny akapit opisu.</p>"))
    long.synopsis.value should endWith ("Kolejny akapit opisu.")
    val plotOnly = "x" * 20
    AmondoClient.parseDetail(page(twenty, twenty).replace(twenty.mkString(" ") + "</div>", plotOnly + "</div>")).synopsis shouldBe None
    val plot21 = "x" * 21
    AmondoClient.parseDetail(page(twenty, twenty).replace(twenty.mkString(" ") + "</div>", plot21 + "</div>")).synopsis shouldBe Some(plot21)
  }

  it should "count the words of every header paragraph, each paragraph's own, none fused with a neighbour's" in {
    val other = words('k' to 't')
    // 5 + 5 header words, none shared with the plot's ten: the header is ten words, so the details are judged foreign
    AmondoClient.parseDetail(twoParagraphPage(words('a' to 'e'), words('f' to 'j'), other)) shouldBe FilmDetail()
    // 5 + 4: nine words, not judged (a separator word of the joiner would make ten)
    AmondoClient.parseDetail(twoParagraphPage(words('a' to 'e'), words('f' to 'i'), other)).runtimeMinutes shouldBe Some(120)
  }

  it should "give the synopsis as the plot, a space, then the sibling paragraph" in {
    AmondoClient.parseDetail(page(twenty, twenty, "<p>Kolejny akapit opisu.</p>")).synopsis shouldBe
      Some(twenty.mkString(" ") + " Kolejny akapit opisu.")
  }

  it should "judge nothing against a page with no heading to hold a header" in {
    AmondoClient.parseDetail(page(ten, words('k' to 't')).replace("<h1>Tytuł</h1>", "")).runtimeMinutes shouldBe Some(120)
  }
}
