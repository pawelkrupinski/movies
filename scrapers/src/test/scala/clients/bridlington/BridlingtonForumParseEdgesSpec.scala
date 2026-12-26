package clients.bridlington

import clients.tools.FakeHttpFetch
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.uk.BridlingtonForumParser

/** Mutation-targeted edges of [[BridlingtonForumParser]]: the recorded cinema page and film pages read straight through
 *  `cards` and `filmPage` (the client's own spec reads them through the card-then-page fallbacks, which hide each side's
 *  poster and trailer), with one card's title, poster or trailer edited. */
class BridlingtonForumParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val site     = "https://www.bridforum.com"
  private val recorded = new FakeHttpFetch("bridlington-forum")
  private val cinema   = recorded.get(s"$site/cinema")
  private def page(slug: String) = recorded.get(s"$site/movies/$slug")

  private def cards(html: String = cinema) = BridlingtonForumParser.cards(html, site)
  private def card(title: String, html: String = cinema) = cards(html).find(_.title == title).value

  private val hexedPoster = "https://cdn.prod.website-files.com/6469ef9b5358875ac13595ee/6aabec23ecaff06e2523bd79_yykeYKbDBM9eUMJUucaaDo2mi1p.webp"

  "BridlingtonForumParser.cards" should "read a card's certificate, poster, trailer, page and ticket film" in {
    val dune = card("Dune Part 3")
    dune.certificate shouldBe Some("12A")
    dune.posterUrl shouldBe Some("https://cdn.prod.website-files.com/6469ef9b5358875ac13595ee/6acf84278b55979fa515d1d0_unnamed.jpg")
    dune.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=NdvqHc56lE0")
    dune.pageUrl shouldBe Some(s"$site/movies/dune-part-3-12a")
    dune.ticketFilm shouldBe Some("357")
    card("Hexed").trailerUrl shouldBe None   // a Bing search link is no trailer
    card("Onslaught").ticketFilm shouldBe None
  }

  it should "read a card named with no certificate, with or without the BOOK NOW! tag" in {
    val bare   = cinema.replace("Hexed (PG) ", "Hexed")
    val tagged = cinema.replace("Hexed (PG) ", "Hexed BOOK NOW! ")
    card("Hexed", bare).certificate shouldBe None
    card("Hexed", tagged).certificate shouldBe None
    cards(bare).map(_.title) shouldBe cards().map(_.title)
    cards(tagged).map(_.title) shouldBe cards().map(_.title)
  }

  it should "read a card with no poster, or one whose background names nothing, as having none" in {
    val styled = s"""style="background-image:url(&quot;$hexedPoster&quot;)""""
    cinema should include(styled)
    card("Hexed", cinema.replace(styled, "")).posterUrl shouldBe None
    card("Hexed", cinema.replace(hexedPoster, " ")).posterUrl shouldBe None
  }

  it should "refuse a page with no film card, naming the page" in {
    val e = intercept[IllegalArgumentException](cards("<html></html>"))
    e.getMessage should (include("no film card") and include(site))
  }

  "BridlingtonForumParser.filmPage" should "read a film page's poster and trailer, each none when the page has none" in {
    val dune = BridlingtonForumParser.filmPage(page("dune-part-3-12a"), s"$site/movies/dune-part-3-12a")
    dune.posterUrl shouldBe Some("https://cdn.prod.website-files.com/6469ef9b5358875ac13595ee/6acf84278b55979fa515d1d0_unnamed.jpg")
    dune.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=NdvqHc56lE0")
    val hexed = BridlingtonForumParser.filmPage(page("hexed-pg"), s"$site/movies/hexed-pg")
    hexed.posterUrl shouldBe Some(hexedPoster)
    hexed.trailerUrl shouldBe None
  }

  it should "read an image with an empty source as no poster" in {
    BridlingtonForumParser.filmPage(page("hexed-pg").replace(hexedPoster, ""), "").posterUrl shouldBe None
  }
}
