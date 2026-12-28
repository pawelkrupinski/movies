package clients.enrichment

import models.{ImdbId, TmdbId}
import clients.tools.{FixtureFile, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.LetterboxdClient
import services.enrichment.LetterboxdClient.FilmIds
import tools.UpstreamNotFound

class LetterboxdClientSpec extends AnyFlatSpec with Matchers {

  // Fixture: test/resources/fixtures/letterboxd/film_inception.html — a real
  // /film/inception/ page (recorded through /tmdb/27205/) trimmed to the <body>
  // id attributes and the IMDb/TMDb footer links we parse.
  private val InceptionFixture = "/fixtures/letterboxd/film_inception.html"

  private def stub(body: String) = new ScriptedByUrlHttpFetch(_ => body)
  private def notFound = new ScriptedByUrlHttpFetch(url => UpstreamNotFound(url))

  "parse" should "extract both the TMDB id (body attr) and the IMDb id (footer link)" in {
    val c = new LetterboxdClient(stub(""))
    c.parse(FixtureFile.resource(InceptionFixture)) shouldBe FilmIds(Some(TmdbId(27205)), Some(ImdbId("tt1375666")))
  }

  it should "suppress the tmdbId when data-tmdb-type is not a movie (Letterboxd also lists TV)" in {
    val c = new LetterboxdClient(stub(""))
    val tv =
      """<html><body data-tmdb-type="tv" data-tmdb-id="1396">
         |<a href="http://www.imdb.com/title/tt0903747/">IMDb</a></body></html>""".stripMargin
    c.parse(tv) shouldBe FilmIds(None, Some(ImdbId("tt0903747")))
  }

  it should "return empty ids for a page with neither marker" in {
    val c = new LetterboxdClient(stub(""))
    c.parse("<html><body><p>nothing here</p></body></html>") shouldBe FilmIds(None, None)
  }

  "bySlug" should "fetch the /film/{slug}/ page a venue links and read its ids" in {
    val fixture = FixtureFile.resource(InceptionFixture)
    val c = new LetterboxdClient(new ScriptedByUrlHttpFetch(url =>
        if url == "https://letterboxd.com/film/inception/" then fixture
        else throw new RuntimeException(s"unexpected URL: $url")))
    c.bySlug("inception") shouldBe Some(FilmIds(Some(TmdbId(27205)), Some(ImdbId("tt1375666"))))
    new LetterboxdClient(notFound).bySlug("no-such-film") shouldBe None
  }

  it should "THROW, not answer None, when the read failed or the page is not Letterboxd's" in {
    // Was Try(http.get(url)).toOption: a Cloudflare block read as "no such film".
    a[tools.HttpStatusException] should be thrownBy new LetterboxdClient(new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(403, "GET", url, None))).bySlug("inception")
    a[tools.UnexpectedBodyException] should be thrownBy
      new LetterboxdClient(stub("<html><body>Service temporarily unavailable</body></html>")).bySlug("inception")
  }
}
