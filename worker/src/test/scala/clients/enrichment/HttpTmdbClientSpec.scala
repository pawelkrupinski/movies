package clients.enrichment

import clients.tools.{FailingHttpFetch, FixtureFile, ScriptedByUrlHttpFetch}
import clients.{HttpTmdbClient, TmdbClient}
import models.{ImdbId, TmdbId, TmdbPersonId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.JsonBodies

import java.time.LocalDate

/** Covers existing behaviour; no production change. The answers `HttpTmdbClient` gives without a key (it sends nothing and
 *  says "unknown"), and the searches and reads the other specs reach only through the enrichment pipeline, replayed from
 *  the captured TMDB responses under `test/resources/fixtures/tmdb`. */
class HttpTmdbClientSpec extends AnyFlatSpec with Matchers {

  private def fixture(name: String): String = FixtureFile.resource(s"fixtures/tmdb/$name")

  private def keyed(fetch: tools.HttpFetch): HttpTmdbClient =
    new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("stub")), bodies = new JsonBodies)

  // A client without a key must not reach the wire: any request would throw.
  private val keyless = new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None, bodies = new JsonBodies)

  "A client without an API key" should "answer every read as unknown, sending nothing" in {
    keyless.searchUnique("Lalka", Some(2026))                      shouldBe None
    keyless.searchYearExactTop("Lalka", Some(2026))                shouldBe None
    keyless.externalIds(TmdbId(1))                                 shouldBe TmdbClient.ExternalIds(None, None)
    keyless.originalTitle(TmdbId(1))                               shouldBe None
    keyless.crewIds(TmdbId(1))                                     shouldBe empty
    keyless.posters(TmdbId(1), Nil)                                shouldBe empty
    keyless.changedMovies(LocalDate.of(2026, 9, 28), LocalDate.of(2026, 10, 1), 1) shouldBe ((Nil, 1))
    keyless.movieChanges(TmdbId(1), LocalDate.of(2026, 9, 28), LocalDate.of(2026, 10, 1)) shouldBe empty
    keyless.findPersonCandidates("Denis Villeneuve")               shouldBe empty
    keyless.personDirectorCredits(TmdbPersonId(1))                 shouldBe empty
    keyless.personWriterCredits(TmdbPersonId(1))                   shouldBe empty
  }

  "searchUnique" should "refuse a year-scoped search that returns two films, without falling back to a yearless one" in {
    val fetch = new ScriptedByUrlHttpFetch(_ => fixture("search_lalka_2026.json"))
    keyed(fetch).searchUnique("Lalka", Some(2026)) shouldBe None
  }

  it should "resolve the single film a search returns" in {
    val hit = keyed(new ScriptedByUrlHttpFetch(_ => fixture("search_sunrise_on_the_reaping_2026.json"))).searchUnique("Sunrise on the Reaping", Some(2026))
    hit.flatMap(_.releaseYear) shouldBe Some(2026)
  }

  it should "fall back to a yearless search when the year-scoped one finds nothing" in {
    val single = fixture("search_sunrise_on_the_reaping_2026.json")
    val fetch  = new ScriptedByUrlHttpFetch(url => if url.contains("year=") then """{"results":[]}""" else single)
    keyed(fetch).searchUnique("Sunrise on the Reaping", Some(2026)) should not be empty
  }

  it should "search without a year when none is given" in {
    val single = fixture("search_sunrise_on_the_reaping_2026.json")
    val fetch  = new ScriptedByUrlHttpFetch(url => if url.contains("year=") then fail(s"sent a year: $url") else single)
    keyed(fetch).searchUnique("Sunrise on the Reaping", None) should not be empty
  }

  "searchYearExactTop" should "refuse a search with no year" in {
    keyed(FailingHttpFetch.Unexpected).searchYearExactTop("Lalka", None) shouldBe None
  }

  "externalIds" should "read the IMDb and Wikidata ids of a captured /external_ids response" in {
    val fetch = new ScriptedByUrlHttpFetch(_ => fixture("movie_1300968_external_ids.json"))
    keyed(fetch).externalIds(TmdbId(1300968)) shouldBe TmdbClient.ExternalIds(Some(ImdbId("tt32558705")), Some(models.WikidataId("Q126390739")))
  }

  "originalTitle" should "read the production-language title of a captured /movie response" in {
    keyed(new ScriptedByUrlHttpFetch(_ => fixture("movie_28_en.json"))).originalTitle(TmdbId(28)) shouldBe Some("Apocalypse Now")
  }
}
