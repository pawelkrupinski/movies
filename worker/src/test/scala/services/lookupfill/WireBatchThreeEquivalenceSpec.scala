package services.lookupfill

import _root_.tools.{Equivalence, JsonText}
import models.ImdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.WireMutations.{corpusOf, files, reading}
import services.enrichment.ImdbClient
import tools.HttpStatusException

import java.nio.file.Paths
import scala.util.{Failure, Success, Try}

/** The DTO rewrite of `TmdbNormalizer.minimal` and `TmdbFilings` reads every recorded body, and every one-value mutation of it
 *  (evenly sampled for a large body), as the hand lookups did ([[TmdbMinimalFrozen]], [[TmdbFilingsFrozen]]). Delete this and the frozen copies once landed. */
class WireBatchThreeEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Root = Paths.get("test", "resources", "fixtures")

  private val odd = Seq("", "[]", "null", "{}", """{"credits":null}""", """{"credits":{"crew":null,"cast":{}}}""", """{"release_dates":null}""",
    """{"crew":"x","genres":{},"production_countries":[5,{"iso_3166_1":3}]}""", """{"alternative_titles":[],"overview":3,"popularity":"x"}""")

  private val tmdb = files(Root.resolve("tmdb")) ++ files(Root.resolve("08-06-2026").resolve("api.themoviedb.org"))

  "TmdbMinimalWire" should "cut every recorded TMDB body, and every one-value mutation of it, as the hand lookups did" in {
    val corpus = corpusOf(tmdb) ++ odd
    val verdict = Equivalence.assertEquivalent(corpus,
      (b: String) => Seq(reading("minimal")(JsonText.parsed(b).map(TmdbMinimalFrozen.minimal))),
      (b: String) => Seq(reading("minimal")(JsonText.parsed(b).map(TmdbNormalizer.minimal))), minimum = 1000, show = _.take(120))
    info(s"minimal: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  // ── what each response files ───────────────────────────────────────────────

  private val Tmdb = "https://api.themoviedb.org/3"
  private val gets = Seq(
    s"$Tmdb/search/movie?language=pl-PL&query=lalka", s"$Tmdb/search/movie?language=pl-PL&query=lalka&year=1968", s"$Tmdb/search/person?query=wajda",
    s"$Tmdb/person/7/movie_credits", s"$Tmdb/movie/5?language=pl-PL&append_to_response=credits,release_dates",
    s"$Tmdb/movie/5?language=en-US&append_to_response=alternative_titles", s"$Tmdb/movie/5?language=pl-PL", s"$Tmdb/find/tt0000001?external_source=imdb_id",
    ImdbClient.suggestionUrl("Kuzma"), ImdbClient.suggestionUrl("It"))
  private val missing = new HttpStatusException(404, "GET", "https://x", None)
  private val posts = Seq(ImdbClient.titlesQueryBody(ImdbId("tt1")), ImdbClient.identityRecordBody(ImdbId("tt1")), "{}")

  private def filed(filings: (String, String, Try[String], String => play.api.libs.json.JsValue) => Seq[TmdbFiling],
                    post: (String, String, Try[String], String => play.api.libs.json.JsValue) => Seq[TmdbFiling])(body: String): Seq[String] = {
    val parse: String => play.api.libs.json.JsValue = Json.parse
    gets.map(url => reading(url.takeRight(40))(filings("GET", url, Success(body), parse))) ++
      Seq(reading("404")(gets.map(url => filings("GET", url, Failure(missing), parse)))) ++
      posts.map(request => reading(request.take(40))(post(ImdbClient.Endpoint, request, Success(body), parse))) ++
      Seq(reading("post404")(posts.map(request => post(ImdbClient.Endpoint, request, Failure(missing), parse))))
  }

  "TmdbFilings" should "file every recorded TMDB and IMDb body, and every one-value mutation of it, as the hand lookups did" in {
    val recorded = tmdb ++ files(Root.resolve("imdb"), _.getFileName.toString.endsWith(".json"))
    val corpus = corpusOf(recorded) ++ odd ++ Seq("""{"data":null}""", """{"data":{}}""", """{"data":{"title":null}}""", """{"d":[]}""", """{"d":"x"}""")
    val verdict = Equivalence.assertEquivalent(corpus,
      filed(TmdbFilingsFrozen.ofGet, TmdbFilingsFrozen.ofPost), filed(TmdbFilings.ofGet, TmdbFilings.ofPost), minimum = 1000, show = _.take(120))
    info(s"filings: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
