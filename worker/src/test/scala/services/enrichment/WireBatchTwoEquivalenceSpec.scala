package services.enrichment

import _root_.tools.{Equivalence, HttpFetch, JsonText}
import clients.tools.UrlFragmentHttpFetch
import models.FilmwebId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.enrichment.WireMutations.{corpusOf, files, reading}

import java.nio.file.Paths
import scala.util.Try

/** The DTO rewrite of the IMDb, IMDb search, Filmweb and Wikidata readers reads every recorded body, and every one-value
 *  mutation of it, as the hand lookups did ([[ImdbClientFrozen]], [[ImdbSearchFrozen]], [[FilmwebClientFrozen]],
 *  [[WikidataClientFrozen]]). Delete this and the frozen copies once landed. */
class WireBatchTwoEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Root = Paths.get("test", "resources", "fixtures")

  private val NoHttp = new HttpFetch { def get(url: String): String = throw new RuntimeException("no http"); def post(url: String, body: String, contentType: String): String = throw new RuntimeException("no http") }

  private def normal(rows: Seq[String]): Seq[String] =
    rows.map(_.replace("Frozen", ""))

  private def prove(name: String, corpus: Seq[String], reading: String => Boolean => Seq[String], minimum: Int): Unit = {
    val verdict = Equivalence.assertEquivalent(corpus, (b: String) => normal(reading(b)(true)), (b: String) => normal(reading(b)(false)),
      minimum = minimum, show = _.take(120))
    info(s"$name: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  // ── IMDb ───────────────────────────────────────────────────────────────────

  private val Fresh = new ImdbClient(NoHttp)
  private val Old   = new ImdbClientFrozen(NoHttp)

  private def graphQl(body: String)(frozen: Boolean): Seq[String] = {
    val js  = JsonText.parsed(body)
    val obj = js.collect { case o: JsObject => o }
    if (frozen) Seq(
      reading("rating")(Try(Old.parseRating(body)).toOption), reading("details")(Try(Old.parseDetails(body)).toOption),
      reading("titles")(js.map(ImdbClientFrozen.titlesIn)), reading("record")(js.map(ImdbClientFrozen.identityRecordIn)),
      reading("answer")(obj.map(o => ImdbSearchFrozen.dataOf(o).toString.take(60))), reading("search")(obj.map(ImdbSearchFrozen.searchedTitlesIn)),
      reading("people")(obj.map(ImdbSearchFrozen.peopleIn)), reading("credits")(obj.map(ImdbSearchFrozen.directingCreditsIn)))
    else Seq(
      reading("rating")(Try(Fresh.parseRating(body)).toOption), reading("details")(Try(Fresh.parseDetails(body)).toOption),
      reading("titles")(js.map(ImdbClient.titlesIn)), reading("record")(js.map(ImdbClient.identityRecordIn)),
      reading("answer")(obj.map(o => ImdbSearch.dataOf(o).toString.take(60))), reading("search")(obj.map(ImdbSearch.searchedTitlesIn)),
      reading("people")(obj.map(ImdbSearch.peopleIn)), reading("credits")(obj.map(ImdbSearch.directingCreditsIn)))
  }

  private val SuggestionTitles = Seq("Mortal Kombat II", "Kuźma", "It", "Bodyguard", "Same Title")
  private val SuggestionYears  = Seq(None, Some(1990), Some(2026))

  private def suggestions(body: String)(frozen: Boolean): Seq[String] = {
    val js = JsonText.parsed(body)
    if (frozen) Seq(
      reading("movies")(js.map(ImdbClientFrozen.movieSuggestions)), reading("suggested")(js.map(ImdbClientFrozen.suggestedIn)),
      reading("directors")(js.map(ImdbClientFrozen.directorSuggestions)),
      reading("parse")(for (t <- SuggestionTitles; y <- SuggestionYears) yield Try(Old.parseSuggestions(body, t, y)).toOption))
    else Seq(
      reading("movies")(js.map(ImdbClient.movieSuggestions)), reading("suggested")(js.map(ImdbClient.suggestedIn)),
      reading("directors")(js.map(ImdbClient.directorSuggestions)),
      reading("parse")(for (t <- SuggestionTitles; y <- SuggestionYears) yield Try(Fresh.parseSuggestions(body, t, y)).toOption))
  }

  "ImdbWire" should "read every recorded GraphQL body, and every one-value mutation of it, as the hand lookups did" in {
    val graph = files(Root.resolve("imdb"), !_.getFileName.toString.startsWith("suggestion_"))
    prove("imdb graphql", corpusOf(graph) ++ Seq("", "[]", "null", """{"data":null}""", """{"data":{}}""", """{"data":{"title":null}}"""), graphQl, 300)
  }

  it should "read every recorded suggestion body, and every one-value mutation of it, as the hand lookups did" in {
    val recorded = files(Root.resolve("imdb"), _.getFileName.toString.startsWith("suggestion_")) ++
      files(Root.resolve("08-06-2026").resolve("v3.sg.media-imdb.com")).take(12)
    prove("imdb suggestions", corpusOf(recorded) ++ Seq("""{}""", """{"d":[]}""", """{"d":"x"}""", "[]"), suggestions, 300)
  }

  // ── Filmweb ────────────────────────────────────────────────────────────────

  private def filmweb(body: String)(frozen: Boolean): Seq[String] = {
    val fresh = new FilmwebClient(new UrlFragmentHttpFetch(Seq("" -> body)))
    val old   = new FilmwebClientFrozen(new UrlFragmentHttpFetch(Seq("" -> body)))
    if (frozen) Seq(reading("search")(Try(old.parseSearch(body)).toOption), reading("info")(Try(old.parseInfo(body)).toOption),
      reading("preview")(Try(old.parsePreview(body)).toOption), reading("rating")(Try(old.parseRating(body)).toOption),
      reading("api")(Seq(Try(old.search("x")).toOption, Try(old.info(FilmwebId(1))).toOption, Try(old.preview(FilmwebId(1))).toOption, Try(old.rating(FilmwebId(1))).toOption)))
    else Seq(reading("search")(Try(fresh.parseSearch(body)).toOption), reading("info")(Try(fresh.parseInfo(body)).toOption),
      reading("preview")(Try(fresh.parsePreview(body)).toOption), reading("rating")(Try(fresh.parseRating(body)).toOption),
      reading("api")(Seq(Try(fresh.search("x")).toOption, Try(fresh.info(FilmwebId(1))).toOption, Try(fresh.preview(FilmwebId(1))).toOption, Try(fresh.rating(FilmwebId(1))).toOption)))
  }

  "FilmwebWire" should "read every recorded Filmweb body, and every one-value mutation of it, as the hand lookups did" in {
    prove("filmweb", corpusOf(files(Root.resolve("filmweb"))) ++ Seq("", "[]", "{}", """{"searchHits":[]}"""), filmweb, 200)
  }

  // ── Wikidata ───────────────────────────────────────────────────────────────

  private def entityKeys(body: String): Seq[String] =
    JsonText.parsed(body).collect { case o: JsObject => o }.flatMap(o => (o \ "entities").asOpt[JsObject]).toSeq.flatMap(_.keys)

  private def wikidata(body: String)(frozen: Boolean): Seq[String] = {
    val keys    = entityKeys(body).take(3)
    val ids     = if (keys.isEmpty) Seq("Q1") else keys
    val search  = Json.stringify(Json.obj("query" -> Json.obj("search" -> ids.map(k => Json.obj("title" -> k)))))
    val finds   = Json.stringify(Json.obj("search" -> ids.map(k => Json.obj("id" -> k, "label" -> "Klondike"))))
    val routings = Seq(
      Seq("list=search" -> body, "action=wbsearchentities" -> body, "action=wbgetentities" -> body, "sparql" -> body),
      Seq("list=search" -> search, "action=wbsearchentities" -> finds, "action=wbgetentities" -> body, "sparql" -> body))
    routings.flatMap { routes =>
      def readings(fresh: Boolean): Seq[String] = {
        val http = new UrlFragmentHttpFetch(routes)
        if (fresh) {
          val c = new WikidataClient(http)
          Seq(reading("byFilmweb")(Try(c.findImdbIdByFilmwebId(FilmwebId(1118))).toOption), reading("byTitle")(Try(c.findImdbIdByTitle("Klondike", Some(2014))).toOption),
            reading("search")(Try(c.identitySearch("x", "pl", 5)).toOption), reading("directed")(Try(c.identityDirectedBy("x", "pl")).toOption),
            reading("record")(ids.map(id => Try(c.identityRecord(id, "pl")).toOption)),
            reading("stating")(Try(c.itemsStating(Seq("P1265"), Seq("234"))).toOption))
        } else {
          val c = new WikidataClientFrozen(http)
          Seq(reading("byFilmweb")(Try(c.findImdbIdByFilmwebId(FilmwebId(1118))).toOption), reading("byTitle")(Try(c.findImdbIdByTitle("Klondike", Some(2014))).toOption),
            reading("search")(Try(c.identitySearch("x", "pl", 5)).toOption), reading("directed")(Try(c.identityDirectedBy("x", "pl")).toOption),
            reading("record")(ids.map(id => Try(c.identityRecord(id, "pl")).toOption)),
            reading("stating")(Try(c.itemsStating(Seq("P1265"), Seq("234"))).toOption))
        }
      }
      readings(fresh = !frozen)
    }
  }

  "WikidataWire" should "read every recorded Wikidata body, and every one-value mutation of it, as the hand lookups did" in {
    prove("wikidata", corpusOf(files(Root.resolve("wikidata"))) ++ Seq("", "[]", "{}", """{"entities":{"Q1":5}}""", """{"entities":{"Q1":{"claims":{"P31":[{}]}}}}"""), wikidata, 300)
  }
}
