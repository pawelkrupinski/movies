package services.enrichment

import scala.util.{Failure, Success}

import models.{CacheKey, MovieRecord}
import tools.ReadOutcome
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer

/** The pure decisions the IMDb stages' orchestrators dispatch on: values in, a value out, no fakes. */
class EnrichmentDecisionsSpec extends AnyFlatSpec with Matchers {

  private def key(title: String) = CacheKey(title, Some(2024), titleNormalizer)
  private val searching = MovieRecord(tmdbId = Some(1))

  "ImdbIdRecovery.recoverable" should "hold for a TMDB film with no imdbId only" in {
    ImdbIdRecovery.recoverable(searching) shouldBe true
    ImdbIdRecovery.recoverable(searching.copy(imdbId = Some("tt1"))) shouldBe false
    ImdbIdRecovery.recoverable(MovieRecord()) shouldBe false
  }

  "ImdbIdRecovery.decide" should "resolve a found id into a write that keeps an id another writer landed" in {
    val outcome = ImdbIdRecovery.decide(Some("tt9"), key("A"), searching, Nil, "a")
    outcome.refused shouldBe false
    outcome.write.map(_(searching).imdbId) shouldBe Some(Some("tt9"))
    outcome.write.map(_(searching.copy(imdbId = Some("tt1"))).imdbId) shouldBe Some(Some("tt1"))
  }

  it should "refuse an id another film holds, but not the same TMDB film's own row" in {
    val rows = Seq(key("B") -> MovieRecord(imdbId = Some("tt9"), tmdbId = Some(2)))
    val refused = ImdbIdRecovery.decide(Some("tt9"), key("A"), searching, rows, "a")
    refused.refused shouldBe true
    refused.write shouldBe None
    val sameFilm = Seq(key("B") -> MovieRecord(imdbId = Some("tt9"), tmdbId = Some(1)))
    ImdbIdRecovery.decide(Some("tt9"), key("A"), searching, sameFilm, "a").refused shouldBe false
  }

  it should "write nothing for no match" in {
    val outcome = ImdbIdRecovery.decide(None, key("A"), searching, Nil, "a")
    (outcome.refused, outcome.write) shouldBe ((false, None))
    outcome.message should include("no match")
  }

  "ImdbRatings.count" should "count a row once: a failed rating read is a failure, a moved one with a read rating a change" in {
    val moved = ImdbRowUpdates.Update(Some(7.0), Some(7.0), None)
    ImdbRatings.count(Success(Some(7.0)), moved) shouldBe ImdbRatings.RowCount(1, 0)
    ImdbRatings.count(Failure(new RuntimeException("x")), ImdbRowUpdates.Update(None, None, None).copy(rating = Some(1.0))) shouldBe ImdbRatings.RowCount(0, 1)
    ImdbRatings.count(Success(None), ImdbRowUpdates.Update(None, None, None)) shouldBe ImdbRatings.RowCount(0, 0)
  }

  "ImdbRatings messages" should "name the skipped rows only when there are some, and the unchanged remainder" in {
    ImdbRatings.startMessage(5, 5) should not include "skipping"
    ImdbRatings.startMessage(5, 3) should include("skipping 2 without imdbId")
    ImdbRatings.doneMessage(12, 10, 3, 2) should include("5 unchanged")
  }

  "ImdbRowUpdates.Update.writes" should "be none when nothing moved, else the update applied" in {
    ImdbRowUpdates.Update(Some(7.0), None, None).writes shouldBe None
    ImdbRowUpdates.Update(Some(7.0), Some(7.0), None).writes.map(_(MovieRecord()).imdbRating) shouldBe Some(Some(7.0))
  }

  "ImdbRowUpdates.Update.describe" should "say what the rating moved from" in {
    ImdbRowUpdates.Update(Some(7.0), Some(7.0), None).describe(Some(6.5)) shouldBe "rating 7.0 (changed from 6.5)"
    ImdbRowUpdates.Update(None, None, None).describe(None) shouldBe "rating none"
  }

  private def details(director: Seq[String]) = ImdbClient.Details(None, None, None, director, Nil, None, None, Nil, None)

  "ImdbClient.soleDirectorMatch" should "name the one candidate crediting a wanted director, never guess among several" in {
    val read = Seq("tt1" -> Some(details(Seq("Jane Campion"))), "tt2" -> Some(details(Seq("Other Person"))), "tt3" -> None, "tt4" -> Some(details(Nil)))
    ImdbClient.soleDirectorMatch(read, Set("Jane Campion")) shouldBe Some("tt1")
    ImdbClient.soleDirectorMatch(read :+ ("tt5" -> Some(details(Seq("Jane Campion")))), Set("Jane Campion")) shouldBe None
    ImdbClient.soleDirectorMatch(Nil, Set("Jane Campion")) shouldBe None
  }

  "CacheRefresher.recheckResult" should "count moved rows as changed and rows whose refresh threw as failed" in {
    val result = CacheRefresher.recheckResult(Seq(Some(true), Some(false), None, Some(true)))
    result.message shouldBe "2 of 4 row(s) changed, 1 failed"
  }

  "MetacriticClient.verdict" should "keep a url with no director to check, or whose page is missing, and drop a contradicted one" in {
    MetacriticClient.verdict("u", Set.empty, None) shouldBe Some(MetacriticClient.Resolved("u", None))
    MetacriticClient.verdict("u", Set("Jane Campion"), None) shouldBe Some(MetacriticClient.Resolved("u", None))
    val other = """<script type="application/ld+json">{"@type":"Movie","director":[{"name":"Someone Else"}],"aggregateRating":{"ratingValue":"70"}}</script>"""
    MetacriticClient.verdict("u", Set("Jane Campion"), Some(other)) shouldBe None
  }

  "OMDbClient.soleCorroborated" should "name one corroborated candidate, none among several or none" in {
    def candidate(id: String, directors: Set[String], year: Int) = OMDbClient.Candidate(id, "T", Some(year), directors)
    val matching = candidate("tt1", Set("Jane Campion"), 2024)
    OMDbClient.soleCorroborated(Seq(matching, candidate("tt2", Set("Other"), 2024)), Some(2024), Set("Jane Campion")) shouldBe Some("tt1")
    OMDbClient.soleCorroborated(Seq(matching, candidate("tt3", Set("Jane Campion"), 2024)), Some(2024), Set("Jane Campion")) shouldBe None
    OMDbClient.soleCorroborated(Seq(candidate("tt4", Set("Jane Campion"), 1990)), Some(2024), Set("Jane Campion")) shouldBe None
  }

  "FilmwebRatings.searchesWithoutTmdb" should "hold only for a row with neither a TMDB id nor a Filmweb page" in {
    FilmwebRatings.searchesWithoutTmdb(MovieRecord()) shouldBe true
    FilmwebRatings.searchesWithoutTmdb(MovieRecord(tmdbId = Some(1))) shouldBe false
    FilmwebRatings.searchesWithoutTmdb(MovieRecord(filmwebUrl = Some("https://www.filmweb.pl/film/X-2024-1"))) shouldBe false
  }

  "ImdbSearch.dataOf" should "answer a GraphQL answer's data, and call one without it an unexpected body" in {
    import play.api.libs.json.Json
    ImdbSearch.dataOf(Json.obj("data" -> Json.obj("mainSearch" -> Json.obj()))) shouldBe ReadOutcome.Answered(Json.obj("mainSearch" -> Json.obj()))
    ImdbSearch.dataOf(Json.obj("errors" -> Json.arr())) shouldBe a[ReadOutcome.Failed]
  }

  "WikidataClient.filmsAmong" should "keep the searched items whose entity is a film, in search order, at most `limit`" in {
    import play.api.libs.json.{JsValue, Json}
    def withImdb(id: String): JsValue = Json.obj("claims" -> Json.obj("P345" -> Json.arr(Json.obj("mainsnak" -> Json.obj("datavalue" -> Json.obj("value" -> id))))))
    val items = Map("Q1" -> withImdb("tt1"), "Q2" -> Json.obj("claims" -> Json.obj()), "Q3" -> withImdb("tt3"), "Q4" -> withImdb("tt4"))
    val found = Seq("Q1" -> "One", "Q2" -> "Two", "Q3" -> "Three", "Q4" -> "Four", "Q5" -> "unread")
    WikidataClient.filmsAmong(found, items, limit = 2) shouldBe Seq("Q1" -> "One", "Q3" -> "Three")
  }
}
