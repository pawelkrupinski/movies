package services.review

import models.{ImdbId, TmdbId}
import org.bson.BsonDocument
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A `tmdb_films` document as the review pages read it — the worker's record shape (`IdentityAnswerBson.film`). */
class TmdbFilmRecordReadSpec extends AnyFlatSpec with Matchers {

  "a stored TMDB film" should "read from its record, else the search hit standing in for it, else not at all" in {
    MongoFilmRecordReads.filmRecord(BsonDocument.parse("""{"_id": "1599768", "record": {"title": "Ghost School",
      "originalTitle": "Ghost School", "alternativeTitles": [], "year": 2026, "runtime": 95, "directors": ["Seemab Gul"],
      "countries": ["PK"], "imdbNumber": 31234567}, "local": {"imdb_id": "tt31234567",
      "credits": {"cast": [{"name": "Rasti Farooq"}, {"name": " Nazar ul Hasan "}]}}}""")) shouldBe
      Some(TmdbId(1599768) -> FilmCard(TmdbId(1599768), Some(ImdbId("tt31234567")), Some("Ghost School"), Some("Ghost School"), Some(2026),
        Seq("Seemab Gul"), Some(95), None, None, cast = Seq("Rasti Farooq", "Nazar ul Hasan")))
    MongoFilmRecordReads.filmRecord(BsonDocument.parse("""{"_id": "603", "hit": {"title": "The Matrix", "year": 1999, "popularity": 3}}""")) shouldBe
      Some(TmdbId(603) -> FilmCard(TmdbId(603), None, Some("The Matrix"), None, Some(1999), Nil, None, None, None))
    MongoFilmRecordReads.filmRecord(BsonDocument.parse("""{"_id": "604", "record": null}""")) shouldBe None
  }

  "a film's cast" should "be its stored TMDB record's top-billed cast, else the corpus's" in {
    val record = FilmCard(TmdbId(1), None, Some("A"), None, None, Nil, None, None, None, cast = Seq("TMDB Name"))
    val corpus = FilmCard(TmdbId(1), None, Some("A"), None, None, Nil, None, None, None, cast = Seq("Corpus Name", "Other"))
    ReviewCardFacts.withRecords(Map(TmdbId(1) -> corpus), Map(TmdbId(1) -> record))(TmdbId(1)).cast shouldBe Seq("TMDB Name")
    ReviewCardFacts.withRecords(Map(TmdbId(1) -> corpus), Map(TmdbId(1) -> record.copy(cast = Nil)))(TmdbId(1)).cast shouldBe Seq("Corpus Name", "Other")
  }
}
