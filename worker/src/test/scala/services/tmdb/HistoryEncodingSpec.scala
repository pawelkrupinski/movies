package services.tmdb

import org.bson.{BsonBoolean, BsonDocument, BsonDouble, BsonInt32, BsonInt64, BsonNull, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsNumber, Json}
import ratchets.testsupport.ThePoint.thePoint
import tools.HttpStatusException

import java.time.{Duration, Instant}
import scala.util.{Failure, Success}

/** The small encodings the identity history and the TMDB store keep their documents in, and the failure log's
 *  once-a-minute rule. Covers existing behaviour; no production change. */
class HistoryEncodingSpec extends AnyFlatSpec with Matchers {

  "a TMDB partial" should "survive JSON -> BSON -> JSON with each number in its narrowest BSON type" in {
    val partial = Json.parse("""{"id":603,"big":3000000000,"popularity":12.5,"adult":false,"title":"Matrix","none":null,"genres":[{"id":28},{"id":12}]}""")

    val bson = TmdbStore.bsonOf(partial).asDocument
    val back = TmdbStore.jsonOf(bson)

    bson.get("id") shouldBe new BsonInt32(603)
    bson.get("big") shouldBe new BsonInt64(3000000000L)
    bson.get("popularity") shouldBe new BsonDouble(12.5)
    bson.get("none") shouldBe new BsonNull()
    bson.get("genres").isArray shouldBe true
    back shouldBe partial
    TmdbStore.jsonOf(new BsonDouble(0.5)) shouldBe JsNumber(BigDecimal(0.5))
    thePoint {
      TmdbStore.jsonOf(new BsonInt64(7L)) shouldBe JsNumber(7)
    }
  }

  "a line's fields" should "become a document of strings, numbers and flags, leaving the absent out" in {
    val doc = TakeHistory.fieldsDoc(Seq("s" -> "text", "i" -> 1, "l" -> 2L, "d" -> 1.5, "b" -> true, "some" -> Some("in"), "none" -> None, "other" -> Seq(1, 2)))

    doc shouldBe new BsonDocument().append("s", new BsonString("text")).append("i", new BsonInt32(1)).append("l", new BsonInt64(2L))
      .append("d", new BsonDouble(1.5)).append("b", BsonBoolean.TRUE).append("some", new BsonString("in")).append("other", new BsonString("List(1, 2)"))
  }

  "a read" should "split into its history kind and its document id, the id empty when it names none" in {
    TakeReads.parse("answer:tmdb_queries movie|pl-PL|Lalka") shouldBe (("answer:tmdb_queries", "movie|pl-PL|Lalka"))
    TakeReads.parse("bare") shouldBe (("bare", ""))
  }

  "KeptFailures" should "name a non-HTTP failure by its class and keep a URL's failure once a minute" in {
    val clock   = new tools.MutableClock(Instant.parse("2026-06-19T10:00:00Z"))
    val history = new InMemoryIdentityHistory
    val kept    = new KeptFailures(history, clock, "b1")
    val url     = "https://api.themoviedb.org/3/movie/2"

    kept.kept(url, Failure(new java.io.IOException("reset")))
    kept.kept(url, Failure(new java.io.IOException("reset again")))
    clock.advance(Duration.ofMinutes(2))
    kept.kept(url, Failure(new java.io.IOException("reset later")))
    kept.kept(url, Failure(new HttpStatusException(429, "GET", url, None)))
    kept.kept(url, Success("fine"))

    history.since(Seq(HistoryEntry.Failure), 0L).flatMap(_.failure) shouldBe Seq("IOException", "IOException", "http 429")
  }

  it should "keep every failure while more URLs than its bound fail, pruning the old ones as it goes" in {
    val clock   = new tools.MutableClock(Instant.parse("2026-06-19T10:00:00Z"))
    val history = new InMemoryIdentityHistory
    val kept    = new KeptFailures(history, clock, "b1")

    (0 to FailureHistory.Held).foreach(n => kept.kept(s"https://api.themoviedb.org/3/movie/$n", Failure(new java.io.IOException("x"))))
    clock.advance(Duration.ofMinutes(2))
    kept.kept("https://api.themoviedb.org/3/movie/again", Failure(new java.io.IOException("x")))

    history.since(Seq(HistoryEntry.Failure), 0L).size shouldBe FailureHistory.Held + 2
  }
}
