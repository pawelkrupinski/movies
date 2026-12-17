package services.tmdb

import models.{TmdbId, TmdbPersonId}
import org.bson.{BsonDocument, BsonInt64, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.Question
import tools.ThePoint.thePoint

/** The question memory's decisions over marker documents, with no store or clock. */
class QuestionMarkersSpec extends AnyFlatSpec with Matchers {
  private def doc(fields: (String, Long)*) = fields.foldLeft(new BsonDocument())((d, f) => d.append(f._1, BsonInt64(f._2)))
  private val Tmdb = QuestionMemory.TmdbHost
  private val film = Question.FilmRecord(TmdbId(1))
  /** A question waiting 10 ms after its first failure, at most 35. */
  private val ask  = QuestionMemory.FailureAsk(film, "marker", 10L, 35L)

  "A round's health marker" should "begin an outage when every read failed and enough were tried" in {
    val marker = QuestionMemory.roundMarker(answered = 0, failed = 2, deferred = 1, inOutage = false, now = 50L)
    thePoint {
      marker.map(_.get("outageSinceMs").asInt64.getValue) shouldBe Some(50L)
    }
  }

  it should "write nothing for too few failed reads, or a mixed round" in {
    thePoint {
      QuestionMemory.roundMarker(0, 1, 1, inOutage = false, now = 50L) shouldBe None
      QuestionMemory.roundMarker(1, 3, 0, inOutage = true, now = 50L) shouldBe None
    }
  }

  it should "end an outage when a round answers with no failure, and only then" in {
    thePoint {
      QuestionMemory.roundMarker(2, 0, 0, inOutage = true, now = 50L).map(_.containsKey("recoveredAtMs")) shouldBe Some(true)
      QuestionMemory.roundMarker(2, 0, 0, inOutage = false, now = 50L) shouldBe None
    }
  }

  "A failure marker" should "start at the first wait and double from the previous, up to the longest" in {
    def wait(previous: Option[BsonDocument]) =
      QuestionMemory.failureMarker(previous, ask, 1, None, None, 100L).get("failureWaitMs").asInt64.getValue
    thePoint {
      wait(None) shouldBe 10L
      wait(Some(doc("failureWaitMs" -> 10L))) shouldBe 20L
      wait(Some(doc("failureWaitMs" -> 20L))) shouldBe 35L
    }
  }

  it should "carry the count, the turn-away start and the host" in {
    val marker = QuestionMemory.failureMarker(None, ask, 3, Some(7L), Some("imdb"), 100L)
    thePoint {
      marker.get("failures").asInt64.getValue shouldBe 3L
      marker.get("turnedAwaySinceMs").asInt64.getValue shouldBe 7L
      marker.get("host") shouldBe BsonString("imdb")
    }
  }

  "A held question" should "wait inside its failure backoff, and not once the backoff has passed" in {
    val ids  = Map[Question, String](film -> "m")
    val held = Map("m" -> doc("fetchedAt" -> 1000L, "failureWaitMs" -> 500L))
    thePoint {
      QuestionMemory.waiting(film, ids, held, Map.empty, now = 1400L) shouldBe true
      QuestionMemory.waiting(film, ids, held, Map.empty, now = 1600L) shouldBe false
    }
  }

  it should "be due at once when its host recovered after the failure" in {
    val ids  = Map[Question, String](film -> "m")
    val held = Map("m" -> doc("fetchedAt" -> 1000L, "failureWaitMs" -> 500L))
    thePoint {
      QuestionMemory.waiting(film, ids, held, Map(Tmdb -> 1200L), now = 1400L) shouldBe false
      QuestionMemory.waiting(film, ids, held, Map(Tmdb -> 900L), now = 1400L) shouldBe true
    }
  }

  it should "not wait without a marker" in {
    thePoint {
      QuestionMemory.waiting(film, Map.empty, Map.empty, Map.empty, now = 1L) shouldBe false
    }
  }

  "The questions failed against a host" should "be those whose held marker is a failure marked against it" in {
    val other = Question.FilmRecord(TmdbId(2))
    val held  = Map("ma" -> doc("failureWaitMs" -> 5L), "mb" -> doc())
    thePoint {
      QuestionMemory.failedOn(Tmdb, Seq(film -> "ma", other -> "mb"), held) shouldBe Set(film)
      QuestionMemory.failedOn("other", Seq(film -> "ma"), held) shouldBe Set.empty
    }
  }

  "The questions that fail on a backoff" should "be the distinct ones with a marker and a failure wait" in {
    val asks = QuestionMemory.failureAsks(Seq(film, film, Question.Person(TmdbPersonId(2))), q => Option.when(q == film)("m"))
    thePoint {
      asks.map(a => (a.question, a.marker)) shouldBe Seq((film, "m"))
      asks.head.firstWait should be > 0L
    }
  }

  "Marking failures" should "write each marker's doc and the count the counter gave" in {
    val ask    = QuestionMemory.FailureAsk(film, "m", 10L, 35L)
    val marked = QuestionMemory.markFailing(Seq(ask), Map("m" -> doc("failureWaitMs" -> 10L)), (_, previous, now) => (previous.size + 4, Some(now)), Some("h"), 100L)
    thePoint {
      marked.map(m => (m.question, m.marker, m.times)) shouldBe Seq((film, "m", 5))
      marked.head.doc.get("failureWaitMs").asInt64.getValue shouldBe 20L
      marked.head.doc.get("turnedAwaySinceMs").asInt64.getValue shouldBe 100L
    }
  }

  it should "start the backoff over for a marker that is not a failure" in {
    val ask    = QuestionMemory.FailureAsk(film, "m", 10L, 35L)
    val marked = QuestionMemory.markFailing(Seq(ask), Map("m" -> doc("fetchedAt" -> 1L)), (_, previous, _) => (if (previous.isEmpty) 1 else 9, None), None, 100L)
    thePoint {
      marked.map(_.times) shouldBe Seq(1)
      marked.head.doc.get("failureWaitMs").asInt64.getValue shouldBe 10L
    }
  }

  "The model markers not held" should "be those of the model's questions not held in the markers' collection" in {
    thePoint {
      QuestionMemory.unheldModelMarkers(Seq(film -> "a", Question.FilmRecord(TmdbId(2)) -> "b"), Map("b" -> doc())) shouldBe Seq("a")
    }
  }
}
