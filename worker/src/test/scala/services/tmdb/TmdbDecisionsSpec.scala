package services.tmdb

import models.{TmdbId, TmdbPersonId}
import java.time.Instant

import org.bson.{BsonDocument, BsonInt32, BsonInt64, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.identity.vocabulary.{Hit, Question}
import tools.ThePoint.thePoint

/** The pure decisions the TMDB package's orchestrators dispatch on, over plain values: no store, clock or history. */
class TmdbDecisionsSpec extends AnyFlatSpec with Matchers {
  private def marker(fields: (String, Long)*) = fields.foldLeft(new BsonDocument())((d, f) => d.append(f._1, BsonInt64(f._2)))
  private val failed: QuestionMemory.Outcome.Failed = QuestionMemory.Outcome.Failed(2, Instant.parse("2026-12-03T10:00:00Z"), None)

  "A question's admission" should "hold a poster failed short of its give-up, and admit every other attempted kind" in {
    val poster = Question.Poster(services.identity.vocabulary.PosterQuestion.Film(TmdbId(1)))
    val film   = Question.FilmRecord(TmdbId(1))
    thePoint {
      QuestionMemory.admits(poster, Some(failed)) shouldBe false
      QuestionMemory.admits(poster, Some(QuestionMemory.Outcome.Answered)) shouldBe true
      QuestionMemory.admits(film, Some(failed)) shouldBe true
      QuestionMemory.admits(film, None) shouldBe false
    }
  }

  "A question's give-up" should "read a failure only past its kind's failure count, and every other outcome as given up on or not" in {
    val film  = Question.FilmRecord(TmdbId(1))
    val never = failed.copy(attempts = QuestionPolicies.giveUpFailures(film.kind))
    thePoint {
      QuestionMemory.givenUp(film, Some(failed)) shouldBe false
      QuestionMemory.givenUp(film, Some(never)) shouldBe true
      QuestionMemory.givenUp(film, Some(QuestionMemory.Outcome.Absent)) shouldBe true
      QuestionMemory.failedPastGiveUp(film, Some(never)) shouldBe true
      QuestionMemory.failedPastGiveUp(film, Some(QuestionMemory.Outcome.Absent)) shouldBe false
      QuestionMemory.failedPastGiveUp(film, None) shouldBe false
    }
  }

  "The outcomes of held markers" should "read a failure, an answer and a durable non-answer, and leave out a question holding none" in {
    val (failing, answering, absent, none) = (Question.FilmRecord(TmdbId(1)), Question.FilmRecord(TmdbId(2)), Question.FilmRecord(TmdbId(3)), Question.FilmRecord(TmdbId(4)))
    val held = Map(
      "f" -> marker("fetchedAt" -> 100L, "failureWaitMs" -> 50L, "failures" -> 3L),
      "a" -> new BsonDocument("fetchedAt", BsonInt64(100L)).append("outcome", BsonString("answered")),
      "n" -> marker("fetchedAt" -> 100L))
    thePoint {
      QuestionMemory.outcomesOf(Seq(failing -> "f", answering -> "a", absent -> "n", none -> "gone"), held) shouldBe Map(
        failing   -> QuestionMemory.Outcome.Failed(3, Instant.ofEpochMilli(150L), None),
        answering -> QuestionMemory.Outcome.Answered,
        absent    -> QuestionMemory.Outcome.Absent)
    }
  }

  "A host's recovery" should "be read off its health marker, for the hosts holding one" in {
    thePoint {
      QuestionMemory.recoveredAt(Map("a" -> "ma", "b" -> "mb", "c" -> "mc"),
        Map("ma" -> marker("recoveredAtMs" -> 7L), "mb" -> marker("outageSinceMs" -> 5L))) shouldBe Map("a" -> 7L)
    }
  }

  private val first  = Question.FilmRecord(TmdbId(1))
  private val second = Question.FilmRecord(TmdbId(2))

  "The outstanding questions" should "be those never attempted, or failed and due again" in {
    val now   = Instant.parse("2026-12-03T12:00:00Z")
    val known = Map[Question, QuestionMemory.Outcome](
      first  -> QuestionMemory.Outcome.Failed(1, now.minusSeconds(1), None),
      second -> QuestionMemory.Outcome.Answered)
    val third = Question.FilmRecord(TmdbId(3))
    val later = Question.FilmRecord(TmdbId(4))
    thePoint {
      OutstandingQuestions.lost(Set(first, second, third), known, now) shouldBe Set(first, third)
      OutstandingQuestions.lost(Set(later), Map(later -> QuestionMemory.Outcome.Failed(1, now.plusSeconds(1), None)), now) shouldBe Set.empty
    }
  }

  "The renewable records" should "be the live, numeric-id ones, films and people together, oldest first" in {
    val live = Set(TmdbStore.keyOf(TmdbKind.Film, "1"), TmdbStore.keyOf(TmdbKind.Film, "x"), TmdbStore.keyOf(TmdbKind.Person, "9"))
    thePoint {
      QuestionRenewals.renewable(live, Seq("1" -> 30L, "2" -> 10L, "x" -> 5L), Seq("9" -> 20L, "8" -> 1L)) shouldBe
        Vector(Question.Person(TmdbPersonId(9)), Question.FilmRecord(TmdbId(1)))
    }
  }

  "A take explanation's take" should "be the last at or before the moment, else the first after it, with the one before" in {
    def take(at: Long) = HistoryEntry(HistoryEntry.Take, "k", at, None, None, "b")
    val takes = Seq(take(10), take(20), take(30))
    thePoint {
      TakeExplanation.chosen(takes, 25) shouldBe Some((takes(1), Some(takes(0))))
      TakeExplanation.chosen(takes, 5) shouldBe Some((takes(0), None))
      TakeExplanation.chosen(Nil, 5) shouldBe None
    }
  }

  "A coalesced read" should "give each caller its own copy of a document another asked for too" in {
    val doc = new BsonDocument("x", BsonInt32(1))
    val Seq(a, b, c) = CoalescedTmdbDocuments.answered(Seq(Seq("1", "2"), Seq("1"), Seq("3")), Map("1" -> doc, "2" -> doc.clone())).map(_.get)
    thePoint {
      a("1") should not be theSameInstanceAs(doc)
      b("1") should not be theSameInstanceAs(a("1"))
      a.keySet shouldBe Set("1", "2")
      c shouldBe empty
    }
  }

  "A coalesced write" should "be one write unless two requests write one id" in {
    val d = new BsonDocument()
    thePoint {
      CoalescedTmdbDocuments.asOneWrite(Seq(Seq("1" -> d), Seq("2" -> d))).map(_.map(_._1)) shouldBe Some(Seq("1", "2"))
      CoalescedTmdbDocuments.asOneWrite(Seq(Seq("1" -> d), Seq("1" -> d))) shouldBe None
      CoalescedTmdbDocuments.asOneWrite(Nil) shouldBe Some(Nil)
    }
  }

  "A cached film's hits" should "be derived from held answers, read, and kept ones, a film holding none left out" in {
    val derivedFrom = new BsonDocument("hit", TmdbStore.hitDoc(Hit(TmdbId(1), "Lalka", None, Some(1968), 3.0)))
    val read        = Hit(TmdbId(2), "Faraon", None, None, 1.0)
    val hits = CachedTmdbDocuments.hitsOf(Map("3" -> Array.emptyByteArray), Map("1" -> derivedFrom), Map("2" -> read))
    thePoint {
      hits.keySet shouldBe Set("1", "2")
      hits("1").title shouldBe "Lalka"
      hits("2") shouldBe read
    }
  }

  "A store's rewrite" should "stamp a moved value, re-stamp a due unchanged one only when renewing, and skip the rest" in {
    val now    = 10L * 24 * 3600 * 1000
    val old    = new BsonDocument("v", BsonInt32(1)).append(TmdbStore.FetchedAt, BsonInt64(0L)).append(TmdbStore.ChangedAt, BsonInt64(0L))
    def run(renew: Boolean)(change: (String, Option[BsonDocument]) => BsonDocument) = TmdbStore.rewrites(Seq("a", "b"), Map("a" -> old), renew, now)(change)
    val moved = run(renew = true)((_, _) => new BsonDocument("v", BsonInt32(2)))
    thePoint {
      moved.map(r => r.id -> r.moved) shouldBe Seq("a" -> true, "b" -> true)
          moved.head.document.getInt64(TmdbStore.ChangedAt).getValue shouldBe now
      run(renew = true)((id, before) => if (id == "a") before.get else new BsonDocument("v", BsonInt32(1))).map(r => r.id -> r.moved) shouldBe Seq("a" -> false, "b" -> true)
      run(renew = false)((id, before) => if (id == "a") before.get else new BsonDocument("v", BsonInt32(1))).map(r => r.id -> r.moved) shouldBe Seq("b" -> true)
    }
  }

  "A store's history entries" should "name only the values that moved, with what they replaced" in {
    val before  = new BsonDocument("ids", new org.bson.BsonArray()).append(TmdbStore.FetchedAt, BsonInt64(1L))
    val after   = new BsonDocument("ids", new org.bson.BsonArray(java.util.List.of(BsonInt32(1))))
    val entries = TmdbStore.movedEntries(TmdbKind.Query, Seq(TmdbStore.Rewrite("a", after, moved = true), TmdbStore.Rewrite("b", after, moved = false)), Map("a" -> before), 5L, "build")
    thePoint {
      entries.map(e => (e.id, e.at, e.build, e.before.isDefined, e.after.isDefined)) shouldBe Seq(("a", 5L, "build", true, true))
    }
  }

  "A film's partials" should "drop the record until both are held, then file the parsed record" in {
    val local = Json.obj("title" -> "Lalka")
    val one   = TmdbStore.withPartial(Some(new BsonDocument("record", BsonInt32(0))), TmdbStore.Partial.Local, local)
    thePoint {
      one.containsKey("record") shouldBe false
      one.containsKey("local") shouldBe true
      one.containsKey("english") shouldBe false
    }
  }
}
