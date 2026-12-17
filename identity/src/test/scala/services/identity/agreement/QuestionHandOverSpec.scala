package services.identity.agreement

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.Question

import scala.collection.mutable
import tools.ThePoint.thePoint

/** The agreement stage's questions on their way to the queue ([[QuestionHandOver]]): each handed to `ask` once per
 *  families' version, and an attempt since — told by the question memory's marks — what reads the decisions again. */
class QuestionHandOverSpec extends AnyFlatSpec with Matchers {
  private val (find, record) = (Question.Find(ImdbId("tt16315948")), Question.Record(TmdbId(438631)))

  "A question met again at the same version" should "be handed to ask once, and again once the version moved" in {
    val asked    = mutable.ArrayBuffer.empty[Set[Question]]
    val handOver = new QuestionHandOver(asked += _, None, _ => true)
    handOver.handOver(Set(find), version = 1, tried = _ => false)
    handOver.handOver(Set(find, record), version = 1, tried = _ => false)
    handOver.handOver(Set(find, record), version = 1, tried = _ => false)
    handOver.handOver(Set(find), version = 2, tried = _ => false)
    thePoint {
      asked.toSeq shouldBe Seq(Set(find), Set(record), Set(find))
      handOver.wanted shouldBe Set(find)
    }
  }

  "The questions awaited" should "be those not tried when handed over, and one tried since read the decisions again" in {
    var tried    = Set(record)
    val handOver = new QuestionHandOver(_ => (), None, _ => true)
    handOver.handOver(Set(find, record), version = 1, tried = tried)
    handOver.awaiting shouldBe Set(find)
    handOver.attemptedSince(tried) shouldBe false
    tried += find
    thePoint {
      handOver.attemptedSince(tried) shouldBe true
    }
  }

  "The question memory's marks" should "spare reading the awaited questions while none was marked since" in {
    var marks    = 0L
    var read     = 0
    val handOver = new QuestionHandOver(_ => (), Some(() => marks), _ => true)
    val tried: Question => Boolean = { _ => read += 1; false }
    handOver.handOver(Set(find), version = 1, tried = tried)
    read = 0
    handOver.attemptedSince(tried) shouldBe false
    read shouldBe 0
    marks += 1
    thePoint {
      handOver.attemptedSince(tried) shouldBe false   // marked, but not one of these: read once, then spared again
      handOver.attemptedSince(tried) shouldBe false
      read shouldBe 1
    }
  }

  // R1, every wait ends (the owner, 2026-12-04): a question whose ask failed waits in its backoff until it is answered or
  // given up on after its tries -- then it is final data, and the decisions waiting on it are read again
  "A question failed and given up on since" should "read the decisions again: its wait ended" in {
    var givenUp  = Set.empty[Question]
    val handOver = new QuestionHandOver(_ => (), None, question => givenUp(question))
    handOver.handOver(Set(find, record), version = 1, tried = Set(find, record))
    handOver.awaiting shouldBe Set(find, record)
    handOver.attemptedSince(_ => true) shouldBe false
    givenUp += record
    handOver.attemptedSince(_ => true) shouldBe true
    handOver.handOver(Set(find, record), version = 1, tried = Set(find, record))
    thePoint {
      handOver.awaiting shouldBe Set(find)
    }
  }
}
