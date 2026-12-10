package services.identity
package adapters

import models.{ImdbId, TmdbId}
import services.tasks.WorkerId

import services.agreementasks.AgreementQuestions
import services.tmdb.{InMemoryTmdbDocuments, OutstandingQuestions, QuestionMemory}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.VoterFamily
import tools.MutableClock

import java.time.{Duration, Instant}
import services.identity.vocabulary.Question

/** A question the stage waits on that was handed to the queue and never attempted holds its cluster under the settle
 *  rule (docs/design/identity-questions.md, step 4): the reaper asks it again, and a failed one past its retry, and
 *  leaves alone what was answered, durably unanswered or is still inside its wait. */
class OutstandingQuestionsSpec extends AnyFlatSpec with Matchers {
  private val (lost, answered, absent, failed) = (Question.Family(VoterFamily.Imdb, "title|Lalka"), Question.Family(VoterFamily.Wiki, "title|Lalka"),
    Question.Family(VoterFamily.Filmweb, "title|Lalka"), Question.Find(ImdbId("tt0063208")))

  "the outstanding questions" should "be the open ones never attempted, and those failed past their retry, asked again" in {
    val clock  = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    memory.answered(Seq(answered), clock.instant()); memory.unanswered(Seq(absent), clock.instant()); memory.failed(Seq(failed), clock.instant())
    var open  = Set[Question](lost, answered, absent, failed, Question.FilmRecord(TmdbId(7)))   // a model question is not the reaper's
    val asked = scala.collection.mutable.ArrayBuffer.empty[Set[Question]]
    val reaper = new OutstandingQuestions(() => open, memory, (q, _) => { asked += q; services.tasks.Enqueued(1, 0) }, clock)
    reaper.reask().outstanding shouldBe 1
    asked.toSeq shouldBe Seq(Set(lost))                       // the failed find still inside its 5-minute wait
    clock.advance(Duration.ofMinutes(5))
    reaper.outstanding(clock.instant()) shouldBe Set(lost, failed)           // past its retry: asked again too
    open = Set.empty
    asked.clear()
    reaper.reask().outstanding shouldBe 0                                 // a quiet tick asks nothing
    asked shouldBe empty
  }

  it should "queue again a question whose task was lost, and one still queued not twice" in {
    val clock  = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    var queue  = new services.tasks.InMemoryTaskQueue
    val reaper = new OutstandingQuestions(() => Set(lost), memory, (questions, now) => AgreementQuestions.enqueue(queue, questions, memory, now), clock)
    def queued() = Iterator.continually(queue.claim(WorkerId("w"), scala.concurrent.duration.Duration(1, "minute"), clock.instant())).takeWhile(_.isDefined)
      .flatten.toSeq.flatMap(AgreementQuestions.questionsOf)
    AgreementQuestions.enqueue(queue, Set(lost), memory, clock.instant())
    reaper.reask()
    queued() shouldBe Seq(lost)                               // still queued: not queued twice
    queue = new services.tasks.InMemoryTaskQueue              // the queue wiped, its task lost: nothing attempted — asked again
    reaper.reask()
    queued() shouldBe Seq(lost)
  }

  // AgreementQuestions.enqueue dropped the queue's answer, so a re-ask whose every enqueue the queue could not take
  // (EnqueueResult.Failed) completed the tick, and the question held its cluster with no alert to say so.
  it should "say a re-ask whose enqueue failed did not complete" in {
    val clock  = new MutableClock(Instant.parse("2026-10-24T12:00:00Z"))
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val queue  = new services.tasks.FailingEnqueueTaskQueue
    val reaper = new OutstandingQuestions(() => Set(lost), memory, (questions, now) => AgreementQuestions.enqueue(queue, questions, memory, now), clock)
    reaper.reask() shouldBe OutstandingQuestions.Reasked(1, services.tasks.Enqueued(added = 0, failed = 1))
    reaper.reask().enqueued.run shouldBe tools.TickRun.Incomplete
    queue.failing.set(false)
    reaper.reask().enqueued.run shouldBe tools.TickRun.Completed
  }
}
