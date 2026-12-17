package services.identity.agreement

import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.agreement.StageWaits.{waitingOf, ClusterWait}
import services.identity.measures.{ResolverDecision, WaitingOn}
import services.identity.vocabulary.{Dependency, Question}
import tools.ThePoint.thePoint

/** [[StageWaits.waitingOf]] and [[Dependency.readQuestion]]: what a decision waits on, decided from the waits kept, with the attempted ones dropped. */
class StageWaitsPureSpec extends AnyFlatSpec with Matchers {
  private val decision = ResolverDecision(Seq(FilmTable.listing(KinoMuza, "Klondike").key), None, 0.5, ResolverDecision.Basis.OwnMatch, Nil, unanswered = 2)()
  private val (record, other, held) = (Question.Record(TmdbId(1)), Question.Record(TmdbId(2)), Question.Record(TmdbId(3)))
  private def unread: Question => Boolean = fail("tried was read")

  "A decision no cluster, correction or standing take waits on" should "wait on the model's gaps alone, reading nothing of the answers" in {
    thePoint {
      waitingOf(decision, None, None, None, unread) shouldBe WaitingOn.model(decision)
    }
  }

  "A decision waited on" should "wait on every kept wait, minus the questions attempted, and on TMDB where its fill is blind" in {
    val got = waitingOf(decision, Some(ClusterWait(1L, Set(record, other), blindAt = Some(5L))), Some(ClusterWait(1L, Set(other))),
      Some(StandingTakes.Hold(Set(held), decision.members)), _ == other)
    thePoint {
      got shouldBe WaitingOn(2, Set(record, held), WaitingOn.TmdbWait.Waiting)
    }
  }

  "A dependency" should "name the question of an answer, an attempt or a lookup, and none for a question asked, the year or an unparsed id" in {
    thePoint {
      Dependency.Attempted(record).readQuestion shouldBe Some(record)
      Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, record).readQuestion shouldBe Some(record)
      Dependency.Asked(record).readQuestion shouldBe None
      Dependency.Year.readQuestion shouldBe None
      Dependency.Unparsed("x").readQuestion shouldBe None
    }
  }
}
