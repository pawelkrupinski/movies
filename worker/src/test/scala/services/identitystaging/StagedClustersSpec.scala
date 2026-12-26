package services.identitystaging

import models.{ImdbId, ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Resolution, ResolverDecision}
import services.identity.staging.{StagedCluster, StagedQuestion, StagedTake}
import services.identity.vocabulary.Question
import services.tmdb.QuestionMemory

/** A cluster that stopped waiting keeps how many of its questions were ever attempted, however the memory tells them now. */
class StagedClustersSpec extends AnyFlatSpec with Matchers {
  private val find    = Question.Find(ImdbId("tt1160419"))
  private val reading = new StagingReading(Resolution(Nil, 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty), _ => None, _ => Nil)

  private def waiting(attempted: Int) = StagedCluster("k", Nil, 1, StagedTake(None, None, "NoEvidence", 0.0), 0, onTmdb = false,
    Seq(StagedQuestions.of(find, Map.empty)), 1, attempted, since = 1)

  "A resolved cluster" should "keep the most questions it was seen attempted, or the memory now tells attempted" in {
    val unasked  = StagedClusters.resolvedOf(waiting(attempted = 5), None, reading, 9, Map.empty)
    val answered = StagedClusters.resolvedOf(waiting(attempted = 0), None, reading, 9, Map(find -> QuestionMemory.Outcome.Answered))
    unasked.attempted shouldBe 5
    answered.attempted shouldBe 1
    answered.questions.map(_.outcome) shouldBe Seq(StagedQuestion.Answered)
  }

  it should "be regrouped when no decision of the cluster is left, and settled with its take when one is" in {
    val decision = ResolverDecision(Seq(ListingKey.Published("Kino Muza", "Diuna", None, Nil)), Some(TmdbId(5)), 0.9, ResolverDecision.Basis.Agreed, Nil)()
    StagedClusters.resolvedOf(waiting(0), None, reading, 9, Map.empty).resolution shouldBe Some(StagedCluster.Regrouped)
    val settled = StagedClusters.resolvedOf(waiting(0), Some(decision), reading, 9, Map.empty)
    (settled.resolution, settled.resolvedAt, settled.take.film) shouldBe ((Some(StagedCluster.Settled), Some(9L), Some(TmdbId(5))))
  }
}
