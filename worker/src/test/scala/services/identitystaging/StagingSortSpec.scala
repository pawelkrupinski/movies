package services.identitystaging

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Resolution, ResolverDecision, WaitingOn}
import services.identity.staging.StagingEvent
import services.identity.TakeChange

/** How a publish sorts a resolution's clusters against the events since the last one. */
class StagingSortSpec extends AnyFlatSpec with Matchers {
  "A cluster's first wait" should "be the one the digest keeps, and its last settling the one it ends by" in {
    val digest = StagingSort.EventDigest.of(Seq(
      StagingEvent.Waiting("c", 10, Set.empty), StagingEvent.Waiting("c", 20, Set.empty),
      StagingEvent.Settled("c", 30), StagingEvent.Settled("c", 40)))
    digest.startedOf(StagingSnapshots.keyOfId("c")).at shouldBe 10
    digest.endedOf shouldBe Map(StagingSnapshots.keyOfId("c") -> 40L)
  }

  "The clusters of changed listings" should "be looked up for those changed alone" in {
    val one      = ListingKey.Published("Kino Muza", "Diuna", None, Nil)
    val other    = ListingKey.Published("Rialto", "Belle", None, Nil)
    val decisions = Seq(ResolverDecision(Seq(one), None, 0.5, ResolverDecision.Basis.NoEvidence, Nil)(),
      ResolverDecision(Seq(other), None, 0.5, ResolverDecision.Basis.NoEvidence, Nil)())
    val sort     = new StagingSort(_ => WaitingOn.model(decisions.head), d => d.members.head.venue)
    val change   = StagingEvent.Changed(TakeChange(one, None, None, Some(TmdbId(5))), 1, 0)
    val sorted   = sort(Resolution(decisions, 2, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty), Map.empty, StagingSort.EventDigest.of(Seq(change)))
    sorted.clusterOf.toMap shouldBe Map(one -> decisions.head)
  }
}
