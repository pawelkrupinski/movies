package services.identity.agreement

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import models.{Multikino, TmdbId}
import services.identity.{FilmTable, ModelResolution}
import services.identity.agreement.HeldFamilyAnswers.silent
import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.ResolverDecision
import services.identity.measures.ResolverDecision.Basis

/** What the pipeline forgets of the clusters and decisions an apply no longer holds ([[AgreementPipeline.forgetGone]]). */
class AgreementPipelineForgetSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val listing = FilmTable.listing(Multikino, "Lalka")
  private def decision(film: Int) = ResolverDecision(Seq(listing.key), Some(TmdbId(film)), 0.9, Basis.OwnMatch, Seq("own match"))()

  "The pipeline" should "keep the waits and candidates of the clusters an apply read, and forget those of the clusters it did not" in {
    val p    = PinnedStage(silent, lalkas, new InMemoryAgreementVerdicts).pipeline
    val wait = ClusterWait(1L, Set.empty)
    Seq("seen", "gone").foreach { id =>
      p.clusterVerdicts.waiting(id) = wait
      p.takes.takeWaits(id) = wait
      p.candidates.clusters.candidateFilms.put(id, ClusterCandidates.CandidateFilms(1L, Nil, None, Map.empty))
    }
    val pass = new AgreementPass(1L, 5)
    pass.seen += "seen"
    p.forgetGone(ModelResolution.of(decision(1001)), pass)
    (p.clusterVerdicts.waiting.keySet, p.takes.takeWaits.keySet, p.candidates.clusters.candidateFilms.keys.toSet) shouldBe
      ((Set("seen"), Set("seen"), Set("seen")))
  }

  it should "forget what it read of a decision the resolution no longer holds" in {
    val p            = PinnedStage(silent, lalkas, new InMemoryAgreementVerdicts).pipeline
    val (kept, gone) = (decision(1001), decision(1002))
    Seq(kept, gone).foreach(d => p.caches.digested.put(d, AgreementEvidence.Cluster("k", Seq(listing), 1L)))
    p.forgetGone(ModelResolution.of(kept), new AgreementPass(1L, 5))
    p.caches.digested.size shouldBe 1
    p.caches.digested.containsKey(kept) shouldBe true
  }
}
