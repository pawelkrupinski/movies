package services.identitymodel

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.ResolverDecision
import services.identity.vocabulary.Question
import services.identitymodel.ModelInputGate.Held
import ratchets.testsupport.ThePoint.thePoint

/** A new listing the input gate holds is shown beside the model's decisions as its own, Pending on its questions. */
class ModelSnapshotsSpec extends AnyFlatSpec with Matchers {
  private val listing = ListingFixtures.listing(1)

  "a held new listing's decision" should "decide only itself, no film, and say how many questions it waits on" in {
    val waits    = Set[Question](Question.FilmRecord(TmdbId(1)), Question.FilmRecord(TmdbId(2)))
    val decision = ModelSnapshots.waiting(Held("Helios", listing, None, waits, 0L))
    decision.members shouldBe Seq(listing.key)
    decision.film shouldBe None
    thePoint {
      decision.explanation shouldBe Seq("held: 2 question(s) of its own not answered yet")
      (decision.basis, decision.unanswered, decision.awaits) shouldBe (ResolverDecision.Basis.NoEvidence, 2, waits)
    }
  }
}
