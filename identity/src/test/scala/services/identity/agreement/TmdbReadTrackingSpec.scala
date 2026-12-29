package services.identity.agreement

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, Dependency}
import ratchets.testsupport.ThePoint.thePoint

/** What the agreement stage's takes read of TMDB afresh ([[TmdbReadTracking]]): a filing reaches the stage while the
 *  last PUBLISHED apply read it — not what an apply under way has read so far, and not what an earlier apply read. */
class TmdbReadTrackingSpec extends AnyFlatSpec with Matchers {
  private val find  = AgreementStage.FindPrefix + "tt16315948"
  private val lalka = CandidateQuery.Title("lalka")

  "A filing" should "reach the stage once the apply that read it published, and not before" in {
    val reads = new TmdbReadTracking
    reads.begin()
    reads.record(TmdbId(438631)); reads.find(ImdbId("tt16315948")); reads.queried(lalka)
    Seq(AgreementStage.recordReadId(TmdbId(438631)), find, Dependency.searchId(lalka)).map(reads.reads) shouldBe Seq(false, false, false)
    reads.publish()
    thePoint {
      Seq(AgreementStage.recordReadId(TmdbId(438631)), find, Dependency.searchId(lalka)).map(reads.reads) shouldBe Seq(true, true, true)
      Seq(AgreementStage.recordReadId(TmdbId(913760)), AgreementStage.FindPrefix + "tt0000001").map(reads.reads) shouldBe Seq(false, false)
    }
  }

  it should "reach it no more once a later apply published without reading it, the later apply's reads standing until then" in {
    val reads = new TmdbReadTracking
    reads.begin(); reads.record(TmdbId(438631)); reads.queried(lalka); reads.publish()
    reads.begin()
    reads.reads(AgreementStage.recordReadId(TmdbId(438631))) shouldBe true   // the next apply under way: the last one's stand
    reads.record(TmdbId(913760))
    reads.publish()
    thePoint {
      Seq(AgreementStage.recordReadId(TmdbId(438631)), AgreementStage.recordReadId(TmdbId(913760)), Dependency.searchId(lalka)).map(reads.reads) shouldBe
        Seq(false, true, false)
    }
  }

  "A search" should "reach the stage by its own id only while the last published apply read it, and be named unread once it does not" in {
    val reads = new TmdbReadTracking
    val akira = CandidateQuery.Director("Akira Kurosawa")
    reads.begin(); reads.queried(lalka); reads.queried(akira)
    reads.publish() shouldBe empty
    Seq(Dependency.searchId(lalka), Dependency.searchId(akira), Dependency.searchId(CandidateQuery.Title("akira"))).map(reads.reads) shouldBe
      Seq(true, true, false)
    reads.begin(); reads.queried(lalka)
    thePoint {
      reads.publish().toSet shouldBe Set(akira)
      Seq(Dependency.searchId(lalka), Dependency.searchId(akira)).map(reads.reads) shouldBe Seq(true, false)
    }
  }
}
