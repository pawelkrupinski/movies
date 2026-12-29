package services.identity.agreement

import models.{ImdbId, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, ModelResolution}
import services.identity.agreement.HeldFamilyAnswers.silent
import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.ResolverDecision
import services.identity.measures.ResolverDecision.Basis
import services.identity.vocabulary.Question
import ratchets.testsupport.ThePoint.thePoint

/** What the stage's corrections of the model's takes decide and change ([[AgreementCorrections]]): which takes may be
 *  corrected, and the verdicts and waits a correction read afresh files, as values the apply keeps. */
class AgreementCorrectionsStateSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val listing   = FilmTable.listing(Multikino, "Lalka").copy(poster = Some(venuePoster))
  private val listingOf = Map(listing.key -> listing).get
  private def decision(film: Option[TmdbId] = Some(TmdbId(1001)), basis: Basis = Basis.OwnMatch, members: Seq[models.ListingKey] = Seq(listing.key)) =
    ResolverDecision(members, film, 0.9, basis, Seq("own match"))()
  private def stage() = PinnedStage(silent, lalkas, new InMemoryAgreementVerdicts, tmdb = Some(lalkas), posters = postersNaming1001())

  "A model take" should "be correctable only as a film its own rules or its pool matched, over listings" in {
    val corrections = stage().pipeline.corrections
    def verdict(d: ResolverDecision) = (corrections.correctable(d), corrections.correctability(d))
    verdict(decision()) shouldBe ((true, AgreementCorrections.Correctable.Yes))
    verdict(decision(basis = Basis.PooledMatch)) shouldBe ((true, AgreementCorrections.Correctable.Yes))
    verdict(decision(film = None)) shouldBe ((false, AgreementCorrections.Correctable.No))
    verdict(decision(members = Nil)) shouldBe ((false, AgreementCorrections.Correctable.No))
    thePoint {
      verdict(decision(basis = Basis.BelowThreshold)) shouldBe ((false, AgreementCorrections.Correctable.No))
    }
  }

  "A correction read afresh" should "be filed, moved with the apply, once; read again to the same it moves nothing" in {
    val s           = stage()
    val corrections = s.pipeline.corrections
    val model       = decision()
    val first       = new AgreementPass(1L, 5)
    corrections.corrected(model, listingOf, "k", first)
    first.moved.map(_.id) shouldBe Seq("k")
    s.pipeline.verdicts.uncheck("k")
    val again = new AgreementPass(2L, 5)
    corrections.corrected(model, listingOf, "k", again)
    thePoint {
      again.moved shouldBe empty
      again.freshLeft shouldBe true
    }
  }

  it should "not carry the wait of another shape of the take, asked of nothing" in {
    val s           = stage()
    val corrections = s.pipeline.corrections
    val model       = ModelResolution.of(decision())
    s.apply(model, listingOf, version = 1)
    val key         = s.pipeline.verdicts.memo.keys.toSeq.head
    corrections.correctionWaits(key) = ClusterWait(0xBAD, Set(Question.Find(ImdbId("tt0000001"))))
    val pass        = new AgreementPass(2L, 5)
    corrections.corrected(model.decisions.head, listingOf, key, pass)
    thePoint {
      corrections.correctionWaits.get(key) shouldBe None
      pass.asked.toSet should not contain Question.Find(ImdbId("tt0000001"))
    }
  }

  "A take's shape" should "be new only once the first pass is over, an inline ask is wired, and no correction or inline ask holds it" in {
    val s       = PinnedStage(silent, lalkas, new InMemoryAgreementVerdicts, tmdb = Some(lalkas), posters = postersNaming1001(), askNow = (_, _) => ())
    val p       = s.pipeline
    val model   = decision()
    val digest  = StoredCorrection.digestOf(model, listingOf)
    def source   = new CorrectionSource(p.evidence, p.candidates, p.verdicts, p.inline, model, listingOf, "k", digest, new AgreementPass(1L, 5))
    def newShape = source.newShape
    p.inline.firstPass = true
    val first = newShape
    p.inline.firstPass = false
    val fresh = newShape
    val keyed = CorrectionKeys.NewShape.readFrom(source)
    p.inline.asked += digest
    val asked = newShape
    p.inline.asked -= digest
    p.verdicts.file(StoredVerdict("k", digest, Map.empty, None, correction = Some(StoredCorrection(None, None, waiting = false))))
    thePoint {
      (first, fresh, keyed, asked, newShape) shouldBe ((false, true, true, false, false))
    }
  }
}
