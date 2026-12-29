package services.identity.agreement

import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.agreement.HeldFamilyAnswers.silent
import services.identity.measures.{Film, ResolverDecision}
import services.identity.vocabulary.{PosterAnswers, PosterQuestion, Question, VoterFamily}
import ratchets.testsupport.ThePoint.thePoint

/** What a cluster's take changes once decided ([[AgreementTakes.Took]]): the wait it keeps, a poster's veto, and what
 *  [[AgreementTakes.applied]] makes of them in the apply's pass, over a cluster the families' verdict names no film for. */
class AgreementTakesWaitsSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val listing  = FilmTable.listing(Multikino, "Lalka").copy(poster = Some(venuePoster))
  private val model    = ResolverDecision(Seq(listing.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)()
  private val cluster  = AgreementEvidence.Cluster("c", Seq(listing), 7L)
  private val verdict  = StoredVerdict("c", 7L, Map.empty, None)

  private def takes(posters: PosterAnswers) =
    PinnedStage(silent, lalkas, new InMemoryAgreementVerdicts, tmdb = Some(lalkas), posters = posters).pipeline.takes

  "A cluster with no verdict" should "stay as the model left it, waiting on nothing, vetoed by none, and change nothing of the pass" in {
    val t    = takes(PosterAnswers.Silent)
    val took = t.verdictTake(model, cluster, Seq(listing), None, _ => None)
    val pass = new AgreementPass(1L, 1)
    t.applied("c", took, pass) shouldBe model
    thePoint {
      (took.waiting, took.vetoed, took.asked) shouldBe ((None, false, Set.empty))
      pass.posterVetoed shouldBe 0
    }
  }

  "A verdict that agrees on no film" should "keep the cluster waiting on a poster not hashed, vetoed by none" in {
    val t    = takes(new HeldPosters(Map.empty, Map.empty))
    val took = t.verdictTake(model, cluster, Seq(listing), Some(verdict), _ => None)
    took.decision shouldBe model
    thePoint {
      (took.vetoed, took.waiting.map(_.listings), took.asked.contains(Question.Poster(PosterQuestion.Venue(venuePoster)))) shouldBe ((false, Some(7L), true))
    }
  }

  it should "keep no wait once a take decided it, whatever else it asked" in {
    val t    = takes(postersNaming1001())
    val took = t.verdictTake(model, cluster, Seq(listing), Some(verdict), _ => None)
    thePoint {
      (took.decision.film.map(_.value), took.vetoed, took.waiting) shouldBe ((Some(1001), false, None))
    }
  }

  it should "keep no wait where nothing is asked and nothing takes a film" in {
    val bare = FilmTable.listing(KinoMuza, "Nobody").copy(poster = None)
    val at   = ResolverDecision(Seq(bare.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)()
    val took = takes(new HeldPosters(Map.empty, Map.empty)).verdictTake(at, AgreementEvidence.Cluster("n", Seq(bare), 9L), Seq(bare), Some(StoredVerdict("n", 9L, Map.empty, None)), _ => None)
    thePoint {
      (took.decision eq at, took.waiting) shouldBe ((true, None))
    }
  }

  "A verdict agreeing on a film" should "keep the cluster pending on a poster not hashed, vetoed by none" in {
    val agreed = StoredVerdict("c", 7L, Map.empty, Some(AgreedFilm(Set(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb),
      SourceRecord(Film("Lalka", None, Nil, Some(2026), Some(120), None, None, None), Map("tmdb" -> "1001")), Map.empty)))
    val took = takes(new HeldPosters(Map.empty, Map.empty)).verdictTake(model, cluster, Seq(listing), Some(agreed), _ => None)
    thePoint {
      (took.decision eq model, took.vetoed, took.waiting.map(_.listings)) shouldBe ((true, false, Some(7L)))
    }
  }

  "A verdict naming a piece of the billing" should "take no film, explained by the piece, vetoed by none" in {
    val took = takes(PosterAnswers.Silent).verdictTake(model, cluster, Seq(listing), Some(verdict), _ => Some("no film: one piece of the billing"))
    thePoint {
      (took.decision.explanation.last, took.vetoed, took.waiting) shouldBe (("no film: one piece of the billing", false, None))
    }
  }
}
