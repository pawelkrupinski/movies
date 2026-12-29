package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.agreement.HeldFamilyAnswers.silent
import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.{Film, ResolverDecision}
import services.identity.vocabulary.{Question, VoterFamily}
import models.ImdbId
import scala.util.chaining.*
import ratchets.testsupport.ThePoint.thePoint

/** What a cluster's verdict makes of the apply once decided ([[ClusterVerdicts.verdictOf]]): the clean verdicts it meets
 *  counted for the full validation's turn, and the waits of another shape of the cluster dropped. */
class ClusterVerdictsAppliedSpec extends AnyFlatSpec with Matchers {
  private val klondike = Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None)
  private val record   = SourceRecord(klondike, Map("imdb" -> "tt16315948"))
  private val listing  = FilmTable.listing(KinoMuza, "Klondike", year = Some(2022))
  private val model    = ResolverDecision(Seq(listing.key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)()
  private val agreeing = silent ++ Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(family => family -> new HeldFamilyAnswers(family, Map("x" -> record)))

  /** A stage whose answers nothing files, deciding the cluster over three agreeing families. */
  private def stage() = PinnedStage(agreeing, services.identity.NoFilmLookups, new InMemoryAgreementVerdicts, changes = _ => Some(Set.empty))
  private def pass(version: Long) = { val p = new AgreementPass(version, 1); p.validateFrom(0, 1); p }
  /** The cluster decided in the apply `p`, what the apply moved filed as the stage files it once the apply is over. */
  private def decide(s: AgreementStage, p: AgreementPass) = {
    s.pipeline.evidence.version = p.version
    s.pipeline.evidence.answersAfresh()
    s.pipeline.clusterVerdicts.verdictOf(model, "c", Seq(listing), 7L, p).tap(_ => p.moved.foreach(s.pipeline.verdicts.file))
  }

  "A verdict decided afresh" should "be stored and meet no clean verdict, the full validation's turn still to come" in {
    val s = stage()
    val p = pass(1L)
    val verdict = decide(s, p)
    thePoint {
      verdict.flatMap(_.agreed).map(_.families) shouldBe Some(Set(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb))
      (p.moved.toSeq, p.validatesNext) shouldBe ((verdict.toSeq, true))
    }
  }

  "A verdict kept and standing clean" should "count as met clean, moving nothing" in {
    val s = stage()
    val verdict = decide(s, pass(1L))
    val p = pass(2L)
    thePoint {
      (decide(s, p), p.moved.toSeq, p.validatesNext) shouldBe ((verdict, Nil, false))
    }
  }

  "A cluster's wait for another shape of it" should "be dropped, never asked after, once its verdict stands" in {
    val s = stage()
    decide(s, pass(1L))
    s.pipeline.clusterVerdicts.waiting("c") = ClusterWait(0xBAD, Set(Question.Find(ImdbId("tt0000001"))))
    val p = pass(2L)
    decide(s, p)
    thePoint {
      s.pipeline.clusterVerdicts.waiting.get("c") shouldBe None
      p.asked.toSet should not contain Question.Find(ImdbId("tt0000001"))
    }
  }
}
