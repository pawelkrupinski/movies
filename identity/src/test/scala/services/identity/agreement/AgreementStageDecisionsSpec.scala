package services.identity.agreement

import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, ModelResolution}
import services.identity.measures.ResolverDecision
import services.identity.staging.StagingEvent
import services.identity.vocabulary.{PosterAnswers, Question}

/** The agreement stage's decisions, as values over what it read -- no stage, store or clock: the staging events of one
 *  apply's waits ([[AgreementStage.waitEvents]]) and whether an apply hands the last one's result back
 *  ([[AgreementStage.reused]]). */
class AgreementStageDecisionsSpec extends AnyFlatSpec with Matchers {
  private val record = Question.Record(913760)
  private val Now    = 5000L

  private def pass() =
    new AgreementPass(1L, 1, new AgreementPass.Read(new AgreementSources.PosterSource with AgreementSources.FamilySource {
      val posters = PosterAnswers.Silent; val families = Map.empty }, None))

  "One apply's waits" should "start a wait at its inline ask, settle one asked and decided within it, and name each merge" in {
    val p = pass()
    p.inline("b") = (1000L, Set(record))   // asked inline, still waiting after: its wait began at the ask
    p.inline("c") = (2000L, Set(record))   // asked inline and decided within the apply
    p.merged += ("a" -> "z")
    AgreementStage.waitEvents(before = Set.empty, after = Set("a", "b"), p, Now, _ => Set(record)) shouldBe Vector(
      StagingEvent.Waiting("a", Now, Set(record)), StagingEvent.Waiting("b", 1000L, Set(record)),
      StagingEvent.Waiting("c", 2000L, Set(record)), StagingEvent.Settled("c", Now),
      StagingEvent.Merged("a", "z", Now))
  }

  it should "settle a cluster that waits no more only when the apply read it, never one gone" in {
    val p = pass()
    p.seen += "read"
    AgreementStage.waitEvents(before = Set("read", "gone"), after = Set.empty, p, Now, _ => Set.empty) shouldBe
      Vector(StagingEvent.Settled("read", Now))
  }

  "An apply of the same decisions" should "hand the last result back only when nothing since asks to read again" in {
    val model  = ResolverDecision(Seq(FilmTable.listing(KinoMuza, "Klondike").key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)()
    val agreed = model.copy(film = Some(913760))(model.trace)
    val (was, came) = (ModelResolution.of(model), ModelResolution.of(agreed))
    val quiet  = AgreementStage.Since(reread = false, attempted = false, unread = false, holdDue = false)
    AgreementStage.reused(Some((was, 3L, came)), quiet, 3L, ModelResolution.of(model)).map(_.decisions) shouldBe Some(Seq(agreed))
    AgreementStage.reused(Some((was, 3L, came)), quiet.copy(holdDue = true), 3L, was) shouldBe None
    AgreementStage.reused(Some((was, 3L, came)), quiet, 4L, was) shouldBe None
    val other  = ModelResolution.of(ResolverDecision(Seq(FilmTable.listing(Multikino, "Klondike").key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)())
    AgreementStage.reused(Some((was, 3L, came)), quiet, 3L, other) shouldBe None
    AgreementStage.reused(None, quiet, 3L, was) shouldBe None
  }
}
