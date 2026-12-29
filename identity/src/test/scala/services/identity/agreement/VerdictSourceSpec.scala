package services.identity.agreement

import models.Multikino
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.FilmTable
import services.identity.vocabulary.{Dependency, Question, VoterFamily}

/** What a cluster's verdict reads of the stage as it is decided in rounds ([[VerdictSource]]), and the keys that read it. */
class VerdictSourceSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val listing  = FilmTable.listing(Multikino, "Lalka")
  private val imdbTitle: Question.Family = Question.Family(VoterFamily.Imdb, "title|Lalka")
  private val wikiTitle: Question.Family = Question.Family(VoterFamily.Wiki, "title|Lalka")

  private def sourceOf(found: Option[StoredVerdict], families: Map[VoterFamily, FamilyAnswers], attempted: Question => Boolean = _ => false): VerdictSource = {
    val p = PinnedStage(families, lalkas, new InMemoryAgreementVerdicts, attempted = attempted).pipeline
    new VerdictSource(p.evidence, p.verdicts, p.inline, p.clusterVerdicts, "k", Seq(listing), 1L, found, new AgreementPass(1L, 5))
  }
  private val imdbOnly = HeldFamilyAnswers.silentIn(VoterFamily.Imdb)

  "a cluster's verdict source" should "say each of its gaps answered only once every family it names has answered it" in {
    val source = sourceOf(None, imdbOnly)
    (source.answered(Set(imdbTitle)), source.answered(Set(imdbTitle, wikiTitle)), source.answered(Set.empty)) shouldBe ((true, false, true))
    (ResolveKeys.AllAnswered(Set(imdbTitle)).readFrom(source), ResolveKeys.AllAnswered(Set(wikiTitle)).readFrom(source)) shouldBe ((true, false))
  }

  it should "say a question was attempted as the stage's attempts say" in {
    val attempted = sourceOf(None, imdbOnly, _ == imdbTitle)
    (attempted.wasAttempted(imdbTitle), attempted.wasAttempted(wikiTitle)) shouldBe ((true, false))
  }

  it should "name the questions a found verdict's families never answered, and none for none found" in {
    val unanswered = StoredVerdict("k", 1L, Map(Dependency.Answer(imdbTitle) -> Dependency.Unanswered), None)
    val stale      = Map[VoterFamily, FamilyAnswers](VoterFamily.Imdb -> new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, stale = true))
    val source     = sourceOf(Some(unanswered), stale)
    (source.unreached, ReceiptKeys.Unreached.readFrom(source)) shouldBe ((Set[Question](imdbTitle), Set[Question](imdbTitle)))
    sourceOf(None, stale).unreached shouldBe empty
    sourceOf(Some(unanswered), imdbOnly).unreached shouldBe empty
  }
}
