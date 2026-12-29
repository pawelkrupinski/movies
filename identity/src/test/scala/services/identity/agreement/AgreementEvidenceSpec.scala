package services.identity.agreement

import models.{ImdbId, KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, Question, VoterFamily}
import services.identity.{FilmTable, IdentityCalibration, NoFilmLookups}
import services.movies.SingleCountryNormalizer

import scala.collection.mutable

/** What the stage's evidence says of the questions it was asked and the answers it holds, as the apply under way and a
 *  unit of work's own snapshot read them. */
class AgreementEvidenceSpec extends AnyFlatSpec with Matchers {
  private val record  = Question.FilmRecord(TmdbId(913760))
  private val listing = FilmTable.listing(KinoMuza, "Lalka", year = Some(2025))

  /** An evidence whose attempts are `attempted`, as the stage's sources report them. */
  private def evidence(attempted: mutable.Set[Question]): AgreementEvidence =
    AgreementStageFixture(HeldFamilyAnswers.silentIn(VoterFamily.Imdb), NoFilmLookups, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(Some(TmdbId(1))), new InMemoryAgreementVerdicts, clock = _root_.tools.SpecClock.Pinned,
      attempted = attempted.contains).pipeline.evidence

  "the evidence" should "hand the apply's posters and TMDB finds through its answers" in {
    val held = evidence(mutable.Set.empty)
    held.tmdbOf(ImdbId("tt1")) shouldBe Answer.Known(Some(TmdbId(1)))
    held.posters shouldBe held.answers.posters
  }

  it should "say a question was attempted, and tried, once its sources report it so; a non-family question is answered by no family" in {
    val attempted = mutable.Set.empty[Question]
    val held      = evidence(attempted)
    val now       = held.snapshot()
    (held.wasAttempted(record), held.wasTried(record), held.over(now).wasAttempted(record), held.over(now).wasTried(record)) shouldBe (false, false, false, false)
    attempted += record
    (held.wasAttempted(record), held.wasTried(record), held.over(now).wasAttempted(record), held.over(now).wasTried(record)) shouldBe (true, true, true, true)
    held.answered(record) shouldBe false
    held.over(now).answers shouldBe now
  }

  it should "read every family's verdict over a cluster, in the families' order, as the apply's answers hold them" in {
    val held = evidence(mutable.Set.empty)
    held.verdictsOf(Seq(listing), mutable.Set.empty[Question], mutable.Map.empty) should have size held.families.size.toLong
    held.families shouldBe Seq(VoterFamily.Imdb)
  }

  it should "name the calibration it scores under as a verdict's rules do" in {
    val named = evidence(mutable.Set.empty).calibrationVersion
    (named, named.nonEmpty) shouldBe ((IdentityCalibration.resolver.##.toString, true))
  }

  it should "say a family's question is answered once that family holds an answer, as the apply's and as a snapshot's" in {
    val held   = evidence(mutable.Set.empty)
    val asked  = Question.Family(VoterFamily.Imdb, "title|Klondike")
    val absent = Question.Family(VoterFamily.Wiki, "title|Klondike")
    (held.answered(asked), held.answered(asked, held.snapshot()), held.answered(absent), held.answered(absent, held.snapshot())) shouldBe ((true, true, false, false))
  }

  it should "track among the apply's reads the TMDB records and searches a kept receipt read, and no other read" in {
    val held   = evidence(mutable.Set.empty)
    val query  = services.identity.vocabulary.CandidateQuery.Title("Klondike")
    val reads  = Map[services.identity.vocabulary.Dependency, Long](
      services.identity.vocabulary.Dependency.Lookup(services.identity.vocabulary.Dependency.Via.Tmdb, services.identity.vocabulary.Dependency.Aspect.Answer, record) -> 1L,
      services.identity.vocabulary.Dependency.Lookup(services.identity.vocabulary.Dependency.Via.Tmdb, services.identity.vocabulary.Dependency.Aspect.Answer, Question.Candidate(query)) -> 2L,
      services.identity.vocabulary.Dependency.Year -> 2026L)
    held.tmdbReads.begin()
    held.tracked(reads)
    held.tmdbReads.publish()
    (held.tmdbReads.reads(AgreementStage.recordReadId(TmdbId(913760))), held.tmdbReads.reads(services.identity.vocabulary.Dependency.searchId(query)),
      held.tmdbReads.reads(AgreementStage.recordReadId(TmdbId(1)))) shouldBe ((true, true, false))
  }

  it should "drop the families' verdicts an apply did not read again, once they went unused for the kept applies" in {
    val held = evidence(mutable.Set.empty)
    def read() = held.verdictsOf(Seq(listing), mutable.Set.empty[Question], mutable.Map.empty)
    read(): Unit
    val resolved = held.familyVerdicts.resolved
    read(): Unit
    held.familyVerdicts.resolved shouldBe resolved
    (0 to FamilyVerdicts.KeptApplies).foreach(_ => held.applied())
    read(): Unit
    held.familyVerdicts.resolved should be > resolved
  }
}
