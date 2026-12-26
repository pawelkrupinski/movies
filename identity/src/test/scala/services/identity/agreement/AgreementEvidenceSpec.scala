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
}
