package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, IdentityCalibration, NoFilmLookups}
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, VoterFamily}
import services.movies.SingleCountryNormalizer

/** A family's verdict ([[FamilyIdentification.verdict]]) is none yet while any answer its resolve reads is a gap: a search
 *  not answered, or a search that found a film whose record is not. */
class FamilyIdentificationGapSpec extends AnyFlatSpec with Matchers {
  private val record   = SourceRecord(Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None), Map("imdb" -> "tt16315948"))
  private val listings = Seq(FilmTable.listing(KinoMuza, "Klondike", year = Some(2022)))
  private val identification = new FamilyIdentification(SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver)
  private def verdictOver(answers: FamilyAnswers) = identification.verdict(listings, FamilyResolveKeys.Source(answers, NoFilmLookups))

  /** `inner`'s searches answered, its records not yet. */
  private final class RecordsPending(inner: FamilyAnswers) extends ForwardingFamilyAnswers(inner) {
    override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = key match {
      case _: FamilyKeys.Record => Answer.Unknown
      case _                    => key.readFrom(inner)
    }
  }

  "A family's verdict" should "be known once its searches and records answer" in {
    verdictOver(new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record))).answered.flatMap(_.pick).map(_.id) shouldBe Some("tt16315948")
  }

  it should "be none yet while a search it asked has no answer" in {
    verdictOver(new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, unanswered = true)) shouldBe Answer.Unknown
  }

  it should "be none yet while the record of a film its search found has no answer" in {
    verdictOver(new RecordsPending(new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record)))) shouldBe Answer.Unknown
  }
}
