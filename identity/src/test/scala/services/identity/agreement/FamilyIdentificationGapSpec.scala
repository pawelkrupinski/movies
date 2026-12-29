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

  "A family's verdict" should "be known once its searches and records answer" in {
    verdictOver(new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record))).answered.flatMap(_.pick).map(_.id) shouldBe Some("tt16315948")
  }

  it should "be none yet while a search it asked has no answer" in {
    verdictOver(new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, unanswered = true)) shouldBe Answer.Unknown
  }

  it should "be none yet while the record of a film its search found has no answer" in {
    verdictOver(new RecordsPendingFamilyAnswers(new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record)))) shouldBe Answer.Unknown
  }

  it should "be none yet while the record of one of two films its search found has no answer" in {
    val other = SourceRecord(Film("Klondike", None, Nil, Some(1990), Some(100), Some(Seq("Maryna Er Gorbach")), None, None), Map("imdb" -> "tt0000001"))
    val held  = new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record, "tt0000001" -> other))
    val pending = new ForwardingFamilyAnswers(held) {
      override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = key match {
        case read: FamilyKeys.Record if read.id == "tt0000001" => Answer.Unknown
        case _                                                  => super.around(key)
      }
    }
    verdictOver(pending) shouldBe Answer.Unknown
  }

  it should "carry every record its resolve read, the one it took among them" in {
    verdictOver(new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record))).answered.map(_.weighed) shouldBe Some(Seq(record))
  }
}
