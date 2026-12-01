package services.identity.agreement

import scala.collection.mutable

import models.{KinoMuza, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, IdentityCalibration, ModelResolution}
import services.identity.measures.{Film, ResolverDecision}
import services.identity.vocabulary.{Answer, VoterFamily}
import services.movies.SingleCountryNormalizer

/**
 * One apply of the agreement stage reads ONE VERSION of every answer (docs/design/resolver-answer-snapshot.md, stage 4:
 * [[AgreementSnapshot]]), as one model batch does (OneVersionPerBatchSpec): a family's answer filed again between two
 * readers of the same apply -- here, right after its first read -- reaches neither of them, and the next apply reads the
 * filing for every cluster. Before, each cluster's resolve read the store itself: two clusters billing one title took two
 * films in one apply, one of them on an answer that was already gone (Main #2712's shape, in the agreement stage).
 */
class OneVersionPerApplySpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val klondike = Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None)
  private val atMuza   = listing(KinoMuza, "Klondike", year = Some(2022))
  private val atMulti  = listing(Multikino, "Klondike", year = Some(2022))

  /** `before`'s answer to each question the first time it is read, `after`'s every time since: a filing landing right
   *  after the first read. */
  private final class RefiledAfterFirstRead(before: FamilyAnswers, after: FamilyAnswers) extends FamilyAnswers {
    private val read = mutable.Set.empty[String]
    private def source(question: String): FamilyAnswers = if (read.add(question)) before else after
    val family: VoterFamily = before.family
    def titled(text: String): Answer[Seq[SourceHit]]     = source(s"title|$text").titled(text)
    def directedBy(name: String): Answer[Seq[SourceHit]] = source(s"director|$name").directedBy(name)
    def record(id: String): Answer[Option[SourceRecord]] = source(s"record|$id").record(id)
  }

  "One apply" should "read one version of a family's answer filed again while it runs, and the next apply the new one" in {
    val record   = SourceRecord(klondike, Map("imdb" -> "tt16315948"))
    // IMDb's search finds the film at first, then -- refiled -- nothing: with it three families agree, without it two
    val families = Map[VoterFamily, FamilyAnswers](
      VoterFamily.Imdb    -> new RefiledAfterFirstRead(new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> record)),
                                                       new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty)),
      VoterFamily.Wiki    -> new HeldFamilyAnswers(VoterFamily.Wiki, Map("Q1" -> record)),
      VoterFamily.Filmweb -> new HeldFamilyAnswers(VoterFamily.Filmweb, Map("880000" -> SourceRecord(klondike))))
    val stage = AgreementStageFixture(families, NoVenueDetails, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts, clock = _root_.tools.SpecClock.Pinned)
    val model = ModelResolution.of(
      ResolverDecision(Seq(atMuza.key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)(),
      ResolverDecision(Seq(atMulti.key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)())
    val listingOf = Map(atMuza.key -> atMuza, atMulti.key -> atMulti).get

    // the apply reads IMDb's first answer for both clusters: both agree on the film
    stage.apply(model, listingOf, version = 1).decisions.map(_.basis) shouldBe
      Seq(ResolverDecision.Basis.Agreed, ResolverDecision.Basis.Agreed)
    // the filing reaches the next apply, for both clusters alike: two families agree on nothing
    stage.apply(model, listingOf, version = 2).decisions.map(_.basis) shouldBe
      Seq(ResolverDecision.Basis.BelowThreshold, ResolverDecision.Basis.BelowThreshold)
  }
}
