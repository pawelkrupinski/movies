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

  "A cluster's verdict" should "read its venue's page once, however many of its parts read it: as stated, as the fill measures it, the names" in {
    import services.identity.IdentityLookups
    import services.identity.measures.Listing
    import services.identity.vocabulary.{CandidateQuery, DetailFacts, Hit}
    // a namesake pair TMDB finds for a bare title, no family answering: the verdict weighs the families' none and fills
    val namesakes = Seq(Hit(1321666, "Lalka", Some("Lalka"), Some(2026), 20.0), Hit(81315, "Lalka", Some("Lalka"), Some(1968), 3.0))
    val records   = Map(
      1321666 -> Film("Lalka", Some("Lalka"), Nil, Some(2026), Some(151), Some(Seq("Maciej Kawalski")), None, None),
      81315   -> Film("Lalka", Some("Lalka"), Nil, Some(1968), Some(159), Some(Seq("Wojciech Has")), None, None))
    val tmdb = new IdentityLookups {
      def hasDetail(listing: Listing): Boolean = false
      def detail(listing: Listing) = Answer.Known(None)
      def candidates(query: CandidateQuery) = Answer.Known(query match {
        case CandidateQuery.Title(title) if title.equalsIgnoreCase("Lalka") => namesakes
        case _ => Nil
      })
      def film(tmdbId: Int) = Answer.Known(records.get(tmdbId))
    }
    val lalka = listing(KinoMuza, "Lalka")
    // the venue's page, every read of it counted
    var pageReads = 0
    val venues = new IdentityLookups {
      def hasDetail(listing: Listing): Boolean = true
      def detail(listing: Listing) = { pageReads += 1; Answer.Known(Some(DetailFacts(None, Nil, None, None, synopsis = Some("Marcin Dorociński gra.")))) }
      def candidates(query: CandidateQuery) = Answer.Unknown
      def film(tmdbId: Int) = Answer.Unknown
    }
    val families = Seq(VoterFamily.Imdb, VoterFamily.Wiki).map(family => family -> new HeldFamilyAnswers(family, Map.empty)).toMap
    val stage = AgreementStageFixture(families, venues, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts, clock = _root_.tools.SpecClock.Pinned, tmdb = Some(tmdb))
    val model = ModelResolution.of(ResolverDecision(Seq(lalka.key), None, 0.3, ResolverDecision.Basis.BelowThreshold, Nil)())
    stage.apply(model, Map(lalka.key -> lalka).get, version = 1)
    // read by the cluster's digest, by each family's resolve (two), by the verdict ONCE -- the page as stated, the fill's
    // measure of the listing and the venue's names one read (six reads in all before: each part its own) -- and not by the
    // take: its catalogue reads the page as stated only where a catalogue id is named (stage 4b step 11), and none is
    pageReads shouldBe 4
  }
}
