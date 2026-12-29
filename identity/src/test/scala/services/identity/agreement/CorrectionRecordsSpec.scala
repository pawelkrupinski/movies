package services.identity.agreement

import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, ForwardingIdentityLookups, IdentityLookups}
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CatalogueAnswers, DetailFacts, PosterAnswers, Question}
import services.movies.SingleCountryNormalizer
import tools.ThePoint.thePoint

import scala.collection.mutable

/** What a correction's reading holds of TMDB's records: one record as TMDB's lookups hold it alone, whether it is known,
 *  whether another database's record contradicts it, a venue's page, and the question memory's say. */
class CorrectionRecordsSpec extends AnyFlatSpec with Matchers {
  private val listing = FilmTable.listing(KinoMuza, "Lalka", year = Some(2025))
  private val normalizer = SingleCountryNormalizer.titleNormalizer

  /** Lookups over no films but `films`, and the one page `page` for every listing. */
  private def lookups(films: Map[Int, Film] = Map.empty, page: Option[DetailFacts] = None): IdentityLookups =
    new ForwardingIdentityLookups(new FilmTable(Nil, normalizer)) {
      override def film(id: TmdbId): Answer[Option[Film]]                  = Answer.Known(films.get(id.value))
      override def detail(l: Listing): Answer[Option[DetailFacts]] = Answer.Known(page)
    }

  private def sourceOver(venues: IdentityLookups, tmdb: Option[IdentityLookups], attempted: Boolean = false): KeySource = {
    val (venuePages, tmdbLookups, wasAttemptedAnswer) = (venues, tmdb, attempted)
    new KeySource {
      val answers   = new AgreementSnapshot(Map.empty, PosterAnswers.Silent, CatalogueAnswers.Silent, _ => Answer.Known(None), tmdbLookups)
      val venues    = venuePages
      val tmdbReads = new TmdbReadTracking
      def wasAttempted(question: Question): Boolean = wasAttemptedAnswer
      def wasTried(question: Question): Boolean     = false
    }
  }

  private def read[A](source: KeySource, readsTmdb: AgreementEvidence.Tmdb = AgreementEvidence.Tmdb.Present)(f: CorrectionRecords => A): A =
    HeldAnswers.rounds(KeySource.read(source)) { held => f(new CorrectionRecords(held, readsTmdb, mutable.Map.empty)) }._1

  private val fromVenues = Film("Lalka (venues)", year = Some(2025))
  private val fromTmdb   = Film("Lalka (TMDB)", year = Some(2025))

  "TMDB's record as its own lookups hold it" should "be TMDB's, not the venues', and none where the stage reads no TMDB" in {
    val source = sourceOver(lookups(Map(5 -> fromVenues)), Some(lookups(Map(5 -> fromTmdb))))
    read(source)(_.tmdbRecord(TmdbId(5))) shouldBe Some(fromTmdb)
    read(source)(_.record(TmdbId(5))) shouldBe Some(fromVenues)
    read(source, AgreementEvidence.Tmdb.Absent)(_.tmdbRecord(TmdbId(5))) shouldBe None
    read(sourceOver(lookups(), Some(lookups())))(_.tmdbRecord(TmdbId(5))) shouldBe None
  }

  "A record" should "be known where a lookup holds it, and not where none does" in {
    val source = sourceOver(lookups(Map(5 -> fromVenues)), None)
    (read(source)(_.known(TmdbId(5))), read(source)(_.known(TmdbId(6)))) shouldBe ((true, false))
  }

  "Another database's record" should "contradict the take's by its facts, and not where the take's record is not held" in {
    val source = sourceOver(lookups(Map(5 -> fromVenues)), None)
    val other  = SourceRecord(Film("Lalka", year = Some(1968)), Map("imdb" -> "tt1"))
    val same   = SourceRecord(Film("Lalka", year = Some(2025)), Map("imdb" -> "tt2"))
    thePoint {
      (read(source)(_.contradicts(other, TmdbId(5))), read(source)(_.contradicts(same, TmdbId(5))), read(source)(_.contradicts(other, TmdbId(6)))) shouldBe ((true, false, false))
    }
  }

  "A venue's page" should "be the one the venues' lookups hold, and none where they hold none" in {
    val facts = DetailFacts(Some(2025), Seq("Maciej Kawalski"), None, None)
    read(sourceOver(lookups(page = Some(facts)), None))(_.pageOf(Seq(listing))(listing)) shouldBe Some(facts)
    read(sourceOver(lookups(), None))(_.pageOf(Seq(listing))(listing)) shouldBe None
  }

  "A question" should "be attempted as the question memory says" in {
    val question = Question.FilmRecord(TmdbId(5))
    (read(sourceOver(lookups(), None, attempted = true))(_.attempted(question)), read(sourceOver(lookups(), None))(_.attempted(question))) shouldBe ((true, false))
  }
}
