package services.identity.agreement

import models.{ImdbId, KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{AnswerSource, FilmTable, ForwardingIdentityLookups, IdentityLookups}
import services.identity.measures.{DecisionTrace, Film, Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, CandidateQuery, CatalogueAnswers, Dependency, PosterAnswers, Question}
import services.movies.SingleCountryNormalizer
import tools.ThePoint.thePoint

import scala.collection.mutable

/** What a decision reads through [[HeldLookups]]: TMDB's round fetched once, only when it holds a question TMDB is asked,
 *  and TMDB's vote on a no-match carrying the IMDb id its record names. */
class HeldLookupsReadsSpec extends AnyFlatSpec with Matchers {
  private val listing = FilmTable.listing(KinoMuza, "Lalka", year = Some(2025))
  private val query   = CandidateQuery.Title("lalka")

  /** Lookups over no films, noting each round announced to them and each fetch asked of them, `record` the answer for every film. */
  private final class Recording(record: Option[Film] = None) extends ForwardingIdentityLookups(new FilmTable(Nil, SingleCountryNormalizer.titleNormalizer)) {
    val prefetched = mutable.Buffer.empty[(Seq[CandidateQuery], Seq[TmdbId], Seq[Listing])]
    val fetched    = mutable.Buffer.empty[AnswerSource.Questions]
    override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit =
      prefetched += ((queries.toSeq, films.toSeq, details.toSeq))
    override def fetch(questions: AnswerSource.Questions) = { fetched += questions; super.fetch(questions) }
    override def film(id: TmdbId): Answer[Option[Film]] = record.fold(super.film(id))(found => Answer.Known(Some(found)))
  }

  /** A decision's source reading TMDB through `tmdb` when held, else through `venues`. */
  private def sourceOver(venuePages: IdentityLookups, tmdb: Option[IdentityLookups]): KeySource = new KeySource {
    val answers   = new AgreementSnapshot(Map.empty, PosterAnswers.Silent, CatalogueAnswers.Silent, _ => Answer.Known(None), tmdb)
    val venues    = venuePages
    val tmdbReads = new TmdbReadTracking
    def wasAttempted(question: Question): Boolean = false
    def wasTried(question: Question): Boolean     = false
  }

  "a round of keys" should "fetch TMDB's questions once, and nothing when none of them is one TMDB is asked" in {
    val tmdb   = new Recording()
    val source = sourceOver(new Recording(), Some(tmdb))
    HeldLookups.fetched(Seq(HeldAnswers.Found(ImdbId("tt0111161"))), source)
    HeldLookups.fetched(Seq(HeldLookups.Page(Dependency.Via.Venues, listing), HeldLookups.Search(Dependency.Via.Venues, query)), source)
    tmdb.prefetched shouldBe empty
    HeldLookups.fetched(Seq(HeldLookups.Page(Dependency.Via.Tmdb, listing), HeldLookups.Search(Dependency.Via.Tmdb, query),
      HeldLookups.Record(Dependency.Via.Tmdb, TmdbId(550)), HeldLookups.Record(Dependency.Via.Venues, TmdbId(551))), source)
    thePoint {
      // a store's phases: the searches, then the records
      tmdb.prefetched.toSeq shouldBe Seq((Seq(query), Nil, Nil), (Nil, Seq(TmdbId(550)), Nil))
    }
  }

  it should "fetch through the venues' lookups where no TMDB lookups are held, and only a round holding a question" in {
    val venues = new Recording()
    val source = sourceOver(venues, None)
    HeldLookups.fetched(Seq(HeldAnswers.Found(ImdbId("tt0111161"))), source)
    venues.fetched shouldBe empty
    HeldLookups.fetched(Seq(HeldLookups.Record(Dependency.Via.Tmdb, TmdbId(550))), source)
    venues.fetched.toSeq shouldBe Seq(AnswerSource.Questions(Nil, Nil, Seq(TmdbId(550))))
  }

  it should "split the questions TMDB is asked from the venues' by the lookups they go through" in {
    val round = HeldLookups.Round.of(Seq(HeldLookups.Page(Dependency.Via.Venues, listing), HeldLookups.Search(Dependency.Via.Tmdb, query),
      HeldLookups.Record(Dependency.Via.Venues, TmdbId(7)))).get
    (round.tmdb, round.searches, round.records) shouldBe ((AnswerSource.Questions(Nil, Seq(query), Nil), Seq(query), Seq(7)))
  }

  "TMDB's vote on a no-match" should "name the IMDb id its record holds beside the ids the vote carries" in {
    val source   = sourceOver(new Recording(), Some(new Recording(Some(Film("Lalka", year = Some(2025), imdbNumber = 111161)))))
    val decision = ResolverDecision(Seq(listing.key), None, 0.1, ResolverDecision.Basis.BelowThreshold, Nil)()
      .copy(leaning = Some(ResolverDecision.Leaning(TmdbId(5), 0)))(DecisionTrace.Empty)
    val vote = HeldAnswers.rounds(KeySource.read(source)) { held =>
      new HeldLookups(held, Dependency.Via.Tmdb, mutable.Map.empty).voteOn(decision)
    }._1
    thePoint {
      vote.map(_.crossIds) shouldBe Some(Map("tmdb" -> "5", "imdb" -> "tt0111161"))
    }
  }
}
