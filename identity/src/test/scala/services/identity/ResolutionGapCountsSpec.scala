package services.identity

import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable.listing
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery, Hit}
import services.movies.SingleCountryNormalizer

/** What a whole resolve says of the lookups it made and could not answer yet ([[Resolution.filmLookups]], `unknownQueries`,
 *  `unknownDetails`, `unknownFilms`), which the worker's rounds read to know whether to ask again. */
class ResolutionGapCountsSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val one        = listing(KinoMuza, "Lalka", Some(2026))

  /** One search hit, whose record, venue page and (when `searched`) own search nobody has answered yet. */
  private final class Waiting(searched: Answer[Seq[Hit]]) extends NoLookups {
    override def hasDetail(l: Listing)         = true
    override def detail(l: Listing)            = Answer.Unknown
    override def candidates(q: CandidateQuery) = searched
    override def film(id: TmdbId)              = Answer.Unknown
  }
  private def resolved(lookups: IdentityLookups) = IdentityResolver.resolve(Seq(one), lookups, normalizer, ResolveInputs.Unpinned)

  "A resolve whose answers are still to come" should "count its film lookups, and the questions, pages and records not answered yet" in {
    val hit = Hit(TmdbId(1), "Lalka", None, Some(2026), 5.0)
    val r   = resolved(new Waiting(Answer.Known(Seq(hit))))
    (r.filmLookups, r.unknownQueries, r.unknownDetails, r.unknownFilms) shouldBe (1, 0, 1, 1)
    val unasked = resolved(new Waiting(Answer.Unknown))
    (unasked.filmLookups, unasked.unknownQueries > 0, unasked.unknownDetails, unasked.unknownFilms) shouldBe (0, true, 1, 0)
  }

  "A resolve whose answers are all in" should "count no gap" in {
    val r = resolved(NoLookups)
    (r.filmLookups, r.unknownQueries, r.unknownDetails, r.unknownFilms) shouldBe (0, 0, 0, 0)
  }

  "The films a title search alone answered" should "leave out the ones only the excluded searches answered" in {
    val (a, b) = (TmdbId(1), TmdbId(2))
    val reach  = CandidateGeneration.Reach(Map.empty, Set.empty, Set.empty, Set(a, b), Nil, Map.empty, soleQueries = Map(a -> Set("season", "work"), b -> Set("season")))
    reach.soleResultsBeside(_ == "season") shouldBe Set(a)
    reach.soleResultsBeside(_ => false) shouldBe Set(a, b)
    reach.soleResultsBeside(_ => true) shouldBe empty
  }
}
