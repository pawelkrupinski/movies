package services.identity

import models.Multikino
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit}
import services.movies.SingleCountryNormalizer

/** [[IdentityResolver.knownEvidenceOf]]: the evidence nodes of a resolve whose answers its rounds gathered up front, none
 *  while one of them is a gap -- the resolver rule R1 (docs/design/resolver-answer-snapshot.md, section 7): a gap reads no
 *  film, never the films the answered part alone would find. */
class KnownEvidenceSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val samson     = FilmTable.F(1703624, "Samson et Dalila", 2026, "", 0, popularity = 1.0)
  private val table      = new FilmTable(Seq(samson), normalizer)
  private val listing    = FilmTable.listing(Multikino, "Samson et Dalila")

  /** `table`, with `gap` unanswered. */
  private def withGap(gap: CandidateQuery => Boolean): IdentityLookups = new IdentityLookups {
    def hasDetail(listing: Listing): Boolean                  = false
    def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
    def candidates(query: CandidateQuery): Answer[Seq[Hit]]   = if (gap(query)) Answer.Unknown else table.candidates(query)
    def film(id: Int): Answer[Option[Film]]                   = table.film(id)
  }
  private def filmsOf(lookups: IdentityLookups): Option[Seq[Int]] =
    IdentityResolver.knownEvidenceOf(Seq(listing), lookups, normalizer, IdentityCalibration.resolver)
      .map(_.flatMap(_.candidates.map(_.tmdbId)).distinct)

  "a resolve whose gathered answers are all in" should "give the evidence's films" in {
    filmsOf(withGap(_ => false)) shouldBe Some(Seq(samson.id))
  }

  "a resolve one of whose searches is a gap" should "give none, though its title search alone finds the film" in {
    filmsOf(withGap { case _: CandidateQuery.Imdb => true; case _ => false }) shouldBe None
  }
}
