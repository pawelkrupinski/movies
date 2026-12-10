package services.identity

import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, DetailFacts, Hit, Question}

/** [[IdentityLookups.reread]]: a receipt's lookup read again names the accessor of its question and aspect, once, for the stage's and the family index's re-reads. */
class LookupsRereadSpec extends AnyFlatSpec with Matchers {
  private val listing = FilmTable.listing(KinoMuza, "Klondike")
  private val lookups = new IdentityLookups {
    def hasDetail(l: Listing): Boolean                         = true
    def detail(l: Listing): Answer[Option[DetailFacts]]        = Answer.Known(None)
    def candidates(query: CandidateQuery): Answer[Seq[Hit]]    = Answer.Known(Nil)
    def film(tmdbId: TmdbId): Answer[Option[Film]]                = Answer.Known(None)
    override def releaseDay(tmdbId: TmdbId)                       = Answer.Unknown
  }
  private val listingOf = (key: models.ListingKey) => Some(listing).filter(_.key == key)

  "A lookup's re-read" should "read the venue's page of a listing it names, and none of one gone" in {
    IdentityLookups.reread(lookups, Dependency.Aspect.Answer, Question.VenuePage(listing.key), listingOf) shouldBe Some(Answer.Known(None))
    IdentityLookups.reread(lookups, Dependency.Aspect.Answer, Question.VenuePage(listing.key), _ => None) shouldBe None
  }

  it should "read each aspect of a film's record from its own accessor" in {
    IdentityLookups.reread(lookups, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(1)), listingOf) shouldBe Some(Answer.Known(None))
    IdentityLookups.reread(lookups, Dependency.Aspect.Release, Question.FilmRecord(TmdbId(1)), listingOf) shouldBe Some(Answer.Unknown)
  }

  it should "read none for a question no lookup reads" in {
    IdentityLookups.reread(lookups, Dependency.Aspect.Answer, Question.Record(TmdbId(1)), listingOf) shouldBe None
  }
}
