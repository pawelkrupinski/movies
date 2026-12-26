package services.identitymodel

import models.{CinemaMovie, Helios, Movie, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.Question
import services.identitymodel.ModelInputGate.Held
import services.movies.SingleCountryNormalizer
import tools.ThePoint.thePoint

/** A new listing the input gate holds is shown beside the model's decisions as its own, Pending on its questions. */
class ModelSnapshotsSpec extends AnyFlatSpec with Matchers {
  private val listing = Listing.of(Helios, CinemaMovie(Movie("Film"), Helios, None, Some("https://example.org/helios/1"), None, Nil, Nil, Nil),
    SingleCountryNormalizer.titleNormalizer)

  "a held new listing's decision" should "decide only itself, no film, and say how many questions it waits on" in {
    val waits    = Set[Question](Question.FilmRecord(TmdbId(1)), Question.FilmRecord(TmdbId(2)))
    val decision = ModelSnapshots.waiting(Held("Helios", listing, None, waits, 0L))
    decision.members shouldBe Seq(listing.key)
    decision.film shouldBe None
    thePoint {
      decision.explanation shouldBe Seq("held: 2 question(s) of its own not answered yet")
      (decision.basis, decision.unanswered, decision.awaits) shouldBe (ResolverDecision.Basis.NoEvidence, 2, waits)
    }
  }
}
