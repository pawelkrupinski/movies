package services.identity

import models.{FilmId, ListingKey, MovieRecord, Rialto, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.movies.SingleCountryNormalizer

/** The stored films every projection drafts whatever moved ([[ProjectionScope.standing]]): the ones no published listing is on. */
class ProjectionScopeStandingSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val (placed, retired) = (FilmId("placed"), FilmId("retired"))
  private val belle = ListingKey.Published(Rialto.displayName, "Belle", None, Nil)
  private def stored(id: FilmId) = StoredMovieRecord(id.value, Some(2020), MovieRecord(), id)
  private val index = ProjectionIndex(Map.empty, Seq(placed, retired).map(id => id -> stored(id)).toMap, Map.empty, Map(placed -> Set(belle)),
    FilmIdCounters.empty, Nil, Map.empty, Map.empty)(normalizer)

  "A stored film" should "be placed when a published listing is on it" in {
    index.placed(placed) shouldBe true
    index.placed(retired) shouldBe false
  }

  "The standing changes" should "name the films no published listing is on, and no listing" in {
    ProjectionScope.standing(index).films shouldBe Set(retired)
    thePoint { ProjectionScope.standing(index).listings shouldBe empty }
  }
}
