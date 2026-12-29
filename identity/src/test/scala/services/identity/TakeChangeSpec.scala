package services.identity

import models.{FilmId, ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a take change says of itself: whether its listing joined a placed cluster, and how a cause reads in a log. */
class TakeChangeSpec extends AnyFlatSpec with Matchers {
  private val muza = ListingKey.Published("Kino Muza", "Ojciec chrzestny", Some(1972), Nil)
  private val take = TakeChange(muza, None, None, Some(TmdbId(238)))

  "a new listing's take" should "be joined when it came to a placed cluster, decided when it made its own" in {
    take.joined shouldBe false
    take.kind shouldBe TakeChange.Kind.Decided
    val joined = take.copy(placing = TakeChange.Placing.JoinedPlaced)
    joined.joined shouldBe true
    joined.kind shouldBe TakeChange.Kind.Joined
    joined.copy(previousFilm = Some(FilmId("f-1"))).kind shouldBe TakeChange.Kind.Gained
  }

  "a cause" should "read in lower case" in {
    TakeChange.Cause.values.map(_.label).toSeq shouldBe Seq("evidence", "code", "regrouped")
  }
}
