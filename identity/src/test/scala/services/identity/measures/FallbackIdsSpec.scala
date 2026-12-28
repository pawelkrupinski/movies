package services.identity.measures

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A fallback source's film takes a negative candidate id, its source in the high bits and its number in the low. */
class FallbackIdsSpec extends AnyFlatSpec with Matchers {
  private val Largest = (1 << 27) - 1

  "a fallback id" should "be made of every number from 1 up to the 27 bits' largest, and read back as it" in {
    for number <- Seq(1, 64570, Largest) do {
      val id = FallbackIds.of(FallbackIds.Source.Imdb, number)
      id.flatMap(FallbackIds.unapply) shouldBe Some(FallbackIds.Source.Imdb -> number)
    }
  }

  it should "not be made of 0, a negative number or one past the 27 bits" in {
    FallbackIds.of(FallbackIds.Source.Imdb, 0) shouldBe None
    FallbackIds.of(FallbackIds.Source.Imdb, -5) shouldBe None
    FallbackIds.of(FallbackIds.Source.Imdb, Largest + 1) shouldBe None
  }

  "a TMDB id" should "be no fallback, 0 included" in {
    FallbackIds.isFallback(TmdbId(0)) shouldBe false
    FallbackIds.isFallback(TmdbId(18)) shouldBe false
    FallbackIds.ofImdbId(ImdbId("tt0064570")).map(FallbackIds.isFallback) shouldBe Some(true)
  }
}
