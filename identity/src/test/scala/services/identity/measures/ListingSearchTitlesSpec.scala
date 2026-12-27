package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

/** The titles external lookups are asked for besides the venue's own: the one its rules ask, and its proper name. */
class ListingSearchTitlesSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private def searched(title: String) = Listing.searchTitlesOf(title, normalizer)

  "the titles searched besides the venue's own" should "be none for a title the rules and the proper names leave alone" in {
    searched("Hamlet") shouldBe ((None, None))
  }

  they should "be the query a rule asks and its proper name" in {
    searched("NT Live: Hamlet + Q&A") shouldBe ((Some("NT Live: Hamlet"), Some("National Theatre Live: Hamlet")))
  }

  they should "be the proper name alone when no rule asks another title, its banner's dash read as the colon it replaced" in {
    searched("NT Live - Hay Fever") shouldBe ((Some("National Theatre Live: Hay Fever"), None))
  }

  they should "carry no proper name that is the query itself" in {
    searched("Oficjalna premiera: Zzzz") shouldBe ((Some("Zzzz"), None))
    searched("Oficjalna premiera: NT Live: Hay Fever") shouldBe ((Some("NT Live: Hay Fever"), Some("National Theatre Live: Hay Fever")))
  }
}
