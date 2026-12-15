package clients.tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The host rules the fixture tree's readers and writers share: ONE list of rating sites, and one subdomain match. */
class FixtureTreeSpec extends AnyFlatSpec with Matchers {

  "a host" should "match a listed host exactly or as its subdomain, never an unrelated one" in {
    FixtureTree.hostIn(Set("metacritic.com"), "metacritic.com") shouldBe true
    FixtureTree.hostIn(Set("metacritic.com"), "www.metacritic.com") shouldBe true
    FixtureTree.hostIn(Set("metacritic.com"), "notmetacritic.com") shouldBe false
    FixtureTree.hostIn(Set("metacritic.com"), "metacritic.com.evil.example") shouldBe false
  }

  "the rating hosts" should "be one list: probed adds Filmweb, unrecorded adds Wikidata, both hold the three page sites" in {
    val pages = Set("metacritic.com", "rottentomatoes.com", "letterboxd.com")
    RatingHosts.Probed shouldBe pages + "filmweb.pl"
    RatingHosts.Unrecorded shouldBe pages + "wikidata.org"
  }

  "a replay's miss on a probed rating host" should "be a 404, as production answers a slug that does not exist" in {
    val fetch = new FakeHttpFetch("no-such-tree-for-rating-hosts", strict = false)
    val thrown = the[tools.HttpStatusException] thrownBy fetch.get("https://www.filmweb.pl/api/v1/film/9999999/info")
    thrown.code shouldBe 404
  }
}
