package services.cinemas.pl

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The scrapers' single-value wrappers are opaque types (CLAUDE.md, "Typed ids, not strings"), as `models.TypedIdsSpec` holds
 *  for `models`: each is its raw value at run time, so no value class is boxed back after an eta-reduced `x => f(x.value)`. */
class OpaqueValuesSpec extends AnyFlatSpec with Matchers {
  "a scraper's single-value wrapper" should "be its raw value at run time" in {
    IksorisOrigin("https://kinoplon.pl").toString shouldBe "https://kinoplon.pl"
    Institution("Kino Mikro").toString shouldBe "Kino Mikro"
    EventCategory("BCKino").toString shouldBe "BCKino"
    VisualSoftPortal("https://kfb.systembiletowy.pl").toString shouldBe "https://kfb.systembiletowy.pl"
    BiletynaPlacePage("https://biletyna.pl/Zyrardow/Kino-Len").toString shouldBe "https://biletyna.pl/Zyrardow/Kino-Len"
    HallId(7L).toString shouldBe "7"
    BiletynaNationalFeed.pathOf(BiletynaPlacePage("https://biletyna.pl/Zyrardow/Kino-Len/")).toString shouldBe "/Zyrardow/Kino-Len"
  }

  it should "survive an eta-reduced unwrap" in {
    val length: String => Int = _.length
    val ofInstitution: Institution => Int = institution => length(institution.name)
    ofInstitution(Institution("Kino")) shouldBe 4
  }
}
