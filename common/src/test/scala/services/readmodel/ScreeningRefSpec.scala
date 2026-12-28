package services.readmodel

import models.CitySlug
import models.{CardId, ScreeningId}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ScreeningRefSpec extends AnyFlatSpec with Matchers {

  "A screening ref's city" should "be read off its id, after the film" in {
    ScreeningRef(ScreeningId("f1a2b3|poznan|Kino Muza"), CardId("f1a2b3")).citySlug shouldBe Some(CitySlug("poznan"))
  }

  it should "survive a film id holding a `|` (a legacy title|year id) and a variant card" in {
    ScreeningRef(ScreeningId("Diuna|2021|zielona-gora|Cinema City"), CardId("Diuna|2021")).citySlug shouldBe Some(CitySlug("zielona-gora"))
    ScreeningRef(ScreeningId("f1a2b3~imax|london|BFI IMAX"), CardId("f1a2b3")).citySlug shouldBe Some(CitySlug("london"))
  }

  "A screening ref's venue key" should "be its card and venue without the city, so one venue filed under two cities matches" in {
    ScreeningRef(ScreeningId("f1a2b3~imax|london|BFI IMAX"), CardId("f1a2b3")).venueKey shouldBe Some(("f1a2b3~imax", "BFI IMAX"))
    ScreeningRef(ScreeningId("Diuna|2021|zielona-gora|Cinema City"), CardId("Diuna|2021")).venueKey shouldBe
      ScreeningRef(ScreeningId("Diuna|2021|lubuskie|Cinema City"), CardId("Diuna|2021")).venueKey
    ScreeningRef(ScreeningId("f1a2b3|poznan"), CardId("f1a2b3")).venueKey shouldBe None
  }

  "A screening ref's city" should "be None for an id not shaped as the projection writes them" in {
    ScreeningRef(ScreeningId("other|poznan|Kino Muza"), CardId("f1a2b3")).citySlug shouldBe None
    ScreeningRef(ScreeningId("f1a2b3|poznan"), CardId("f1a2b3")).citySlug shouldBe None
  }
}
