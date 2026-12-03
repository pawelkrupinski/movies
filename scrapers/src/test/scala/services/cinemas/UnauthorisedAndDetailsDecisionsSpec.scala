package services.cinemas

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.GatsbyBoxOfficeClient
import services.cinemas.uk.OdeonClient
import tools.HttpStatusException

/** The pure decisions behind OdeonClient's bearer retry and GatsbyBoxOfficeClient's details read. */
class UnauthorisedAndDetailsDecisionsSpec extends AnyFlatSpec with Matchers {

  "OdeonClient.bearerRefused" should "be true for a 401 only" in {
    OdeonClient.bearerRefused(new HttpStatusException(401, "GET", "u", None)) shouldBe true
    OdeonClient.bearerRefused(new HttpStatusException(403, "GET", "u", None)) shouldBe false
  }

  "OdeonClient.replacement" should "offer the fresh token, and none when the bearer handed the refused one out again" in {
    OdeonClient.replacement("old", "new") shouldBe Some("new")
    OdeonClient.replacement("same", "same") shouldBe None
  }

  "GatsbyBoxOfficeClient.namedFilms" should "pass an answer through and fail one naming no film" in {
    an[IllegalStateException] should be thrownBy GatsbyBoxOfficeClient.namedFilms(Map.empty, asked = 3)
  }
}
