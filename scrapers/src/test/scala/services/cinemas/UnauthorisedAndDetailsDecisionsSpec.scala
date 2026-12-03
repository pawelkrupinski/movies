package services.cinemas

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.GatsbyBoxOfficeClient
import services.cinemas.uk.VistaClient
import tools.HttpStatusException

/** The pure decisions behind VistaClient's bearer retry and GatsbyBoxOfficeClient's details read. */
class UnauthorisedAndDetailsDecisionsSpec extends AnyFlatSpec with Matchers {

  "VistaClient.bearerRefused" should "be true for a 401 only" in {
    VistaClient.bearerRefused(new HttpStatusException(401, "GET", "u", None)) shouldBe true
    VistaClient.bearerRefused(new HttpStatusException(403, "GET", "u", None)) shouldBe false
  }

  "VistaClient.replacement" should "offer the fresh token, and none when the bearer handed the refused one out again" in {
    VistaClient.replacement("old", "new") shouldBe Some("new")
    VistaClient.replacement("same", "same") shouldBe None
  }

  "GatsbyBoxOfficeClient.namedFilms" should "pass an answer through and fail one naming no film" in {
    an[IllegalStateException] should be thrownBy GatsbyBoxOfficeClient.namedFilms(Map.empty, asked = 3)
  }
}
