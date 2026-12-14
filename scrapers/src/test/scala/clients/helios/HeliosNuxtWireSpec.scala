package clients.helios

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.HeliosNuxtWire

/** The recorded repertoire pages are replayed through `HeliosNuxt.buildMovies` in the other Helios specs. */
class HeliosNuxtWireSpec extends AnyFlatSpec with Matchers {

  "HeliosNuxtWire.parameterValues" should "read strings, whole numbers in digits, and nothing for any other value" in {
    Json.parse("""["a/b",42,1.5,null,true,{"x":1},["y"]]""").as[Seq[Option[String]]](using HeliosNuxtWire.parameterValues) shouldBe
      Seq(Some("a/b"), Some("42"), None, None, None, None, None)
  }

  it should "decode an empty list and fail on a value that is no list" in {
    Json.parse("[]").as[Seq[Option[String]]](using HeliosNuxtWire.parameterValues) shouldBe empty
    Json.parse("""{"a":1}""").asOpt[Seq[Option[String]]](using HeliosNuxtWire.parameterValues) shouldBe None
  }
}
