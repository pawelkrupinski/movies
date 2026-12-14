package services.cinemas.common

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** Zyte's `/extract` answer DTO: a full answer decodes, a metadata-only one still decodes, a mistyped field reads as absent. */
class ZyteWireSpec extends AnyFlatSpec with Matchers {
  import ZyteWire.given

  "ZyteWire.Extract" should "decode an answer with its status and base64 body" in {
    Json.obj("url" -> "https://x.test", "statusCode" -> 200, "httpResponseBody" -> "aGk=").as[ZyteWire.Extract] shouldBe ZyteWire.Extract(Some(200), Some("aGk="))
  }

  it should "decode an answer holding neither" in {
    Json.obj("browserHtml" -> "<html></html>").as[ZyteWire.Extract] shouldBe ZyteWire.Extract(None, None)
  }

  it should "read a field of another type as absent" in {
    Json.obj("statusCode" -> "200", "httpResponseBody" -> 7).as[ZyteWire.Extract] shouldBe ZyteWire.Extract(None, None)
  }
}
