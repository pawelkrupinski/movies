package clients.kino_kreska

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{KinoKreskaClient, KinoKreskaWire}

class KinoKreskaWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoKreskaWire.Envelope]

  "KinoKreskaWire.Envelope reads" should "decode the recorded envelope" in {
    val envelope = decode(new FakeHttpFetch("kino-kreska").post(KinoKreskaClient.TermsUrl, KinoKreskaClient.PostBody, "application/x-www-form-urlencoded"))
    envelope.status shouldBe Some(0)
    envelope.items.exists(_.nonEmpty) shouldBe true
  }

  it should "decode an empty object and trim the items" in {
    decode("{}") shouldBe KinoKreskaWire.Envelope(None, None, None)
    decode("""{"status":0,"items":"  <li/> ","allItemsAmount":1}""") shouldBe KinoKreskaWire.Envelope(Some(0), Some("<li/>"), Some(1))
  }

  it should "tolerate mistyped fields" in {
    decode("""{"status":"0","items":4,"allItemsAmount":"x"}""") shouldBe KinoKreskaWire.Envelope(None, None, None)
  }
}
