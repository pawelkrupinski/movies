package clients.nowe_horyzonty

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.NoweHoryzontyWire

/** The recorded `rep.json` days are replayed through the client in `NoweHoryzontyClientSpec`. */
class NoweHoryzontyWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[NoweHoryzontyWire.Day]

  "NoweHoryzontyWire.Day reads" should "read the lista blob" in {
    decode("""{"lista":"<div class=\"boks\"/>"}""") shouldBe NoweHoryzontyWire.Day(Some("<div class=\"boks\"/>"))
  }

  it should "decode a day with no lista, or a mistyped one" in {
    decode("{}") shouldBe NoweHoryzontyWire.Day(None)
    decode("""{"lista":5}""") shouldBe NoweHoryzontyWire.Day(None)
  }
}
