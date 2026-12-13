package clients.csw_torun

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsResultException, Json}
import services.cinemas.pl.{KinoCentrumCswClient, KinoCentrumCswWire}

class KinoCentrumCswWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[Seq[KinoCentrumCswWire.Entry]](using KinoCentrumCswWire.repertoireReads)

  "KinoCentrumCswWire.repertoireReads" should "decode the recorded repertoire" in {
    val entries = decode(new FakeHttpFetch("csw-torun").get(KinoCentrumCswClient.ApiUrl))
    entries should not be empty
    all(entries.map(_.date)) should not be empty
  }

  it should "decode an empty array and an entry with every field missing" in {
    decode("[]") shouldBe empty
    decode("[{}]") shouldBe Seq(KinoCentrumCswWire.Entry(None, None, None, None, None))
  }

  it should "tolerate mistyped fields and fail on a body that is no array" in {
    decode("""[{"title":"T","href":3,"date":"2026-01-01","time":"10:00","ticketUrl":null}]""") shouldBe
      Seq(KinoCentrumCswWire.Entry(Some("T"), None, Some("2026-01-01"), Some("10:00"), None))
    a[JsResultException] should be thrownBy decode("""{"code":"rest_no_route"}""")
  }

}
