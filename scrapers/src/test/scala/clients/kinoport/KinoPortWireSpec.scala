package clients.kinoport

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsResultException, Json}
import services.cinemas.pl.{KinoPortClient, KinoPortWire}

class KinoPortWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[Seq[KinoPortWire.Post]](using KinoPortWire.postsReads)

  "KinoPortWire.postsReads" should "decode the recorded programme posts" in {
    val posts = decode(new FakeHttpFetch("kinoport").get(KinoPortClient.ProgrammeApiUrl))
    posts should not be empty
    all(posts.map(_.rendered)) should not be empty
  }

  it should "decode an empty array and a post with every field missing" in {
    decode("[]") shouldBe empty
    decode("[{}]") shouldBe Seq(KinoPortWire.Post(None, None, None))
  }

  it should "tolerate mistyped fields and fail on a body that is no array" in {
    decode("""[{"link":"l","content":{"rendered":7}},{"content":{"rendered":"<p/>"}}]""") shouldBe
      Seq(KinoPortWire.Post(Some("l"), None, None), KinoPortWire.Post(None, Some("<p/>"), None))
    a[JsResultException] should be thrownBy decode("""{"code":"x"}""")
  }
}
