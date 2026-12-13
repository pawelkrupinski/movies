package clients.kino_bajka

import clients.tools.FakeHttpFetch
import org.jsoup.Jsoup
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{KinoBajkaClient, KinoBajkaWire}

class KinoBajkaWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoBajkaWire.Blob]

  "KinoBajkaWire.Blob reads" should "decode the recorded data-dane blob, days in the site's order" in {
    val html = new FakeHttpFetch("kino-bajka").get(KinoBajkaClient.PageUrl)
    val blob = decode(Jsoup.parse(html).selectFirst("#rep2").attr("data-dane"))
    blob.buy should not be empty
    blob.days should not be empty
    blob.days.flatMap(_.films).flatMap(_.showtimes).flatMap(_.time) should not be empty
  }

  it should "decode an empty blob and a film with every optional field missing" in {
    decode("{}") shouldBe KinoBajkaWire.Blob(None, Seq.empty)
    decode("""{"dni":{"2026-07-11":[{}]}}""").days shouldBe Seq(KinoBajkaWire.Day("2026-07-11", Seq(KinoBajkaWire.Film(None, None, None, None, None, Seq.empty))))
  }

  it should "tolerate mistyped fields and malformed entries" in {
    val blob = decode("""{"buy":3,"dni":{"b":"x","a":[{"t":"T","w":15,"s":[{"g":"10:00"},{"g":5},2]},9]}}""")
    blob.buy shouldBe None
    blob.days.map(_.date) shouldBe Seq("b", "a")
    blob.days(0).films shouldBe empty
    blob.days(1).films.head shouldBe (KinoBajkaWire.Film(Some("T"), None, None, None, None, Seq(KinoBajkaWire.Showing(Some("10:00")), KinoBajkaWire.Showing(None), KinoBajkaWire.Showing(None))))
  }
}
