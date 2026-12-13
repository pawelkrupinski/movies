package clients.kinogram

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{KinoGramClient, KinoGramWire}

class KinoGramWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoGramWire.Answer]

  "KinoGramWire.Answer reads" should "decode the recorded screening list" in {
    val answer = decode(new FakeHttpFetch("kinogram").post(KinoGramClient.ApiUrl, KinoGramClient.RequestBody, "application/json"))
    answer.screenings should not be empty
    all(answer.screenings.map(_.movie.title)) should not be empty
  }

  it should "decode an answer with no list, and a screening with every optional field missing" in {
    decode("{}").screenings shouldBe empty
    decode("""{"data":{"getScreeningList":[{}]}}""").screenings.map(_.movie.id) shouldBe Seq(None)
  }

  it should "tolerate mistyped fields and malformed entries" in {
    val json =
      """{"data":{"getScreeningList":[5,{"id":"s","screen":{"name":"A"},"movie":{"id":"m","title":"T","duration":"90",
        |"country":" USA ","genres":[{"name":"Dramat"},{"name":""},2],"posters":["p1","p2"],"trailers":[3]}}]}}""".stripMargin
    val screening = decode(json).screenings.last
    screening.screenName shouldBe Some("A")
    screening.movie shouldBe KinoGramWire.Movie(Some("m"), Some("T"), None, None, None, Some("USA"), None, None, Seq("Dramat"), Some("p1"), None)
  }
}
