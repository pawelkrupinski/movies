package clients.iksoris

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.IksorisWire

/** The recorded calendar and day replies are replayed through the client in `IksorisCalendarClientSpec`. */
class IksorisWireSpec extends AnyFlatSpec with Matchers {

  "IksorisWire.Calendar reads" should "read kalendarzHtml, and decode a reply without it" in {
    Json.parse("""{"kalendarzHtml":"<b/>"}""").as[IksorisWire.Calendar] shouldBe IksorisWire.Calendar(Some("<b/>"))
    Json.parse("""{"status":"error"}""").as[IksorisWire.Calendar] shouldBe IksorisWire.Calendar(None)
  }

  "IksorisWire.Day reads" should "read the showings, trimming their text and dropping blank values" in {
    Json.parse("""{"data":[{"wydarzenie":" T ","czas":"2026-09-27 10:00","terminUrl":"#","jezyk":" ","wydarzenieOpis":3}]}""").as[IksorisWire.Day] shouldBe
      IksorisWire.Day(Some(Seq(IksorisWire.Showing(Some("T"), Some("2026-09-27 10:00"), Some("#"), None, None))))
  }

  it should "tell a reply with no data array from an empty one" in {
    Json.parse("{}").as[IksorisWire.Day].showings shouldBe None
    Json.parse("""{"data":"x"}""").as[IksorisWire.Day].showings shouldBe None
    Json.parse("""{"data":[]}""").as[IksorisWire.Day].showings shouldBe Some(Seq.empty)
    Json.parse("""{"data":[{}]}""").as[IksorisWire.Day].showings shouldBe Some(Seq(IksorisWire.Showing(None, None, None, None, None)))
  }
}
