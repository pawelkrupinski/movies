package clients.modern_events_calendar

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.ModernEventsWire

/** The recorded month answers are replayed through the client in `ModernEventsCalendarClientSpec`. */
class ModernEventsWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[ModernEventsWire.Month]

  "ModernEventsWire.Month reads" should "keep the string fields in the order sent and skip the others" in {
    decode("""{"month":"<a/>","count":3,"flag":true,"days":"<b/>","none":null}""") shouldBe ModernEventsWire.Month(Seq("<a/>", "<b/>"))
  }

  it should "decode an empty object" in {
    decode("{}") shouldBe ModernEventsWire.Month(Seq.empty)
  }

  it should "not read a body that is no object" in {
    Json.parse("[1]").asOpt[ModernEventsWire.Month] shouldBe None
  }
}
