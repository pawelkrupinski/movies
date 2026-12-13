package clients.charlie_monroe

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.CharlieMonroeWire
import tools.JsonLdNodes

class CharlieMonroeWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[CharlieMonroeWire.ScreeningEvent]

  "CharlieMonroeWire.ScreeningEvent reads" should "decode every ScreeningEvent node of the recorded listing" in {
    val events = JsonLdNodes.of(new FakeHttpFetch("charlie-monroe").get("https://kinomalta.pl/seanse")).ofType("ScreeningEvent").map(_.as[CharlieMonroeWire.ScreeningEvent])
    events should not be empty
    all(events.map(_.startDate)) should not be empty
    all(events.map(_.work.name)) should not be empty
  }

  it should "decode an empty node" in {
    decode("{}") shouldBe CharlieMonroeWire.ScreeningEvent(None, None, CharlieMonroeWire.Work(None, None, None, None))
  }

  it should "read the year from dateCreated before copyrightYear and tolerate mistyped fields" in {
    decode("""{"workPresented":{"name":"T","dateCreated":2020,"copyrightYear":2019,"duration":90,"image":"i"},"offers":{"url":5},"startDate":"2026-06-01T10:00:00+02:00"}""") shouldBe
      CharlieMonroeWire.ScreeningEvent(Some("2026-06-01T10:00:00+02:00"), None, CharlieMonroeWire.Work(Some("T"), None, Some(2020), Some("i")))
    decode("""{"workPresented":{"dateCreated":"2020","copyrightYear":2019}}""").work.year shouldBe Some(2019)
  }
}
