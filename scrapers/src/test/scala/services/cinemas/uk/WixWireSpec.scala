package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.common.{WixEventsClient, WixEventsWire}
import services.cinemas.common.WixEventsWire.given

/** The Wix warmup-data wire shape: a recorded page's events decode wherever they sit, an event missing its fields still decodes, a mistyped field reads as absent. */
class WixWireSpec extends AnyFlatSpec with Matchers {

  "WixEventsWire" should "decode the recorded New Vic events with their start and title" in {
    val events = WixEventsClient.scheduledEvents(FixtureFile.read("test/resources/fixtures/wixcinema/www.newvictisbury.com/events.html"))
    events should not be empty
    events.flatMap(_.titleText) should not be empty
    events.flatMap(_.startDate) should not be empty
  }

  it should "find an event page's own event" in {
    val event = WixEventsClient.pageEvent(FixtureFile.read("test/resources/fixtures/wixcinema/www.chiddingfoldcinema.com/events/pressure.html"))
    event.scheduled shouldBe true
    event.startDate should not be empty
  }

  it should "decode an event with every field missing, and read mistyped fields as absent" in {
    Json.parse("{}").as[WixEventsWire.Event] shouldBe WixEventsWire.Event(false, None, None, None, None, None, None, None, false)
    val event = Json.parse("""{"scheduling":null,"title":4,"id":"  ","scheduling2":1,"location":{"fullAddress":"x"}}""").as[WixEventsWire.Event]
    event.scheduled shouldBe true
    event.title shouldBe None
    event.idText shouldBe None
    event.postalCode shouldBe None
  }

  it should "refuse a page with no Events widget data, and a page with no warmup block" in {
    an[IllegalStateException] should be thrownBy WixEventsClient.scheduledEvents("""<script type="application/json" id="wix-warmup-data">{"a":1}</script>""")
    an[IllegalStateException] should be thrownBy WixEventsClient.scheduledEvents("<html></html>")
  }
}
