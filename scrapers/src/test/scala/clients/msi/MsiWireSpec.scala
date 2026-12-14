package clients.msi

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.common.SiteEventId
import services.cinemas.pl.MsiWire.*

/** The recorded feeds are replayed through `MsiClient` in `MsiClientSpec`. */
class MsiWireSpec extends AnyFlatSpec with Matchers {

  "MsiWire.Feed" should "decode a recorded event-labels feed" in {
    val feed  = Json.parse(FixtureFile.read("test/resources/fixtures/kino-sdk-sanok-2026-11/bilety.sdksanok.pl/MSI/mvc/pl/Repertoire/GetShortEventsWithFilters")).as[Feed]
    val event = feed.filtersForEvent.get.head
    event.eventId shouldBe Some(SiteEventId("11746"))
    event.filters.get.head shouldBe Filter(Some("age-group-filter"), Some(Seq(Item(Some("BO")))))
  }

  it should "decode a feed with no events, and an event with no filters" in {
    Json.parse("{}").as[Feed] shouldBe Feed(None)
    Json.parse("""{"filtersForEvent":[{}]}""").as[Feed] shouldBe Feed(Some(Seq(Event(None, None))))
  }

  it should "read mistyped fields as absent" in {
    Json.parse("""{"filtersForEvent":[{"eventId":"7","filters":[{"filterName":3,"filterItems":[{"name":4}]}]}]}""").as[Feed] shouldBe
      Feed(Some(Seq(Event(None, Some(Seq(Filter(None, Some(Seq(Item(None))))))))))
    Json.parse("""{"filtersForEvent":"x"}""").as[Feed] shouldBe Feed(None)
  }
}
