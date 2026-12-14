package clients.biletyna

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.common.SiteEventId
import services.cinemas.pl.BiletynaWire.*
import services.cinemas.pl.HallId

/** The recorded feed pages and place pages are replayed through `BiletynaClient` and `BiletynaNationalFeed` in the other specs. */
class BiletynaWireSpec extends AnyFlatSpec with Matchers {

  private val Fixtures = "test/resources/fixtures/biletyna-national/biletyna.pl"

  "BiletynaWire.FeedPage" should "decode a recorded feed page: its records, keyed by event id" in {
    val page = Json.parse(FixtureFile.read(s"$Fixtures/ajax/events.82b39c28")).as[FeedPage]
    page.status shouldBe Some(true)
    val FeedEvents.Records(records) = page.events.get: @unchecked
    records.head.eventId shouldBe Some(SiteEventId("698330"))
    records.head.artistName shouldBe Some("Luna i rozgadana świnka")
    records.head.eventDate shouldBe Some("2026-09-27 14:15:00")
    records.head.filmPath shouldBe Some("/film/Luna-i-rozgadana-swinka")
    records.head.hallPath shouldBe Some("/Krasnystaw/Kino-Morskie-Oko")
    records.head.category shouldBe Some(14)
    records.head.artwork shouldBe Some(396105L)
    records.head.format shouldBe Some("2D")
    records.head.dubbing shouldBe Some("dubbing")
  }

  it should "decode a page whose events are a list, an odd value or missing" in {
    Json.parse("""{"status":false,"events":[{"event_id":1},3]}""").as[FeedPage] shouldBe
      FeedPage(Some(false), Some(FeedEvents.Records(Seq(FeedRecord.Empty.copy(eventId = Some(SiteEventId("1"))), FeedRecord.Empty))))
    Json.parse("""{"events":"x"}""").as[FeedPage] shouldBe FeedPage(None, Some(FeedEvents.Unexpected("\"x\"")))
    Json.parse("{}").as[FeedPage] shouldBe FeedPage(None, None)
  }

  it should "read a mistyped record field as absent" in {
    Json.parse("""{"events":[{"event_id":"x","artist_name":"  ","category_id":"14","thumb_file_id":null}]}""").as[FeedPage].events shouldBe
      Some(FeedEvents.Records(Seq(FeedRecord.Empty)))
  }

  "BiletynaWire.LdNode" should "decode a recorded place page's event, its types, and a node with no events" in {
    val html  = FixtureFile.read(s"$Fixtures/Czluchow/Kino-Uciecha")
    val ld    = org.jsoup.Jsoup.parse(html).select("script[type=application/ld+json]").first.data
    val event = Json.parse(ld).as[LdNode].events.getOrElse(Nil).head
    event.types shouldBe Seq("ScreeningEvent")
    event.name shouldBe Some("Folwark zwierzęcy")
    event.url shouldBe Some("https://biletyna.pl/film/Folwark-zwierzecy?eid=697828#opis")
    Json.parse("{}").as[LdNode] shouldBe LdNode(None)
  }

  it should "read an array type, and a mistyped event field as absent" in {
    Json.parse("""{"events":[{"@type":["MusicEvent","Event"],"name":4,"startDate":null,"duration":"PT1H"}, 7]}""").as[LdNode] shouldBe
      LdNode(Some(Seq(LdEvent(Seq("MusicEvent", "Event"), None, None, None, None, Some("PT1H")), LdEvent(Nil, None, None, None, None, None))))
  }

  "BiletynaWire.HallFilter" should "read the first entry's hall id, absent when it has none" in {
    Json.parse("""{"0":{"hall_id":12}}""").as[HallFilter] shouldBe HallFilter(Some(HallId(12L)))
    Json.parse("""{"0":{"hall_id":"x"}}""").as[HallFilter] shouldBe HallFilter(None)
    Json.parse("{}").as[HallFilter] shouldBe HallFilter(None)
  }
}
