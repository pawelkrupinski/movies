package clients.cinemas

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{TicketManagerFeed, TicketManagerWire}

/** The recorded feeds are replayed through their venues' clients (`KinoRemusClientSpec`, Kino Diana, Kino Kultura Chojnów). */
class TicketManagerWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[Seq[TicketManagerWire.Record]](using TicketManagerWire.feedReads)

  "TicketManagerWire.feedReads" should "decode records, an empty feed and a record with every field missing" in {
    decode("""[{"title":"<p/>","date":"2026-06-01T10:00"},{}]""") shouldBe
      Seq(TicketManagerWire.Record(Some("<p/>"), Some("2026-06-01T10:00")), TicketManagerWire.Record(None, None))
    decode("[]") shouldBe empty
  }

  it should "tolerate mistyped fields" in {
    decode("""[{"title":4,"date":null}]""") shouldBe Seq(TicketManagerWire.Record(None, None))
  }

  "TicketManagerFeed.screenings" should "throw on a feed that is no array" in {
    an[IllegalStateException] should be thrownBy TicketManagerFeed.screenings("""{"error":"x"}""", "https://x/")
  }
}
