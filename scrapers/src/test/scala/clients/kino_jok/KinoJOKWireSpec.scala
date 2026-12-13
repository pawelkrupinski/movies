package clients.kino_jok

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{KinoJOKClient, KinoJOKWire}

import java.time.LocalDate

class KinoJOKWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoJOKWire.Answer]

  "KinoJOKWire.Answer reads" should "decode the recorded events" in {
    val today  = LocalDate.of(2026, 9, 23)
    val answer = decode(new FakeHttpFetch("kino-jok").get(KinoJOKClient.apiUrl(today.minusDays(KinoJOKClient.RunLookbackDays), today.plusDays(services.cinemas.common.ScrapeHorizon.MaxDays.toLong))))
    answer.events should not be empty
    all(answer.events.map(_.startDate)) should not be empty
  }

  it should "decode an answer with no events and an event with every optional field missing" in {
    decode("{}").events shouldBe empty
    decode("""{"events":[{}]}""").events shouldBe Seq(KinoJOKWire.Event(None, None, None, None, None, None))
  }

  it should "tolerate mistyped fields: blank title absent, the nested image url read, a bad event dropped" in {
    val answer = decode("""{"events":[{"title":" ","description":" <p>x</p> ","url":5,"image":{"url":"u"},"start_date":"2026-10-02 16:00:00"},"x"]}""")
    answer.events.head shouldBe KinoJOKWire.Event(None, Some("<p>x</p>"), None, Some("2026-10-02 16:00:00"), None, Some("u"))
  }
}
