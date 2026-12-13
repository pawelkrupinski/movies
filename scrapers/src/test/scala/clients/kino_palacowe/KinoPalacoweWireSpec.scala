package clients.kino_palacowe

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.KinoPalacoweWire

class KinoPalacoweWireSpec extends AnyFlatSpec with Matchers {
  import KinoPalacoweWire.*

  private val recorded = new FakeHttpFetch("kino-palacowe")

  "Page reads" should "decode a recorded calendar page with its entries" in {
    val page    = Json.parse(recorded.get("https://kinopalacowe.pl/public/api/calendar/?widgetHash=widget_17943&page=1")).as[Page]
    val entries = page.results.getOrElse(Seq.empty).flatMap(_.subsections.getOrElse(Seq.empty)).flatMap(_.entries.getOrElse(Seq.empty))
    entries should not be empty
    entries.flatMap(_.url) should not be empty
  }

  it should "decode an empty object, absent next and results alike" in {
    Json.parse("{}").as[Page] shouldBe Page(None, None)
  }

  it should "decode an entry with only some fields and flatten the nested photo paths" in {
    val page = Json.parse("""{"next":true,"results":[{"subsections":[{"entries":[
      {"url":"/filmy/x","ticket_type":2,"photo":{"sizes":{"lg":"/a.jpg"},"image":"/b.jpg"}},{"title":5}]}]}]}""").as[Page]
    val entries = page.results.get.head.subsections.get.head.entries.get
    page.next shouldBe Some(true)
    entries.head.photoLarge shouldBe Some("/a.jpg")
    entries.head.photoImage shouldBe Some("/b.jpg")
    entries.head.title shouldBe None
    entries(1).title shouldBe None
  }

  it should "treat a wrongly typed list or flag as absent" in {
    Json.parse("""{"next":"yes","results":{"a":1}}""").as[Page] shouldBe Page(None, None)
  }
}
