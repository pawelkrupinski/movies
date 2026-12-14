package clients.kino_kuznica

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.SystemBiletowyWire.*

/** The recorded feeds are replayed through `SystemBiletowyClient` in `SystemBiletowyClientSpec`. */
class SystemBiletowyWireSpec extends AnyFlatSpec with Matchers {

  private val NoEvent = Event(None, None, None, None, None, None, None, None)

  "SystemBiletowyWire.Feed" should "decode a recorded feed: its records keyed by screening id" in {
    val feed = Json.parse(FixtureFile.read("test/resources/fixtures/visualsoft/bilety.kinomikro.pl/service.php/repertoire/list.json.198286f1")).as[Feed]
    val Some(Repertoires.Records(records)) = feed.repertoires: @unchecked
    val first = records.find(_.id.contains("60071")).get
    first.title shouldBe Some("Marsupilami- dubbing ")
    first.date shouldBe Some("2026-09-26T12:00:00+02:00")
    first.url shouldBe Some("/kup-bilet/marsupilami-dubbing-2026-09-25-12-00-1")
    first.event.description should not be empty
  }

  it should "decode a feed that is an error answer, an odd value, or has no repertoires" in {
    Json.parse("""{"error":"boom","code":4}""").as[Feed] shouldBe Feed(None, Some("boom"), Some(4))
    Json.parse("""{"repertoires":3}""").as[Feed] shouldBe Feed(Some(Repertoires.Unexpected("3")), None, None)
    Json.parse("""{"repertoires":null}""").as[Feed] shouldBe Feed(Some(Repertoires.Unexpected("null")), None, None)
    Json.parse("{}").as[Feed] shouldBe Feed(None, None, None)
    Json.parse("""{"repertoires":[]}""").as[Feed] shouldBe Feed(Some(Repertoires.Records(Nil)), None, None)
  }

  it should "read a record with every optional field absent, and mistyped fields as absent" in {
    Json.parse("""{"repertoires":[{}]}""").as[Feed].repertoires shouldBe
      Some(Repertoires.Records(Seq(Record(None, None, None, None, None, NoEvent, None, None))))
    Json.parse("""{"repertoires":[{"id":7,"title":3,"date":null,"event":{"year":2020,"director":" X ","duration":"90"},"location":{"name":" Sala "}}]}""").as[Feed].repertoires shouldBe
      Some(Repertoires.Records(Seq(Record(Some("7"), None, None, None, None, NoEvent.copy(director = Some("X")), None, Some("Sala")))))
  }

  it should "read a null id as the text null, as an id of any type reads as its text" in {
    Json.parse("""{"repertoires":[{"id":null}]}""").as[Feed].repertoires.map { case Repertoires.Records(records) => records.map(_.id); case _ => Nil } shouldBe Some(Seq(Some("null")))
  }
}
