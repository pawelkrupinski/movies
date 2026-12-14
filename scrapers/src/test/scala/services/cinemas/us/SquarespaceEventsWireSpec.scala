package services.cinemas.us

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** The Squarespace events wire DTO: the recorded collection decodes, an event with every optional field missing still decodes, a mistyped field reads as absent. */
class SquarespaceEventsWireSpec extends AnyFlatSpec with Matchers {
  private val Collection = Json.parse(FixtureFile.read("test/resources/fixtures/squarespace/www.acmescreeningroom.org/now-playing.550cf10e"))

  "SquarespaceEventsWire" should "decode every upcoming event of the recorded collection" in {
    val events = Collection.as[Seq[SquarespaceEventsWire.Event]](using SquarespaceEventsWire.upcomingReads)
    events should not be empty
    events.flatMap(_.title) should not be empty
    events.flatMap(_.startDate) should not be empty
  }

  it should "decode an event with every optional field missing" in {
    Json.obj("upcoming" -> Json.arr(Json.obj())).as[Seq[SquarespaceEventsWire.Event]](using SquarespaceEventsWire.upcomingReads) shouldBe
      Seq(SquarespaceEventsWire.Event(None, None, None, None, None, None))
  }

  it should "read a mistyped field as absent and refuse a body without upcoming events" in {
    val events = Json.obj("upcoming" -> Json.arr(Json.obj("title" -> 3, "startDate" -> "soon", "body" -> "  b  "))).as[Seq[SquarespaceEventsWire.Event]](using SquarespaceEventsWire.upcomingReads)
    events.map(e => (e.title, e.startDate, e.body)) shouldBe Seq((None, None, Some("b")))
    Json.obj("collection" -> Json.obj()).validate[Seq[SquarespaceEventsWire.Event]](using SquarespaceEventsWire.upcomingReads).isError shouldBe true
  }
}
