package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The Spektrix wire shapes: a recorded answer decodes, an element with every field missing still decodes, a mistyped field reads as absent. */
class SpektrixWireSpec extends AnyFlatSpec with Matchers {

  private val OnFife = "test/resources/fixtures/spektrix/system.spektrix.com/onfife/api/v3/"

  "SpektrixWire.Event" should "decode the recorded events with their attributes and slot durations" in {
    val events = Json.parse(FixtureFile.read(OnFife + "events.bb5e0b48")).as[Seq[SpektrixWire.Event]]
    events should not be empty
    events.flatMap(_.id) should not be empty
    events.flatMap(_.name) should not be empty
    events.exists(_.attributes.texts.nonEmpty) shouldBe true
  }

  it should "decode an event with every field missing, read mistyped fields as absent and keep the attributes' strings and true flags" in {
    val empty = SpektrixWire.Event(None, None, None, None, None, None, SpektrixWire.Attributes.Empty)
    Json.parse("{}").as[SpektrixWire.Event] shouldBe empty
    Json.parse("""{"id":4,"name":" ","duration":"long","webUrl":null}""").as[SpektrixWire.Event] shouldBe
      empty.copy(attributes = SpektrixWire.Attributes(Seq("name" -> " ", "duration" -> "long"), Nil))
    Json.parse("""[1]""").as[Seq[SpektrixWire.Event]] shouldBe Seq(empty)
    Json.parse("""{"id":"1","name":" Hamnet ","attribute_Genre":"Drama","attribute_Film":true,"attribute_Gig":false,"attribute_Count":3}""").as[SpektrixWire.Event] shouldBe
      SpektrixWire.Event(Some("1"), Some("Hamnet"), None, None, None, None, SpektrixWire.Attributes(Seq("id" -> "1", "name" -> " Hamnet ", "attribute_Genre" -> "Drama"), Seq("attribute_Film")))
  }

  "SpektrixWire.Instance" should "decode the recorded performances with their event and plan" in {
    val instances = Json.parse(FixtureFile.read(OnFife + "instances.73ec7df8")).as[Seq[SpektrixWire.Instance]]
    instances should not be empty
    instances.flatMap(_.event.id) should not be empty
    instances.flatMap(_.start) should not be empty
    instances.flatMap(_.plan) should not be empty
  }

  it should "decode a performance with every field missing and read only a JSON true as cancelled" in {
    Json.parse("{}").as[SpektrixWire.Instance] shouldBe SpektrixWire.Instance(false, SpektrixWire.Ref(None), None, None, SpektrixWire.Attributes.Empty)
    Json.parse("""{"cancelled":"true"}""").as[SpektrixWire.Instance].cancelled shouldBe false
    Json.parse("""{"cancelled":true,"event":{"id":"e1"},"planId":"p1"}""").as[SpektrixWire.Instance] shouldBe
      SpektrixWire.Instance(true, SpektrixWire.Ref(Some("e1")), None, Some(SpektrixPlanId("p1")), SpektrixWire.Attributes(Seq("planId" -> "p1"), Seq("cancelled")))
  }

  "SpektrixWire.Venue and Plan" should "decode the recorded venue list and plan, and an empty object of each" in {
    val venues = Json.parse(FixtureFile.read(OnFife + "venues")).as[Seq[SpektrixWire.Venue]]
    venues.flatMap(_.id) should not be empty
    venues.flatMap(_.name) should not be empty
    val plan = Json.parse(FixtureFile.read(OnFife + "plans/1639ARJMJSPVMSPJHSHMVJNKVTMGLTBMK")).as[SpektrixWire.Plan]
    plan.venue.id should not be empty
    Json.parse("{}").as[SpektrixWire.Venue] shouldBe SpektrixWire.Venue(None, None)
    Json.parse("{}").as[SpektrixWire.Plan] shouldBe SpektrixWire.Plan(SpektrixWire.Ref(None))
  }
}
