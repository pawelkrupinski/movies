package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The Events Calendar, Squarespace and Savoy wire shapes: a recorded body decodes, a body with every optional field missing still decodes, a mistyped field reads as absent. */
class UkSiteWireSpec extends AnyFlatSpec with Matchers with OptionValues {

  "EventsCalendarWire.Page" should "decode a recorded page: its events and page count" in {
    import EventsCalendarWire.given
    val page = Json.parse(FixtureFile.read("test/resources/fixtures/events-calendar/totnescinema.co.uk/03/wp-json/tribe/events/v1/events.897fae76")).as[EventsCalendarWire.Page]
    page.events.value.flatMap(_.title) should not be empty
    page.events.value.flatMap(_.startDate) should not be empty
    page.events.value.flatMap(_.id) should not be empty
    page.totalPages should not be empty
  }

  it should "decode an event with every field missing, keep the id as the JSON sends it and drop the events when one is no object" in {
    import EventsCalendarWire.given
    Json.parse("""{"events":[{}]}""").as[EventsCalendarWire.Page] shouldBe EventsCalendarWire.Page(Some(Seq(EventsCalendarWire.Event(None, None, None, None, None, None))), None)
    val event = Json.parse("""{"total_pages":"2","events":[{"id":"7","title":" A ","image":{"url":""},"url":3}]}""").as[EventsCalendarWire.Page]
    event.totalPages shouldBe None
    event.events.value shouldBe Seq(EventsCalendarWire.Event(Some("A"), None, None, None, None, Some("\"7\"")))
    Json.parse("""{"events":[{},1]}""").as[EventsCalendarWire.Page].events shouldBe None
  }

  "SquarespaceWire.Collection" should "decode the recorded collection: its upcoming events" in {
    import SquarespaceWire.given
    val events = Json.parse(FixtureFile.read("test/resources/fixtures/rbc/rbcfilmtheatre.co.uk/all-listings.550cf10e.json")).as[SquarespaceWire.Collection].upcoming.value
    events.flatMap(_.title) should not be empty
    events.flatMap(_.startDate) should not be empty
    events.flatMap(_.tags) should not be empty
  }

  it should "decode an event with every field missing, read mistyped fields as absent and drop the events when one is no object" in {
    import SquarespaceWire.given
    Json.parse("""{"upcoming":[{}]}""").as[SquarespaceWire.Collection] shouldBe SquarespaceWire.Collection(Some(Seq(SquarespaceWire.Event(None, None, Nil, None, None, None, None))))
    Json.parse("""{"upcoming":[{"title":5,"startDate":"1","tags":["a",1],"body":" "}]}""").as[SquarespaceWire.Collection].upcoming.value shouldBe Seq(SquarespaceWire.Event(None, None, Nil, None, None, None, None))
    Json.parse("""{"upcoming":[{},"x"]}""").as[SquarespaceWire.Collection] shouldBe SquarespaceWire.Collection(None)
  }

  "SavoyWire.Programme" should "decode a recorded Events literal: events with their performances" in {
    import SavoyWire.given
    val html    = FixtureFile.read("test/resources/fixtures/savoy-captures/phoenixcinema-whatson-2026-10-13.html")
    val start   = html.indexOf('{', html.indexOf("var Events ="))
    val script  = html.substring(start, html.indexOf("</script>", start))
    val literal = script.substring(0, script.lastIndexOf('}') + 1)
    val events  = Json.parse(literal).as[SavoyWire.Programme].events.value
    events.flatMap(_.title) should not be empty
    events.flatMap(_.performances).flatMap(_.startDate) should not be empty
    events.flatMap(_.id) should not be empty
  }

  it should "decode an event with every field missing, read mistyped fields as absent and drop the events when one is no object" in {
    import SavoyWire.given
    val bare = SavoyWire.Event(None, None, None, None, None, None, None, None, None, None, None, None, None, Nil)
    Json.parse("""{"Events":[{}]}""").as[SavoyWire.Programme] shouldBe SavoyWire.Programme(Some(Seq(bare)))
    Json.parse("""{"Events":[{"Title":4,"RunningTime":"90","ID":"x","Performances":[1]}]}""").as[SavoyWire.Programme].events.value shouldBe Seq(bare)
    Json.parse("""{"Events":[{},2]}""").as[SavoyWire.Programme] shouldBe SavoyWire.Programme(None)
  }
}
