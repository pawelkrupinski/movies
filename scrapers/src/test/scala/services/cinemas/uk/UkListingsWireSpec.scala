package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The Picturehouse, WooCommerce and Gwyn Hall wire shapes: a recorded body decodes, a body with every optional field missing still decodes, a mistyped field reads as absent. */
class UkListingsWireSpec extends AnyFlatSpec with Matchers with OptionValues {

  "PicturehouseWire.Schedule" should "decode the recorded schedule: its verdict, films and sessions" in {
    import PicturehouseWire.given
    val schedule = Json.parse(FixtureFile.read("test/resources/fixtures/picturehouse/www.picturehouses.com/api/scheduled-movies-ajax.json")).as[PicturehouseWire.Schedule]
    schedule.response shouldBe Some("success")
    schedule.films.flatMap(_.title) should not be empty
    schedule.films.flatMap(_.sessions).flatMap(_.cinemaId) should not be empty
  }

  it should "decode a body with nothing in it, and read mistyped fields as absent" in {
    import PicturehouseWire.given
    Json.parse("{}").as[PicturehouseWire.Schedule] shouldBe PicturehouseWire.Schedule(None, Nil)
    val film = Json.parse("""{"response":3,"movies":[{"Title":" Dune ","image_url":" ","show_times":[{"CinemaId":7,"SessionAttributesNames":["2D",1]},"x"]},4]}""").as[PicturehouseWire.Schedule]
    film.response shouldBe None
    film.films.map(_.title) shouldBe Seq(Some("Dune"), None)
    film.films.head.posterUrl shouldBe None
    film.films.head.sessions.map(s => (s.cinemaId, s.attributes)) shouldBe Seq((None, Nil), (None, Nil))
  }

  "WooCommerceWire" should "decode the recorded products and category" in {
    import WooCommerceWire.given
    val dir = "test/resources/fixtures/woocommerce/northbayplayhouse.co.uk/wp-json/wp/v2/"
    val products = Json.parse(FixtureFile.read(dir + "product.16e21c1f.json")).as[Seq[WooCommerceWire.Product]]
    products.flatMap(_.link) should not be empty
    products.flatMap(_.content) should not be empty
    products.flatMap(_.posterUrl) should not be empty
    Json.parse(FixtureFile.read(dir + "product_cat.9d201123.json")).as[Seq[WooCommerceWire.Category]] shouldBe Seq(WooCommerceWire.Category(Some(23)))
  }

  it should "decode products and categories with every field missing or mistyped, and refuse a page that is no array" in {
    import WooCommerceWire.given
    Json.parse("""[{},3,{"link":5,"content":{"rendered":7},"_embedded":{"wp:featuredmedia":[]}}]""").as[Seq[WooCommerceWire.Product]] shouldBe Seq.fill(3)(WooCommerceWire.Product(None, None, None))
    Json.parse("""[{"id":"x"},{}]""").as[Seq[WooCommerceWire.Category]] shouldBe Seq.fill(2)(WooCommerceWire.Category(None))
    Json.parse("""{"id":1}""").validate[Seq[WooCommerceWire.Product]].isError shouldBe true
  }

  "GwynHallWire.Feed" should "decode the recorded list: events with their date objects and recurring instances" in {
    import GwynHallWire.given
    val feed = Json.parse(FixtureFile.read("test/resources/fixtures/gwyn-hall/gwynhall.com/wp-json/bigwave-events/v1/events.json")).as[GwynHallWire.Feed]
    val events = feed.events.getOrElse(Nil)
    events.flatMap(_.title) should contain("Hexed")
    events.flatMap(_.date).flatMap(_.startTime) should not be empty
    events.flatMap(_.instances.getOrElse(Nil)).flatMap(_.roomTitle) should not be empty
  }

  it should "decode an event with every field missing, read mistyped fields as absent and drop the events when one is no object" in {
    import GwynHallWire.given
    val empty = GwynHallWire.Occurrence(None, None, None, None, cancelled = false, None, None)
    Json.parse("""{"events":[{}]}""").as[GwynHallWire.Feed] shouldBe GwynHallWire.Feed(Some(Seq(GwynHallWire.Event(None, None, None, None, empty, None, None))))
    val event = Json.parse("""{"events":[{"title":5,"cancelled":"yes","date":"x","recurring_instances":[1]}]}""").as[GwynHallWire.Feed].events.value.head
    (event.title, event.own.cancelled, event.date, event.instances) shouldBe ((None, false, None, None))
    Json.parse("""{"events":[{},1]}""").as[GwynHallWire.Feed] shouldBe GwynHallWire.Feed(None)
    Json.parse("""[]""").as[GwynHallWire.Feed] shouldBe GwynHallWire.Feed(None)
  }
}
