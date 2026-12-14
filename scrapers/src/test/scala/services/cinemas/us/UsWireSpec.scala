package services.cinemas.us

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The wire DTOs of the US parsers: a recorded body decodes, a body missing its optional fields still decodes, a mistyped field reads as absent. */
class UsWireSpec extends AnyFlatSpec with Matchers with org.scalatest.OptionValues {

  private val amcDay  = FixtureFile.read("test/resources/fixtures/amc/graph.amctheatres.com/amc-town-center-20-2026-09-05.json")
  private val regal   = "test/resources/fixtures/regal/www.regmovies.com/api"
  private val alamo   = "test/resources/fixtures/alamo-drafthouse/drafthouse.com/s/mother/v2/schedule"

  "AmcWire.Day" should "decode the recorded day with its films, formats and screenings" in {
    import AmcWire.given
    val day = Json.parse(amcDay).as[AmcWire.Day]
    day.items should not be empty
    day.items.flatMap(_.movie).flatMap(_.slug) should not be empty
    day.items.flatMap(_.theatres).flatMap(_.formats).flatMap(_.showtimes).flatMap(_.showDateTimeUtc) should not be empty
  }

  it should "decode a film missing every optional field, and read a mistyped one as absent" in {
    import AmcWire.given
    Json.parse("""{"data":{"viewer":{"user":{"movies":{"items":[{}]}}}}}""").as[AmcWire.Day] shouldBe AmcWire.Day(Seq(AmcWire.Item(None, Nil)))
    val day = Json.parse("""{"data":{"viewer":{"user":{"movies":{"items":[{"movie":{"name":"A","runTime":"90","slug":7},"theatres":[{"formats":"x"}]}]}}}}}""").as[AmcWire.Day]
    day.items.flatMap(_.movie).map(m => (m.name, m.runTime, m.slug)) shouldBe Seq((Some("A"), None, None))
    Json.parse("""{"data":{}}""").asOpt[AmcWire.Day] shouldBe None
  }

  "RegalWire" should "decode the recorded day, index and detail" in {
    import RegalWire.given
    val day = Json.parse(FixtureFile.read(s"$regal/getShowtimes-batch-2026-09-12.json")).as[RegalWire.Day]
    day.shows.getOrElse(Nil).flatMap(_.films).flatMap(_.performances).flatMap(_.calendarShowTime) should not be empty
    Json.parse(FixtureFile.read(s"$regal/getShowtimes-index.json")).as[RegalWire.Dates].datesWithShows.getOrElse(Nil) should not be empty
    val detail = Json.parse(FixtureFile.read(s"$regal/Movies-HO00021207.json")).as[RegalWire.Detail](using RegalWire.detailReads)
    detail.longDescription.orElse(detail.description) should not be empty
  }

  it should "decode with every optional field missing, a number or string auditorium, and a mistyped field as absent" in {
    import RegalWire.given
    Json.parse("{}").as[RegalWire.Day] shouldBe RegalWire.Day(None)
    Json.parse("""{"shows":[{"TheatreCode":1,"Film":[{"Title":" T ","Performances":[{"Auditorium":6},{"Auditorium":" 7 "},{"Auditorium":true,"PerformanceAttributes":[1]}]}]}]}""")
      .as[RegalWire.Day].shows.value.flatMap(_.films).flatMap(_.performances).map(_.auditorium) shouldBe Seq(Some("6"), Some("7"), None)
    Json.parse("""[{"Duration":"90"}]""").as[RegalWire.Detail](using RegalWire.detailReads).duration shouldBe None
  }

  "AlamoDrafthouseWire" should "decode the recorded venue and show detail" in {
    val venue = Json.parse(FixtureFile.read(s"$alamo/venue/lakeline")).as[AlamoDrafthouseWire.Venue](using AlamoDrafthouseWire.venueReads)
    venue.sessions.flatMap(_.showTimeClt) should not be empty
    venue.presentations.flatMap(_.show).flatMap(_.title) should not be empty
    venue.market.flatMap(_.cinemas).flatMap(_.slug) should contain("lakeline")
    val detail = Json.parse(FixtureFile.read(s"$alamo/presentation/the-odyssey")).as[AlamoDrafthouseWire.Detail](using AlamoDrafthouseWire.detailReads)
    detail.title should not be empty
  }

  it should "decode with every optional field missing, and read a mistyped one as absent" in {
    Json.parse("{}").as[AlamoDrafthouseWire.Venue](using AlamoDrafthouseWire.venueReads) shouldBe AlamoDrafthouseWire.Venue(Nil, Nil, Nil, Nil)
    val venue = Json.parse("""{"data":{"sessions":[{"screenNumber":3,"isHidden":"no","sessionAttributeSlugs":["a",1]},"x"],"formats":{}}}""")
      .as[AlamoDrafthouseWire.Venue](using AlamoDrafthouseWire.venueReads)
    venue.sessions.head.screenNumber shouldBe None
    venue.sessions.head.isHidden shouldBe false
    venue.sessions.head.sessionAttributeSlugs shouldBe Nil
    venue.formats shouldBe Nil
  }
}
