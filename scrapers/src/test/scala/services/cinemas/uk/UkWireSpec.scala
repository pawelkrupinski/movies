package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The wire DTOs of the UK parsers: a recorded body decodes, a body missing its optional fields still decodes, a mistyped field reads as absent. */
class UkWireSpec extends AnyFlatSpec with Matchers {

  private val odeon  = "test/resources/fixtures/odeon/vwc.odeon.co.uk/WSVistaWebClient/ocapi/v1"
  private val capitol = FixtureFile.read("test/resources/fixtures/capitol/www.thecapitolhorsham.com/wp-json/wp/v2/events.json")
  private val stellar = FixtureFile.read("test/resources/fixtures/stellar3-beau-sejour/sogscuba.gov.gg/stellar3/stellar3_cruds/crudS3Api.php.136eb7a.json")

  "VistaWire.Showtimes" should "decode the recorded day with its related data" in {
    import VistaWire.given
    val day = Json.parse(FixtureFile.read(s"$odeon/showtimes/by-business-date/2026-07-27.json")).as[VistaWire.Showtimes]
    day.showtimes should not be empty
    day.films.flatMap(_.title) should not be empty
    day.screens should not be empty
    day.showtimes.flatMap(_.siteId) should contain(VistaSiteId("017"))
  }

  it should "decode a body with every optional field missing, and read a mistyped one as absent" in {
    import VistaWire.given
    Json.parse("{}").as[VistaWire.Showtimes] shouldBe VistaWire.Showtimes(Nil, Nil, Nil, Nil, Nil, Nil, Nil)
    val day = Json.parse("""{"showtimes":[{"id":7,"siteId":"S","requires3dGlasses":"yes"},3],"relatedData":{"films":[{"id":"f","title":"x","runtimeInMinutes":"90"}]}}""").as[VistaWire.Showtimes]
    day.showtimes.head shouldBe VistaWire.Showtime(None, Some(VistaSiteId("S")), None, None, None, false, None)
    day.films.map(f => (f.title, f.runtimeInMinutes)) shouldBe Seq((None, None))
  }

  "VistaWire.Sites and ScreeningDates" should "decode the recorded roster and horizon" in {
    import VistaWire.given
    Json.parse(FixtureFile.read(s"$odeon/sites.json")).as[VistaWire.Sites].sites.flatMap(_.id) should contain("017")
    Json.parse(FixtureFile.read(s"$odeon/film-screening-dates.json")).as[VistaWire.ScreeningDates].filmScreeningDates.flatMap(_.businessDate) should not be empty
    Json.parse("[]").as[VistaWire.Sites] shouldBe VistaWire.Sites(Nil)
  }

  "CapitolHorshamWire.Event" should "decode the recorded events and an empty one" in {
    import CapitolHorshamWire.given
    Json.parse(capitol).as[Seq[CapitolHorshamWire.Event]].flatMap(_.link) should not be empty
    Json.parse("""[{"class_list":"x","link":3}]""").as[Seq[CapitolHorshamWire.Event]] shouldBe Seq(CapitolHorshamWire.Event(None, None))
  }

  "Stellar3Wire.Search" should "decode the recorded records, an empty one, and refuse a record that is no object" in {
    import Stellar3Wire.given
    Json.parse(stellar).as[Stellar3Wire.Search].records.flatMap(_.name) should not be empty
    Json.parse("""{"records":[{}]}""").as[Stellar3Wire.Search] shouldBe Stellar3Wire.Search(Seq(Stellar3Wire.Record(None, None, None, None, None, None, None, None)))
    Json.parse("""{"records":[{"show_type":5}]}""").as[Stellar3Wire.Search].records.flatMap(_.showType) shouldBe Nil
    Json.parse("""{"records":[1]}""").validate[Stellar3Wire.Search].isError shouldBe true
  }

  "VistaAuthWire" should "decode claims and the Zyte answer, a mistyped field as absent" in {
    import VistaAuthWire.given
    Json.parse("""{"exp":"soon"}""").as[VistaAuthWire.Claims] shouldBe VistaAuthWire.Claims(None)
    Json.parse("""{"browserHtml":"<p>"}""").as[VistaAuthWire.BrowserHtml] shouldBe VistaAuthWire.BrowserHtml(Some("<p>"))
    Json.parse("{}").as[VistaAuthWire.BrowserHtml] shouldBe VistaAuthWire.BrowserHtml(None)
  }
}
