package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.uk.GlitterfishWire.*

/** The Glitterfish wire shapes: a recorded miniguide decodes with its films, dates and sessions, a film with every field missing still decodes, a mistyped field reads as absent. */
class GlitterfishWireSpec extends AnyFlatSpec with Matchers {

  "GlitterfishWire" should "decode the recorded Light miniguide's films with their dates and sessions" in {
    val films = GlitterfishGuideParser.miniguideFilms(FixtureFile.read("test/resources/fixtures/glitterfish/walsall.thelight.co.uk/resource/services/miniguide/data.ashx"), "x")
    films should not be empty
    films.flatMap(_.title) should not be empty
    films.flatMap(_.dates).flatMap(_.key) should not be empty
    films.flatMap(_.dates).flatMap(_.sessions).flatMap(_.display) should not be empty
  }

  it should "decode the recorded Parkway miniguide's format groups" in {
    val films = GlitterfishGuideParser.miniguideFilms(FixtureFile.read("test/resources/fixtures/glitterfish/louth.parkwaycinemas.co.uk/resource/services/miniguide/data.ashx"), "x")
    films.flatMap(_.dates).flatMap(_.formats).flatMap(_.sessions) should not be empty
  }

  it should "decode a film with every field missing, and read mistyped fields as absent" in {
    Json.parse("{}").as[Film] shouldBe Film(None, None, None, None, Nil)
    val film = Json.parse("""{"Url":4,"Title":null,"Dates":"x","Cert":["12A"],"Runtime":{}}""").as[Film]
    film shouldBe Film(None, None, None, None, Nil)
    Json.parse("""{"Key":20261203,"Sessions":[{"BOID":7,"Display":"18.40","Collections":[1]}]}""").as[Date].sessions.map(_.display) shouldBe Seq(Some("18.40"))
  }

  it should "refuse a script with no Schedule" in {
    an[IllegalArgumentException] should be thrownBy GlitterfishGuideParser.miniguideFilms("""var __gfminiguidedata = {"Days":[]};""", "x")
  }
}
