package clients.filmweb_showtimes

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import clients.tools.FixtureFile
import play.api.libs.json.Json
import services.cinemas.pl.FilmwebProgrammesWire.*

/** The recorded programmes are replayed through `FilmwebProgrammes` in `FilmwebProgrammesSpec`. */
class FilmwebProgrammesWireSpec extends AnyFlatSpec with Matchers {

  "FilmwebProgrammesWire.Programme" should "decode a recorded reply: each film's days" in {
    val programme = Json.parse(FixtureFile.read("test/resources/fixtures/filmweb-programmes/www.filmweb.pl/api/v1/showtimes/cinema/1913.8afdef76")).as[Programme]
    programme.filmDates.nonEmpty shouldBe true
    programme.filmDates.values.forall(_.dates.exists(_.nonEmpty)) shouldBe true
  }

  it should "decode a reply with no filmDates, and one whose filmDates is no object" in {
    Json.parse("{}").as[Programme] shouldBe Programme(Map.empty)
    Json.parse("""{"filmDates":[1]}""").as[Programme] shouldBe Programme(Map.empty)
  }

  it should "read a film whose days are no list of strings as having none" in {
    Json.parse("""{"filmDates":{"1":["2026-10-07"],"2":"x","3":[4]}}""").as[Programme] shouldBe
      Programme(Map("1" -> Days(Some(Seq("2026-10-07"))), "2" -> Days(None), "3" -> Days(None)))
  }
}
