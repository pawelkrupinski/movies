package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The Electric Cinema, Kino Digital, Saffron Screen and Indy wire shapes: a recorded body decodes, a body with every optional field missing still decodes, a mistyped field reads as absent. */
class UkShowingsWireSpec extends AnyFlatSpec with Matchers {

  "ElectricCinemaWire.Data" should "decode the recorded data file: films, screenings and special-screening types" in {
    import ElectricCinemaWire.given
    val data = Json.parse(FixtureFile.read("test/resources/fixtures/electric/www.electriccinema.co.uk/data/data.json")).as[ElectricCinemaWire.Data]
    data.films.flatMap(_._2.title) should not be empty
    data.screenings.flatMap(_.cinema) should contain("603")
    data.types.flatMap(_._2.title) should not be empty
  }

  it should "decode an empty file, read a mistyped field as absent and an entry that is no object as empty" in {
    import ElectricCinemaWire.given
    Json.parse("{}").as[ElectricCinemaWire.Data] shouldBe ElectricCinemaWire.Data(Nil, Nil, Nil)
    val data = Json.parse("""{"films":{"a":{"title":5},"b":"x"},"screenings":{"s":{"cinema":" 603 ","sn":2}}}""").as[ElectricCinemaWire.Data]
    data.films.map(_._1) shouldBe Seq("a", "b")
    data.films.flatMap(_._2.title) shouldBe Nil
    data.screenings.map(s => (s.cinema, s.screen)) shouldBe Seq((Some("603"), None))
  }

  "KinoDigitalWire" should "decode the recorded films, sessions and config" in {
    import KinoDigitalWire.given
    val films    = Json.parse(FixtureFile.read("test/resources/fixtures/kino-digital/www.kinodigital.co.uk/api/kino/rye/films.json")).as[Seq[KinoDigitalWire.Film]]
    val sessions = Json.parse(FixtureFile.read("test/resources/fixtures/kino-digital/www.kinodigital.co.uk/api/kino/rye/sessions.json")).as[Seq[KinoDigitalWire.Session]]
    films.flatMap(_.filmId) should not be empty
    films.flatMap(_.people) should not be empty
    sessions.flatMap(_.salesVia).flatten should contain("WWW")
    Json.parse(FixtureFile.read("test/resources/fixtures/kino-digital/www.kinodigital.co.uk/api/cms/config.json")).as[KinoDigitalWire.Config].resources.flatMap(_.entry) shouldBe Seq("veeziSiteTokens")
  }

  it should "decode a film and a session with every field missing, read mistyped fields as absent and refuse a config with no resources array" in {
    import KinoDigitalWire.given
    Json.parse("""[{},3]""").as[Seq[KinoDigitalWire.Film]] shouldBe Seq.fill(2)(KinoDigitalWire.Film(None, None, None, None, None, None, None, None, None, Nil))
    Json.parse("""[{"Duration":"90","People":{"a":1},"Id":7}]""").as[Seq[KinoDigitalWire.Film]].head shouldBe KinoDigitalWire.Film(None, None, None, None, None, None, None, None, None, Nil)
    Json.parse("""{"Status":"Open","SalesVia":["WWW",1],"Id":"x"}""").as[KinoDigitalWire.Session] shouldBe KinoDigitalWire.Session(Some("Open"), None, None, None, None, None, None, None)
    Json.parse("""{"resources":{}}""").validate[KinoDigitalWire.Config].isError shouldBe true
  }

  "SaffronScreenWire" should "decode the recorded screening and film pages" in {
    import SaffronScreenWire.given
    Json.parse(FixtureFile.read("test/resources/fixtures/saffron/saffronscreen.com/wp-json/wp/v2/screening/page-1.json")).as[Seq[SaffronScreenWire.Screening]].flatMap(_.time) should not be empty
    val films = Json.parse(FixtureFile.read("test/resources/fixtures/saffron/saffronscreen.com/wp-json/wp/v2/film/page-1.json")).as[Seq[SaffronScreenWire.Film]]
    films.flatMap(_.title) should not be empty
    films.flatMap(_.certificate) should not be empty
  }

  it should "decode an element with every field missing, read a number certificate as text and a mistyped field as absent" in {
    import SaffronScreenWire.given
    Json.parse("""[{},"x"]""").as[Seq[SaffronScreenWire.Screening]] shouldBe Seq.fill(2)(SaffronScreenWire.Screening(None, None, None))
    val film = Json.parse("""{"film_id":"f","certificate":15,"title":{"rendered":" T "},"details":4}""").as[SaffronScreenWire.Film]
    (film.filmId.map(_.value), film.certificate, film.title, film.details) shouldBe (Some("f"), Some("15"), Some("T"), None)
  }

  "IndyWire.Answer" should "decode the recorded showings answer and the day list's value" in {
    import IndyWire.given
    val answer = Json.parse(FixtureFile.read("test/resources/fixtures/indy/api-uk.indy.systems/winter-garden-rothesay.showings.json")).as[IndyWire.Answer]
    answer.failed shouldBe false
    val days = answer.payload.get.days.get
    days should not be empty
    days.flatMap(_._2.showings).flatMap(_.film).flatMap(_.name) should not be empty
    Json.parse(FixtureFile.read("test/resources/fixtures/indy/api-uk.indy.systems/winter-garden-rothesay.days.json")).as[IndyWire.Answer].payload.get.datesValue should not be empty
  }

  it should "flag an errors key, even a null one, decode an answer with no data and a day, showing or film that is no object" in {
    import IndyWire.given
    Json.parse("""{"errors":null}""").as[IndyWire.Answer] shouldBe IndyWire.Answer(true, None)
    Json.parse("{}").as[IndyWire.Answer] shouldBe IndyWire.Answer(false, None)
    Json.parse("""{"data":[]}""").as[IndyWire.Answer] shouldBe IndyWire.Answer(false, Some(IndyWire.Payload(None, None)))
    val answer = Json.parse("""{"data":{"d0":4,"d1":{"data":[7,{"published":"yes","movie":null}]}}}""").as[IndyWire.Answer]
    answer.payload.get.days.get.map(_._2.showings.size) shouldBe Seq(0, 2)
    answer.payload.get.days.get.last._2.showings.last shouldBe IndyWire.Showing(false, None, None, None, Nil, Some(IndyWire.Film(None, None, None, None, None, None, None, None, None, None, None, None, None, None)))
  }
}
