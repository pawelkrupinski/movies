package clients.filmweb_showtimes

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.FilmwebShowtimesWire.*

/** The recorded bodies are replayed through `FilmwebShowtimesClient` in the other filmweb_showtimes specs. */
class FilmwebShowtimesWireSpec extends AnyFlatSpec with Matchers {

  private val Fixtures = "test/resources/fixtures"

  "FilmwebShowtimesWire.seancesReads" should "decode a recorded seances body" in {
    val seances = Json.parse(FixtureFile.read(s"$Fixtures/filmweb-konin/www.filmweb.pl/api/v1/cinema/2405/seances")).as[Seq[Seance]](using seancesReads)
    seances.head shouldBe Seance(Some(10086986), Some("2026-06-07"), Some("15.00"), None, None, false, None, Some("PL"), None)
  }

  it should "decode an empty list, a seance with every field missing, and mistyped fields as absent" in {
    Json.parse("[]").as[Seq[Seance]](using seancesReads) shouldBe empty
    Json.parse("""[{}]""").as[Seq[Seance]](using seancesReads) shouldBe Seq(Seance(None, None, None, None, None, false, None, None, None))
    Json.parse("""[{"film":"3","hours":4,"orderLinks":{"a":1},"3D":"yes","title":"  "}]""").as[Seq[Seance]](using seancesReads) shouldBe
      Seq(Seance(None, None, None, None, None, false, None, None, None))
    Json.parse("""[{"3D":true,"orderLinks":{"10.00":"u"},"title":" T "}]""").as[Seq[Seance]](using seancesReads) shouldBe
      Seq(Seance(None, None, None, Some(Map("10.00" -> "u")), Some("T"), true, None, None, None))
  }

  it should "fail on a body that is no array" in {
    Json.parse("{}").asOpt[Seq[Seance]](using seancesReads) shouldBe None
  }

  "FilmwebShowtimesWire.TitleInfo" should "decode a recorded info body, and one with fields missing" in {
    Json.parse(FixtureFile.read(s"$Fixtures/filmweb-showtimes/www.filmweb.pl/api/v1/title/582/info")).as[TitleInfo] shouldBe
      TitleInfo(Some("Kosmiczny mecz"), Some("Space Jam"), Some(1996), Some("/05/82/582/6932869_1.$.jpg"))
    Json.parse("""{"title":3,"year":"x"}""").as[TitleInfo] shouldBe TitleInfo(None, None, None, None)
  }

  "FilmwebShowtimesWire.CinemaInfo" should "decode a recorded cinema info body, and one with fields missing" in {
    Json.parse(FixtureFile.read(s"$Fixtures/filmweb-showtimes/www.filmweb.pl/api/v1/cinema/633/info")).as[CinemaInfo] shouldBe
      CinemaInfo(Some("Multikino Stary Browar"), Some("Poznań"), Some("Półwiejska 42"), Some(52.40297), Some(16.92974))
    Json.parse("""{"name":7,"lat":"x"}""").as[CinemaInfo] shouldBe CinemaInfo(None, None, None, None, None)
  }
}
