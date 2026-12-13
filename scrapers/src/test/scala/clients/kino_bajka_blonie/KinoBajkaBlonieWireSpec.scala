package clients.kino_bajka_blonie

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.KinoBajkaBlonieWire

/** The recorded film-dates answers are replayed through the client in `KinoBajkaBlonieClientSpec`. */
class KinoBajkaBlonieWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoBajkaBlonieWire.FilmDates]

  "KinoBajkaBlonieWire.FilmDates reads" should "read data.html" in {
    decode("""{"success":true,"data":{"html":"<article/>"}}""") shouldBe KinoBajkaBlonieWire.FilmDates(Some("<article/>"))
  }

  it should "decode an answer with no html: an empty object, a bare 0, a failure, a mistyped html" in {
    all(Seq("{}", "0", """{"success":false}""", """{"data":{"html":3}}""").map(decode)) shouldBe KinoBajkaBlonieWire.FilmDates(None)
  }
}
