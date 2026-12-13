package clients.kino_grunwald

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.common.SiteFilmId
import services.cinemas.pl.{KinoGrunwaldClient, KinoGrunwaldWire}

class KinoGrunwaldWireSpec extends AnyFlatSpec with Matchers {

  private def decode(json: String) = Json.parse(json).as[KinoGrunwaldWire.Feed]

  "KinoGrunwaldWire.Feed reads" should "decode the recorded programme" in {
    val feed = decode(new FakeHttpFetch("kino-grunwald").get(KinoGrunwaldClient.FeedUrl))
    feed.movies should not be empty
    feed.screenings should not be empty
  }

  it should "decode an empty feed and entries with every optional field missing" in {
    decode("{}") shouldBe KinoGrunwaldWire.Feed(Seq.empty, Seq.empty, Seq.empty)
    decode("""{"movies":[{}],"screenings":[{}]}""") shouldBe KinoGrunwaldWire.Feed(
      Seq(KinoGrunwaldWire.Movie(None, None, None, None, None, None, None, None, None)),
      Seq(KinoGrunwaldWire.Screening(None, None, None, draft = false)), Seq.empty)
  }

  it should "tolerate mistyped fields: a blank text is absent, a non-boolean draft is no draft, a bad entry is dropped" in {
    val feed = decode("""{"movies":[{"id":"a","title":" T ","poster":" ","duration":"90"},4],"screenings":[{"draft":"true"},{"draft":true},"x"],"draftWeeks":["2026-12-04"]}""")
    feed.movies.head shouldBe KinoGrunwaldWire.Movie(Some(SiteFilmId("a")), Some("T"), None, None, None, None, None, None, None)
    feed.screenings.map(_.draft) shouldBe Seq(false, true, false)
    feed.draftWeeks shouldBe Seq("2026-12-04")
  }
}
