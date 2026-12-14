package clients.helios

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.common.SiteFilmId
import services.cinemas.pl.HeliosRestWire.*
import clients.tools.FixtureFile

/** The recorded bodies are replayed through `HeliosClient` in the other Helios specs. */
class HeliosRestWireSpec extends AnyFlatSpec with Matchers {

  private val Rest = "test/resources/fixtures/helios-outlet-park/restapi.helios.pl/api"

  "HeliosRestWire.Movie" should "decode a recorded film body" in {
    val movie = Json.parse(FixtureFile.read(s"$Rest/movie/d3c44ec0-e729-40f5-8bd1-0ad86a52d7c7")).as[Movie]
    movie.title shouldBe Some("Obsesja")
    movie.originalTitle shouldBe Some("Obsession")
    movie.duration shouldBe Some(109)
    movie.genres shouldBe Seq("horror")
    movie.trailer shouldBe Some("https://www.youtube.com/embed/T1s2hVar3f0")
    movie.poster shouldBe Some("https://movies.helios.pl/images/Obsesjaplakat.jpg")
    movie.rating shouldBe Some(Rating(Some("15"), Some("15"), Some("od lat 15")))
  }

  it should "decode a body with every optional field absent" in {
    Json.parse("{}").as[Movie] shouldBe Movie(None, None, None, None, None, None, None, None, None, None, Nil, None, None)
  }

  it should "read a mistyped field as absent, and the first entry of a list only" in {
    val movie = Json.parse("""{"title":4,"duration":"x","posters":[7,"http://p"],"trailers":[],"genres":["dramat",{"name":"komedia"}],"ratings":[3],"country":" "}""").as[Movie]
    movie shouldBe Movie(None, None, None, None, None, None, None, None, None, None, Seq("komedia"), None, Some(Rating(None, None, None)))
  }

  "HeliosRestWire.screeningsReads" should "decode a recorded screening list and drop a malformed entry" in {
    val screenings = Json.parse(FixtureFile.read(s"$Rest/cinema/b898bbed-7ab6-428f-a57b-26d6b6e6a04b/screening.b249fcdd"))
      .as[Seq[Screening]](using screeningsReads)
    screenings.head.id shouldBe Some("7e4acd33-588f-4794-a044-68d1c3ca824c")
    screenings.head.timeFrom shouldBe Some("2026-06-07T11:45:00+02:00")
    Json.parse("""[{"id":3},"x",{}]""").as[Seq[Screening]](using screeningsReads) shouldBe
      Seq(Screening(None, None, None, None, None), Screening(None, None, None, None, None), Screening(None, None, None, None, None))
  }

  "HeliosRestWire.eventsReads" should "decode a recorded event list, with its items" in {
    val events = Json.parse(FixtureFile.read(s"$Rest/cinema/b898bbed-7ab6-428f-a57b-26d6b6e6a04b/event.b249fcdd")).as[Seq[Event]](using eventsReads)
    events.head.screeningId.isDefined shouldBe true
    Json.parse("""[{"items":[{"movieId":"m"},{"movieId":1}]},{"items":"x"}]""").as[Seq[Event]](using eventsReads).map(_.items) shouldBe
      Seq(Some(Seq(EventItem(Some(SiteFilmId("m"))), EventItem(None))), None)
  }

  "HeliosRestWire.Screen" should "read the room name, absent or mistyped as none" in {
    Json.parse(FixtureFile.read(s"$Rest/cinema/b898bbed-7ab6-428f-a57b-26d6b6e6a04b/screen/80d2b3a5-5505-42c2-bd2f-a9b75a362f05")).as[Screen] shouldBe Screen(Some("Sala 7"))
    Json.parse("""{"name":7}""").as[Screen] shouldBe Screen(None)
  }
}
