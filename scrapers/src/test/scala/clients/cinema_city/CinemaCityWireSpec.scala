package clients.cinema_city

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.common.SiteFilmId
import services.cinemas.pl.{CinemaCityClient, CinemaCityFilmPage, CinemaCityWire}
import java.time.LocalDate

class CinemaCityWireSpec extends AnyFlatSpec with Matchers {
  import CinemaCityWire.*

  private val recorded = new FakeHttpFetch("cinema-city-kinepolis")
  private val base     = CinemaCityClient.BaseApiUrl

  "DayResponse reads" should "decode a recorded day with its films and events" in {
    val day = Json.parse(recorded.get(s"$base/film-events/in-cinema/1081/at-date/2026-05-13?attr=&lang=pl_PL")).as[DayResponse]
    day.films should not be empty
    day.events should not be empty
    day.films.flatMap(_.id) should not be empty
  }

  it should "decode a film with only the optional fields missing" in {
    val day = Json.parse("""{"body":{"films":[{"id":"1"}],"events":[{}]}}""").as[DayResponse]
    day.films shouldBe Seq(Film(Some(SiteFilmId("1")), None, None, None, None, None, None))
    day.events shouldBe Seq(Event(None, None, None, None, None))
  }

  it should "decode a malformed entry (not an object) as all-absent, which the mapping drops" in {
    val day = Json.parse("""{"body":{"films":["x",{"id":"1","name":"A"}],"events":[7]}}""").as[DayResponse]
    day.films.flatMap(_.id) shouldBe Seq(SiteFilmId("1"))
  }

  it should "read releaseYear as a String or an Int, and a non-numeric one as absent" in {
    def year(js: String) =
      Json.parse(s"""{"body":{"films":[{"id":"1","name":"A","releaseYear":$js}],"events":[]}}""").as[DayResponse].films.head.releaseYear
    year("\"2026\"") shouldBe Some(2026)
    year("2026") shouldBe Some(2026)
    year("\"soon\"") shouldBe None
    year("null") shouldBe None
  }

  it should "fail on a body without its films and events lists" in {
    an[Exception] should be thrownBy Json.parse("""{"body":{"films":[]}}""").as[DayResponse]
  }

  "DatesResponse reads" should "decode the recorded dates" in {
    val dates = Json.parse(recorded.get(s"$base/dates/in-cinema/1081/until/2027-01-01?attr=&lang=pl_PL")).as[DatesResponse]
    dates.dates.headOption.map(LocalDate.parse) shouldBe Some(LocalDate.of(2026, 5, 13))
  }

  "FilmDetailsBlob reads" should "decode an empty object and tolerate wrongly typed fields" in {
    Json.parse("{}").as[FilmDetailsBlob] shouldBe FilmDetailsBlob(None, None, None, None, None, None, None, None)
    Json.parse("""{"cast":5,"categoriesAttributes":["a",1],"mediaList":[{"type":"Video"},3]}""").as[FilmDetailsBlob] shouldBe
      FilmDetailsBlob(None, None, None, None, Some(Seq("a")), None, Some(Seq(Media(Some("Video"), None), Media(None, None))), None)
  }

  "parseDetails" should "take the trailer from a Video media entry when videoLink is empty" in {
    val html = """var filmDetails = {"videoLink":"","mediaList":[{"type":"Image","url":"x"},{"type":"Video","url":"https://youtu.be/dQw4w9WgXcQ"}]};"""
    CinemaCityFilmPage.parseDetails(html).trailerUrl.isDefined shouldBe true
  }

  it should "give an empty detail for a page without the blob" in {
    CinemaCityFilmPage.parseDetails("<html></html>") shouldBe CinemaCityFilmPage.Details.empty
  }
}
