package services.cinemas

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.pl.{Cinema1Client, Cinema1Id, Cinema1Wire}

import java.time.LocalDate

class Cinema1WireSpec extends AnyFlatSpec with Matchers {
  private val recorded = new FakeHttpFetch("cinema1-gdansk")
  private val cinemaId = Cinema1Id("8d3b10d9-f892-4f57-bf74-9f86905ce3ea")
  private val today    = LocalDate.of(2026, 9, 13)

  "Cinema1Wire.Screening reads" should "decode the recorded screening list" in {
    val raw = recorded.get(Cinema1Client.screeningsUrl(cinemaId, today.atStartOfDay, today.plusYears(1).atStartOfDay))
    val screenings = Json.parse(raw).as[Seq[Cinema1Wire.Screening]](using Cinema1Wire.screeningsReads)
    screenings should not be empty
    screenings.flatMap(_.id) should have size screenings.size.toLong
  }

  it should "decode an entry with every optional field missing" in {
    Json.parse("""[{}]""").as[Seq[Cinema1Wire.Screening]](using Cinema1Wire.screeningsReads) shouldBe
      Seq(Cinema1Wire.Screening(None, None, None, None, None, None))
  }

  "Cinema1Wire.Movie reads" should "decode an empty object and tolerate wrongly typed fields" in {
    Json.parse("{}").as[Cinema1Wire.Movie] shouldBe Cinema1Wire.Movie(None, None, None, None, None, None, None, None, None, None, None, None)
    val m = Json.parse("""{"title":"  A ","duration":"99","genres":[{"name":"Dramat"},{}],"ratings":[{"value":"12"}]}""").as[Cinema1Wire.Movie]
    m.title shouldBe Some("A")
    m.duration shouldBe None
    m.genres.map(_.flatMap(_.name)) shouldBe Some(Seq("Dramat"))
    m.ratings.map(_.flatMap(_.value)) shouldBe Some(Seq("12"))
  }

  "Cinema1Client mapping" should "drop a screening without ids and a movie without a title" in {
    Cinema1Client.parseScreenings("""[{"id":"s"},{"id":"s","movieId":"m","screenId":"r","screeningTimeFrom":"2026-09-13T10:00:00+02:00"}]""") should have size 1
    Cinema1Client.parseMovie("""{"description":"x"}""") shouldBe None
    Cinema1Client.parseMovie("""{"title":"T","duration":0,"yearOfProduction":"","originalTitle":"t"}""").map(m => (m.runtimeMinutes, m.releaseYear, m.originalTitle)) shouldBe Some((None, None, None))
  }

  it should "read a room list, dropping a nameless room" in {
    Cinema1Client.parseScreenHeads("""[{"id":"a","name":"Sala 1"},{"id":"b","name":""},{"name":"x"}]""").values.toSeq shouldBe Seq("Sala 1")
  }
}
