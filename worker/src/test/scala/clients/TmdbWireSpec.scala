package clients

import clients.TmdbWire.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

import java.nio.file.{Files, Paths}

/** TMDB's wire shapes decode a recorded body, and a missing, null or mistyped field decodes as unknown, never as a failure. */
class TmdbWireSpec extends AnyFlatSpec with Matchers {

  private def fixture(name: String): String = Files.readString(Paths.get("test", "resources", "fixtures", "tmdb", name))

  "Movie" should "decode a recorded details body" in {
    val movie = Json.parse(fixture("movie_311_pl.json")).as[Movie]
    movie.title should not be empty
    movie.credits.map(_.crew) should not be empty
    movie.genres should not be empty
    movie.releaseDate.map(_.take(4)) should not be empty
  }

  it should "decode a body of any other shape to a movie of nothing" in {
    val nothing = Movie(None, None, None, None, None, None, None, Nil, Nil, None, None)
    Seq("{}", "[]", "7", "null", """{"title":5,"genres":"x","runtime":"90"}""")
      .foreach(body => Json.parse(body).as[Movie] shouldBe nothing)
  }

  "Page" should "decode a recorded search, and a search without results or pages as empty" in {
    val page = Json.parse(fixture("search_lalka_2026.json")).as[Page[FilmRow]]
    page.results.flatMap(_.id) should not be empty
    Json.parse("""{"results":null}""").as[Page[FilmRow]] shouldBe Page[FilmRow](Nil, None)
    Json.parse("""{"results":[{"id":"x","title":1}],"total_pages":"2"}""").as[Page[FilmRow]] shouldBe
      Page(Seq(FilmRow(None, None, None, None, None, None)), None)
  }

  "Images, Changes and ExternalIds" should "decode recorded bodies" in {
    Json.parse(fixture("movie_1300968_images.json")).as[Images].posters.flatMap(_.filePath) should not be empty
    Json.parse(fixture("movie_1782278_changes.json")).as[Changes].changes.flatMap(_.key) should not be empty
    Json.parse(fixture("movie_1300968_external_ids.json")).as[ExternalIds].imdbId.exists(_.value.startsWith("tt")) shouldBe true
  }

  "TmdbResponses" should "map a movie's credits and external ids" in {
    val credits = """{"crew":[{"id":5,"job":"Director","name":"A","original_name":"B"},{"id":6,"job":"Editor","name":"C"},{"job":"Director","name":""}]}"""
    TmdbResponses.directorNames(credits) shouldBe Set("A", "B")
    TmdbResponses.crewPersonIds(credits).map(_.value) shouldBe Set(5, 6)
    TmdbResponses.directorNames("{}") shouldBe empty
    TmdbResponses.externalIds("""{"imdb_id":"tt1","wikidata_id":"x"}""") shouldBe
      TmdbClient.ExternalIds(Some(models.ImdbId("tt1")), None)
    TmdbResponses.originalTitle("""{"original_title":""}""") shouldBe None
    TmdbResponses.originalTitle("""{"original_title":"Ö"}""") shouldBe Some("Ö")
  }
}
