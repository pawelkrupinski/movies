package services.lookupfill

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.enrichment.ImdbWire
import services.enrichment.ImdbWire.given
import services.enrichment.scraping.JsonLdMovieWire
import services.enrichment.scraping.JsonLdMovieWire.given
import services.lookupfill.TmdbMinimalWire.given
import services.scrapes.{OwnSiteEvidence, OwnSiteWire}
import services.scrapes.OwnSiteWire.given

import java.nio.file.{Files, Paths}
import tools.ThePoint.thePoint

/** The TMDB cut-down body, the JSON-LD `Movie` node, the own-site lists and IMDb's `data` envelope decode a recorded body, and a missing, null or mistyped field decodes as unknown. */
class WireBatchThreeSpec extends AnyFlatSpec with Matchers {

  private def fixture(path: String): JsValue = Json.parse(Files.readString(Paths.get(path)))

  "TmdbMinimalWire.Body" should "decode a recorded film record with its credits, genres and release dates" in {
    val body = fixture("test/resources/fixtures/tmdb/movie-627671-de.json").as[TmdbMinimalWire.Body]
    thePoint {
      body.kept.map(_._1) should contain("title")
      body.genres.getOrElse(Nil).flatMap(_.id) should not be empty
      body.credits should not be empty
      TmdbNormalizer.minimal(body) \ "title" shouldBe a[JsDefined]
    }
  }

  it should "decode an empty object, and any body that is no object, as holding nothing" in {
    val none = TmdbMinimalWire.Body(Nil, None, None, None, None, None, None, None, None, None)
    thePoint {
      Json.obj().as[TmdbMinimalWire.Body] shouldBe none
      Json.arr(1).as[TmdbMinimalWire.Body] shouldBe none
      JsNull.as[TmdbMinimalWire.Body] shouldBe none
    }
  }

  it should "decode missing, null and mistyped fields as unknown, keeping a null block present" in {
    val odd = Json.parse("""{"title":null,"popularity":"x","release_date":3,"production_countries":[{"iso_3166_1":5},7,{"iso_3166_1":"PL"}],
      "alternative_titles":[],"crew":{"job":"Director"},"genres":[{"id":"x"},{"id":18}],"credits":null,"release_dates":null}""").as[TmdbMinimalWire.Body]
    thePoint {
      odd.kept shouldBe Seq("title" -> JsNull)
      odd.popularity shouldBe None
      odd.releaseDate shouldBe None
      odd.countries.map(_.flatMap(_.iso)) shouldBe Some(Seq("PL"))
      odd.alternatives shouldBe None
      odd.crew shouldBe None
      odd.genres.map(_.flatMap(_.id)) shouldBe Some(Seq(18))
      odd.credits shouldBe Some(JsNull)
      odd.releaseDates shouldBe Some(services.identity.measures.TmdbFilmRecordWire.ReleaseDates(Nil))   // present, holding no result
    }
  }

  "JsonLdMovieWire.Movie" should "decode a movie node's name, duration, date and credits, however they are written" in {
    val movie = Json.parse("""{"@type":"Movie","name":" Dreams ","duration":"PT1H","datePublished":"2025-03-01",
      "director":[{"@type":"Person","name":"Michel Franco"},"Dag Johan Haugerud",{"name":" "},4],"actor":{"name":"Jessica Chastain"}}""").as[JsonLdMovieWire.Movie]
    thePoint {
      movie.name shouldBe Some("Dreams")
      movie.duration shouldBe Some("PT1H")
      movie.datePublished shouldBe Some("2025-03-01")
      movie.directors shouldBe Seq("Michel Franco", "Dag Johan Haugerud")
      movie.actors shouldBe Seq("Jessica Chastain")
    }
  }

  it should "decode missing, null and mistyped fields as unknown" in {
    thePoint {
      Json.obj().as[JsonLdMovieWire.Movie] shouldBe JsonLdMovieWire.Movie(None, None, None, Nil, Nil)
      Json.parse("""{"name":5,"duration":" ","datePublished":null,"director":null,"actor":7}""").as[JsonLdMovieWire.Movie].directors shouldBe Nil
      Json.parse("""{"name":5,"duration":" ","datePublished":null,"director":null,"actor":7}""").as[JsonLdMovieWire.Movie] shouldBe
        JsonLdMovieWire.Movie(None, None, None, Nil, Seq(JsonLdMovieWire.Person(None)))
    }
  }

  "OwnSiteWire" should "decode the checked-in closure notices and website list" in {
    val notices = fixture("worker/src/main/resources/closure-notices.json").as[OwnSiteEvidence.Notices]
    notices.closure should not be empty
    notices.parked should not be empty
    OwnSiteEvidence.notices shouldBe notices
    val listed = fixture("worker/src/main/resources/venue-websites.json").as[Map[String, OwnSiteWire.Website]]
    thePoint {
      listed.values.flatMap(_.url) should not be empty
    }
  }

  it should "list the websites that are strings only, the notes left out, and refuse notices missing a list" in {
    thePoint {
      services.scrapes.VenueWebsites.listed(Json.parse("""{"_note":"x","A":"https://a","B":null,"C":5}""").as[Map[String, OwnSiteWire.Website]]) shouldBe Map("A" -> "https://a")
      an[JsResultException] should be thrownBy Json.parse("""{"closure":["x"]}""").as[OwnSiteEvidence.Notices]
    }
  }

  "ImdbWire.Envelope" should "carry the data of an answer as it stands, a null kept, and none when absent or no object" in {
    thePoint {
      Json.parse("""{"data":{"title":null}}""").as[ImdbWire.Envelope].data should not be empty
      Json.parse("""{"data":null}""").as[ImdbWire.Envelope].data shouldBe Some(JsNull)
      Json.parse("""{"errors":[]}""").as[ImdbWire.Envelope].data shouldBe None
      Json.arr().as[ImdbWire.Envelope].data shouldBe None
    }
  }
}
