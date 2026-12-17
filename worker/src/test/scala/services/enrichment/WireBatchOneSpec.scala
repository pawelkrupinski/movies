package services.enrichment

import models.ImdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}
import services.enrichment.scraping.{RottenTomatoesScorecard, ScorecardWire}
import services.facebook.{FacebookScrape, GraphErrorWire}
import testsupport.SourceTrees

import java.nio.file.{Files, Paths}
import tools.ThePoint.thePoint

/** The OMDb, Cinemeta, Graph-error and scorecard wire shapes decode a recorded body, and a missing, null or mistyped field decodes as unknown. */
class WireBatchOneSpec extends AnyFlatSpec with Matchers {

  private def fixture(dir: String, name: String): String = Files.readString(Paths.get("test", "resources", "fixtures", dir, name))
  private def json(text: String): JsValue = Json.parse(text)

  "OmdbWire.Record" should "decode a recorded movie record" in {
    val record = json(fixture("omdb", "title_aftersun_2022.json")).as[OmdbWire.Record]
    thePoint {
      record.response shouldBe Some("True")
      record.imdbId.map(_.value) shouldBe Some("tt19770238")
      record.title shouldBe Some("Aftersun")
      record.year shouldBe Some("2022")
      record.director shouldBe Some("Charlotte Wells")
    }
  }

  it should "decode a record with missing, null or mistyped fields as unknown ones" in {
    thePoint {
      json("""{"Response":"True","imdbID":"tt1"}""").as[OmdbWire.Record] shouldBe
        OmdbWire.Record(Some("True"), Some(ImdbId("tt1")), None, None, None)
      json("""{"Response":true,"imdbID":7,"Title":null,"Year":2022,"Director":[]}""").as[OmdbWire.Record] shouldBe
        OmdbWire.Record(None, None, None, None, None)
      OMDbClient.candidateFrom(json("""{"Response":"True","imdbID":"nm1","Title":"x"}""")) shouldBe None
    }
  }

  "OmdbWire.Answer" should "decode an answer's envelope and the record or search beside it in one object" in {
    val answer = json(fixture("omdb", "title_aftersun_2022.json")).as[OmdbWire.Answer[OmdbWire.Record]]
    thePoint {
      answer.envelope shouldBe OmdbWire.Envelope(Some("True"), None)
      answer.body.title shouldBe Some("Aftersun")
      json("""{"Search":[{"imdbID":"tt1"}]}""").as[OmdbWire.Answer[OmdbWire.Search]] shouldBe
        OmdbWire.Answer(OmdbWire.Envelope(None, None), OmdbWire.Search(Seq(OmdbWire.SearchHit(Some(ImdbId("tt1"))))))
      json("""{"Response":["True"],"Error":7,"Search":{}}""").as[OmdbWire.Answer[OmdbWire.Search]] shouldBe
        OmdbWire.Answer(OmdbWire.Envelope(None, None), OmdbWire.Search(Nil))
    }
  }

  "OmdbWire.Search and Envelope" should "decode hits and statuses leniently" in {
    thePoint {
      json("""{"Search":[{"imdbID":"tt1"},{"imdbID":5},"x",null],"Response":"True"}""").as[OmdbWire.Search].hits.flatMap(_.imdbId) shouldBe Seq(ImdbId("tt1"))
      json("""{"Search":"x"}""").as[OmdbWire.Search] shouldBe OmdbWire.Search(Nil)
      json(fixture("omdb", "title_not_found.json")).as[OmdbWire.Envelope] shouldBe OmdbWire.Envelope(Some("False"), Some("Movie not found!"))
      json("""{"Response":1,"Error":{}}""").as[OmdbWire.Envelope] shouldBe OmdbWire.Envelope(None, None)
    }
  }

  "CinemetaWire.Catalogue" should "decode a recorded search, an empty one, and a document with no metas" in {
    val metas = json(fixture("cinemeta", "search_aftersun.json")).as[CinemetaWire.Catalogue].metas.getOrElse(Nil)
    thePoint {
      metas.flatMap(_.id) should contain("tt19770238")
      metas.flatMap(_.name) should not be empty
      json(fixture("cinemeta", "search_no_results.json")).as[CinemetaWire.Catalogue].metas shouldBe Some(Nil)
      json("""{"metas":"x"}""").as[CinemetaWire.Catalogue].metas shouldBe None
      json("""{"metas":[{"id":1,"name":null,"releaseInfo":2020},7]}""").as[CinemetaWire.Catalogue].metas shouldBe
        Some(Seq(CinemetaWire.Meta(None, None, None), CinemetaWire.Meta(None, None, None)))
    }
  }

  "GraphErrorWire.Body" should "decode a recorded Graph error and a mistyped one" in {
    val error = json(Files.readString(SourceTrees("worker/src/test/resources/fixtures/facebook-graph").file("scrape-without-token-400.json")))
      .as[GraphErrorWire.Body].error
    thePoint {
      error.flatMap(_.code) shouldBe Some(100)
      error.flatMap(_.message) should not be empty
      json("""{"error":{"code":"4","message":3}}""").as[GraphErrorWire.Body] shouldBe GraphErrorWire.Body(Some(GraphErrorWire.Error(None, None)))
      json("""{"error":"x"}""").as[GraphErrorWire.Body].error shouldBe Some(GraphErrorWire.Error(None, None))
      FacebookScrape.errorOf("not json") shouldBe ((None, None))
    }
  }

  "ScorecardWire.Scorecard" should "decode a recorded island, one without a score and one with a mistyped score" in {
    val island = RottenTomatoesScorecard.blocks(fixture("rottentomatoes", "movie_scorecard_criticsscore.html")).head
    thePoint {
      RottenTomatoesScorecard.scoreIn(island) shouldBe RottenTomatoesScorecard.criticsScore(fixture("rottentomatoes", "movie_scorecard_criticsscore.html"))
      RottenTomatoesScorecard.scoreIn(island) should not be empty
      json("""{"criticsScore":{}}""").as[ScorecardWire.Scorecard] shouldBe ScorecardWire.Scorecard(Some(ScorecardWire.CriticsScore(None)))
      RottenTomatoesScorecard.scoreIn("""{"criticsScore":{"score":"94"}}""") shouldBe Some(94)
      RottenTomatoesScorecard.scoreIn("""{"criticsScore":{"score":[]}}""") shouldBe None
      RottenTomatoesScorecard.scoreIn("""{"criticsScore":5}""") shouldBe None
    }
  }
}
