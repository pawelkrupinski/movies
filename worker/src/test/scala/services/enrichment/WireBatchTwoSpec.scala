package services.enrichment

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}

import java.nio.file.{Files, Paths}

/** The Filmweb and Wikidata wire shapes decode a recorded body, and a missing, null or mistyped field decodes as unknown. */
class WireBatchTwoSpec extends AnyFlatSpec with Matchers {

  private def fixture(path: String): JsValue = Json.parse(Files.readString(Paths.get(path)))

  "FilmwebWire" should "decode recorded search, info, preview and rating answers" in {
    fixture("test/resources/fixtures/filmweb/search_skarpetki_4_colon.json").as[FilmwebWire.Search].searchHits.getOrElse(Nil) should not be empty
    fixture("test/resources/fixtures/filmweb/info_skarpetki_4.json").as[FilmwebWire.Info].title should not be empty
    fixture("test/resources/fixtures/filmweb/preview_skarpetki_4.json").as[FilmwebWire.Preview].genres should not be empty
    fixture("test/resources/fixtures/filmweb/rating_skarpetki_4.json").as[FilmwebWire.Rating].rate should not be empty
  }

  it should "decode missing, null and mistyped fields as unknown" in {
    Json.parse("""{"searchHits":"x"}""").as[FilmwebWire.Search] shouldBe FilmwebWire.Search(None)
    Json.parse("""{"searchHits":[{"type":"film","id":"7"},5]}""").as[FilmwebWire.Search] shouldBe
      FilmwebWire.Search(Some(Seq(FilmwebWire.Hit(Some("film"), None), FilmwebWire.Hit(None, None))))
    Json.parse("""{"title":3,"year":"1999"}""").as[FilmwebWire.Info] shouldBe FilmwebWire.Info(None, None, None)
    Json.parse("""{"directors":{},"genres":[{"name":"x"}],"plot":null,"duration":null}""").as[FilmwebWire.Preview] shouldBe
      FilmwebWire.Preview(Nil, Seq(FilmwebWire.Genre(Some(FilmwebWire.Label(None)))), None, None, Nil, None, None, None)
    Json.parse("""{"rate":"7"}""").as[FilmwebWire.Rating] shouldBe FilmwebWire.Rating(None)
  }

  "WikidataWire" should "decode a recorded entities answer with its claims, labels and a search answer" in {
    val entities = fixture("test/resources/fixtures/wikidata/entities_Q722281.json").as[WikidataWire.Entities].entities.getOrElse(Map.empty)
    entities.keys should contain("Q722281")
    entities("Q722281").claims.byProperty("P345").flatMap(_.value).flatMap(_.string).headOption.exists(_.startsWith("tt")) shouldBe true
    fixture("test/resources/fixtures/wikidata/search_filmwebid_1118.json").as[WikidataWire.Search].query.flatMap(_.search).getOrElse(Nil) should not be empty
    fixture("test/resources/fixtures/wikidata/sparql_webedia_items.json").as[WikidataWire.Sparql].results.flatMap(_.bindings).getOrElse(Nil) should not be empty
  }

  it should "decode missing, null and mistyped fields as unknown" in {
    Json.parse("""{"entities":[]}""").as[WikidataWire.Entities] shouldBe WikidataWire.Entities(None)
    Json.parse("""{"labels":{"en":"x"},"aliases":3,"claims":{"P345":"x","P31":[{"mainsnak":{"datavalue":{"value":null}}},7]}}""").as[WikidataWire.Entity] shouldBe
      WikidataWire.Entity(None, None, None, WikidataWire.Claims(Map("P31" -> Seq(
        WikidataWire.Claim(Some(WikidataWire.Value(None, None, None, None, None))), WikidataWire.Claim(None)))))
    Json.parse("""{"search":[{"id":"Q1"},5]}""").as[WikidataWire.Finds] shouldBe WikidataWire.Finds(None)
    Json.parse("""{"query":{"search":"x"}}""").as[WikidataWire.Search] shouldBe WikidataWire.Search(Some(WikidataWire.SearchBlock(None)))
    Json.parse("""{"results":{"bindings":[{"value":{"value":"v"}},[]]}}""").as[WikidataWire.Sparql] shouldBe WikidataWire.Sparql(Some(WikidataWire.Results(None)))
  }
}
