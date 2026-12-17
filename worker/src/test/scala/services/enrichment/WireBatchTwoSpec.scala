package services.enrichment

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}

import java.nio.file.{Files, Paths}
import tools.ThePoint.thePoint

/** The IMDb, Filmweb and Wikidata wire shapes decode a recorded body, and a missing, null or mistyped field decodes as unknown. */
class WireBatchTwoSpec extends AnyFlatSpec with Matchers {

  private val client = new ImdbClient(clients.tools.FailingHttpFetch.Unexpected)

  private def fixture(path: String): JsValue = Json.parse(Files.readString(Paths.get(path)))

  "FilmwebWire" should "decode recorded search, info, preview and rating answers" in {
    thePoint {
      fixture("test/resources/fixtures/filmweb/search_skarpetki_4_colon.json").as[FilmwebWire.Search].searchHits.getOrElse(Nil) should not be empty
      fixture("test/resources/fixtures/filmweb/info_skarpetki_4.json").as[FilmwebWire.Info].title should not be empty
      fixture("test/resources/fixtures/filmweb/preview_skarpetki_4.json").as[FilmwebWire.Preview].genres should not be empty
      fixture("test/resources/fixtures/filmweb/rating_skarpetki_4.json").as[FilmwebWire.Rating].rate should not be empty
    }
  }

  it should "decode missing, null and mistyped fields as unknown" in {
    thePoint {
      Json.parse("""{"searchHits":"x"}""").as[FilmwebWire.Search] shouldBe FilmwebWire.Search(None)
      Json.parse("""{"searchHits":[{"type":"film","id":"7"},5]}""").as[FilmwebWire.Search] shouldBe
        FilmwebWire.Search(Some(Seq(FilmwebWire.Hit(Some("film"), None), FilmwebWire.Hit(None, None))))
      Json.parse("""{"title":3,"year":"1999"}""").as[FilmwebWire.Info] shouldBe FilmwebWire.Info(None, None, None)
      Json.parse("""{"directors":{},"genres":[{"name":"x"}],"plot":null,"duration":null}""").as[FilmwebWire.Preview] shouldBe
        FilmwebWire.Preview(Nil, Seq(FilmwebWire.Genre(Some(FilmwebWire.Label(None)))), None, None, Nil, None, None, None)
      Json.parse("""{"rate":"7"}""").as[FilmwebWire.Rating] shouldBe FilmwebWire.Rating(None)
    }
  }

  "WikidataWire" should "decode a recorded entities answer with its claims, labels and a search answer" in {
    val entities = fixture("test/resources/fixtures/wikidata/entities_Q722281.json").as[WikidataWire.Entities].entities.getOrElse(Map.empty)
    thePoint {
      entities.keys should contain("Q722281")
      entities("Q722281").claims.byProperty("P345").flatMap(_.value).flatMap(_.string).headOption.exists(_.startsWith("tt")) shouldBe true
      fixture("test/resources/fixtures/wikidata/search_filmwebid_1118.json").as[WikidataWire.Search].query.flatMap(_.search).getOrElse(Nil) should not be empty
      fixture("test/resources/fixtures/wikidata/sparql_webedia_items.json").as[WikidataWire.Sparql].results.flatMap(_.bindings).getOrElse(Nil) should not be empty
    }
  }

  it should "decode missing, null and mistyped fields as unknown" in {
    thePoint {
      Json.parse("""{"entities":[]}""").as[WikidataWire.Entities] shouldBe WikidataWire.Entities(None)
      Json.parse("""{"labels":{"en":"x"},"aliases":3,"claims":{"P345":"x","P31":[{"mainsnak":{"datavalue":{"value":null}}},7]}}""").as[WikidataWire.Entity] shouldBe
        WikidataWire.Entity(None, None, None, WikidataWire.Claims(Map("P31" -> Seq(
          WikidataWire.Claim(Some(WikidataWire.Value(None, None, None, None, None))), WikidataWire.Claim(None)))))
      Json.parse("""{"search":[{"id":"Q1"},5]}""").as[WikidataWire.Finds] shouldBe WikidataWire.Finds(None)
      Json.parse("""{"query":{"search":"x"}}""").as[WikidataWire.Search] shouldBe WikidataWire.Search(Some(WikidataWire.SearchBlock(None)))
      Json.parse("""{"results":{"bindings":[{"value":{"value":"v"}},[]]}}""").as[WikidataWire.Sparql] shouldBe WikidataWire.Sparql(Some(WikidataWire.Results(None)))
    }
  }

  "ImdbWire.Answer" should "decode a recorded title record" in {
    val title = ImdbWire.titleOf(fixture("test/resources/fixtures/imdb/identity_record_kuzma.json").as[ImdbWire.Answer])
    thePoint {
      title.titleText.flatMap(_.text) should not be empty
      title.principalCredits.getOrElse(Nil) should not be empty
      ImdbClient.identityRecordIn(fixture("test/resources/fixtures/imdb/identity_record_kuzma.json")) should not be empty
    }
  }

  it should "decode a title with its optional fields absent, null or mistyped" in {
    ImdbWire.titleOf(Json.parse("""{"data":{"title":{}}}""").as[ImdbWire.Answer]) shouldBe ImdbWire.titleOf(ImdbWire.Answer(None))
    val odd = Json.parse("""{"data":{"title":{"titleText":"x","releaseYear":{"year":"1999"},"runtime":null,"ratingsSummary":{"aggregateRating":"7"},
      "principalCredits":{},"countriesOfOrigin":[],"akas":{"edges":[1,{"node":{"text":"A"}}]}}}}""")
    thePoint {
      client.parseDetails(odd.toString) shouldBe ImdbClient.Details(None, None, None, Nil, Nil, None, None, Nil, None)
      ImdbClient.titlesIn(odd) shouldBe Seq("A")
      client.parseRating("""{"data":{"title":{"ratingsSummary":{"aggregateRating":7.5,"voteCount":"9"}}}}""") shouldBe None
    }
  }

  it should "tell an object data from a mistyped one" in {
    thePoint {
      Json.parse("""{"data":"x"}""").as[ImdbWire.Answer] shouldBe ImdbWire.Answer(None)
      Json.parse("""{"data":{"title":[]}}""").as[ImdbWire.Answer] shouldBe ImdbWire.Answer(Some(ImdbWire.Data(None)))
    }
  }

  "ImdbWire.Suggestions" should "decode a recorded answer, one without d and one with mistyped entries" in {
    thePoint {
      fixture("test/resources/fixtures/imdb/suggestion_kuzma.json").as[ImdbWire.Suggestions].d.getOrElse(Nil) should not be empty
      Json.parse("""{"d":"x"}""").as[ImdbWire.Suggestions] shouldBe ImdbWire.Suggestions(None)
      Json.parse("""{"d":[7,{"id":5,"y":"1","rank":2}]}""").as[ImdbWire.Suggestions] shouldBe
        ImdbWire.Suggestions(Some(Seq(ImdbWire.Entry(None, None, None, None, None, None), ImdbWire.Entry(None, None, None, None, Some(2), None))))
    }
  }

  "ImdbSearchWire.Data" should "decode recorded searches and mistyped ones" in {
    thePoint {
      ImdbSearch.searchedTitlesIn(fixture("test/resources/fixtures/imdb/title_search_diuna_films_and_series.json").as[ImdbSearchWire.Envelope].data.get) should not be empty
      ImdbSearch.peopleIn(fixture("test/resources/fixtures/imdb/name_search_denis_villeneuve.json").as[ImdbSearchWire.Envelope].data.get) should not be empty
      ImdbSearch.directingCreditsIn(fixture("test/resources/fixtures/imdb/directing_credits_nm0898288.json").as[ImdbSearchWire.Envelope].data.get) should not be empty
      Json.parse("""{"mainSearch":[],"name":3}""").as[ImdbSearchWire.Data] shouldBe ImdbSearchWire.Data(None, Some(ImdbSearchWire.Person(None)))
      Json.parse("""{"data":[]}""").as[ImdbSearchWire.Envelope] shouldBe ImdbSearchWire.Envelope(None)
      fixture("test/resources/fixtures/imdb/name_search_denis_villeneuve.json").as[ImdbSearchWire.Envelope].data.flatMap(_.mainSearch) should not be empty
      Json.parse("""{"data":{}}""").as[ImdbSearchWire.Envelope] shouldBe ImdbSearchWire.Envelope(Some(ImdbSearchWire.Data(None, None)))
    }
  }
}
