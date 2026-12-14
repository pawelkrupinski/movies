package services.enrichment

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}

import java.nio.file.{Files, Paths}

/** IMDb's wire shapes decode a recorded body, and a missing, null or mistyped field decodes as unknown. */
class ImdbWireSpec extends AnyFlatSpec with Matchers {

  private val client = new ImdbClient(new tools.HttpFetch { def get(url: String): String = fail("no http"); def post(url: String, body: String, contentType: String): String = fail("no http") })

  private def fixture(name: String): JsValue = Json.parse(Files.readString(Paths.get(name)))

  "ImdbWire.Answer" should "decode a recorded title record" in {
    val title = ImdbWire.titleOf(fixture("test/resources/fixtures/imdb/identity_record_kuzma.json").as[ImdbWire.Answer])
    title.titleText.flatMap(_.text) should not be empty
    title.principalCredits.getOrElse(Nil) should not be empty
    ImdbClient.identityRecordIn(fixture("test/resources/fixtures/imdb/identity_record_kuzma.json")) should not be empty
  }

  it should "decode a title with its optional fields absent, null or mistyped" in {
    ImdbWire.titleOf(Json.parse("""{"data":{"title":{}}}""").as[ImdbWire.Answer]) shouldBe ImdbWire.titleOf(ImdbWire.Answer(None))
    val odd = Json.parse("""{"data":{"title":{"titleText":"x","releaseYear":{"year":"1999"},"runtime":null,"ratingsSummary":{"aggregateRating":"7"},
      "principalCredits":{},"countriesOfOrigin":[],"akas":{"edges":[1,{"node":{"text":"A"}}]}}}}""")
    client.parseDetails(odd.toString) shouldBe ImdbClient.Details(None, None, None, Nil, Nil, None, None, Nil, None)
    ImdbClient.titlesIn(odd) shouldBe Seq("A")
    client.parseRating("""{"data":{"title":{"ratingsSummary":{"aggregateRating":7.5,"voteCount":"9"}}}}""") shouldBe None
  }

  it should "tell an object data from a mistyped one" in {
    Json.parse("""{"data":"x"}""").as[ImdbWire.Answer] shouldBe ImdbWire.Answer(None)
    Json.parse("""{"data":{"title":[]}}""").as[ImdbWire.Answer] shouldBe ImdbWire.Answer(Some(ImdbWire.Data(None)))
  }

  "ImdbWire.Suggestions" should "decode a recorded answer, one without d and one with mistyped entries" in {
    fixture("test/resources/fixtures/imdb/suggestion_kuzma.json").as[ImdbWire.Suggestions].d.getOrElse(Nil) should not be empty
    Json.parse("""{"d":"x"}""").as[ImdbWire.Suggestions] shouldBe ImdbWire.Suggestions(None)
    Json.parse("""{"d":[7,{"id":5,"y":"1","rank":2}]}""").as[ImdbWire.Suggestions] shouldBe
      ImdbWire.Suggestions(Some(Seq(ImdbWire.Entry(None, None, None, None, None, None), ImdbWire.Entry(None, None, None, None, Some(2), None))))
  }

  "ImdbSearchWire.Data" should "decode recorded searches and mistyped ones" in {
    ImdbSearch.searchedTitlesIn(fixture("test/resources/fixtures/imdb/title_search_diuna_films_and_series.json").as[ImdbSearchWire.Envelope].data.get) should not be empty
    ImdbSearch.peopleIn(fixture("test/resources/fixtures/imdb/name_search_denis_villeneuve.json").as[ImdbSearchWire.Envelope].data.get) should not be empty
    ImdbSearch.directingCreditsIn(fixture("test/resources/fixtures/imdb/directing_credits_nm0898288.json").as[ImdbSearchWire.Envelope].data.get) should not be empty
    Json.parse("""{"mainSearch":[],"name":3}""").as[ImdbSearchWire.Data] shouldBe ImdbSearchWire.Data(None, Some(ImdbSearchWire.Person(None)))
    Json.parse("""{"data":[]}""").as[ImdbSearchWire.Envelope] shouldBe ImdbSearchWire.Envelope(None)
  }
}
