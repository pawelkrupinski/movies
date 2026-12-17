package clients.enrichment

import clients.tools.{FailingHttpFetch, FixtureFile}
import models.{FilmwebId, ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.{WikidataClient, WikidataClient as WD, WikidataWire}
import tools.ThePoint.thePoint

/**
 * Fixture-driven tests for WikidataClient.
 *
 * Fixtures captured from the Wikidata Action API:
 *   search:   GET /w/api.php?action=query&list=search&srsearch=haswbstatement:P5032=1118&…
 *   entities: GET /w/api.php?action=wbgetentities&ids=Q722281&props=claims&…
 * Film: "Popiół i diament" (1958) — Filmweb ID 1118, IMDb tt0052080, Wikidata Q722281.
 */
class WikidataClientSpec extends AnyFlatSpec with Matchers {


  // `UrlFragmentHttpFetch`, not a local stub: it parses the URL the way `RealHttpFetch`
  // does before routing, which is what a hand-rolled `String.contains` stub never did —
  // and why this spec was green for a client whose every call threw in production.
  private def wikidataStub(responses: Map[String, String]): WikidataClient =
    new WikidataClient(new clients.tools.UrlFragmentHttpFetch(responses.toSeq))

  // ── itemsStating (SPARQL) ──────────────────────────────────────────────────

  "itemsStating" should "map a batch of Webedia ids to the items stating them, with their TMDB and IMDb ids (recorded)" in {
    // A real query.wikidata.org answer for four DE Webedia ids: "Maria's Lovers" (234), "Fantasy" (325279), "Mein neues altes
    // Ich" (1000032825, an item TMDB links no id on) and "Die Unbeugsamen" (144766, on no item).
    val client = wikidataStub(Map("query.wikidata.org/sparql" -> FixtureFile.resource("/fixtures/wikidata/sparql_webedia_items.json")))
    thePoint {
      client.itemsStating(Seq("P1265", "P8531"), Seq("325279", "234", "1000032825", "144766")) shouldBe Map(
        "234"        -> Seq(WD.StatingItem("Q2706930", "P1265", Some(TmdbId(77985)), Some(ImdbId("tt0087682")))),
        "325279"     -> Seq(WD.StatingItem("Q135441923", "P1265", Some(TmdbId(1318829)), Some(ImdbId("tt36112899")))),
        "1000032825" -> Seq(WD.StatingItem("Q138644118", "P8531", None, None)))
    }
  }

  it should "ask one SPARQL query naming every value and property, in a stable order" in {
    thePoint {
      WD.catalogueQuery(Seq("P8531", "P1265"), Seq("325279", "234")) shouldBe
        "SELECT ?value ?property ?item ?tmdb ?imdb WHERE { VALUES ?value { \"234\" \"325279\" } VALUES ?property { wdt:P1265 wdt:P8531 } " +
          "?item ?property ?value . OPTIONAL { ?item wdt:P4947 ?tmdb } OPTIONAL { ?item wdt:P345 ?imdb } }"
    }
  }

  // ── findImdbIdByFilmwebId ──────────────────────────────────────────────────

  "findImdbIdByFilmwebId" should "return the IMDb id when Wikidata has a P5032→P345 cross-reference" in {
    // Filmweb ID 1118 = "Popiół i diament" (1958) = Wikidata Q722281 = IMDb tt0052080
    val client = wikidataStub(Map(
      "haswbstatement"  -> FixtureFile.resource("/fixtures/wikidata/search_filmwebid_1118.json"),
      "wbgetentities"   -> FixtureFile.resource("/fixtures/wikidata/entities_Q722281.json"),
    ))
    thePoint {
      client.findImdbIdByFilmwebId(FilmwebId(1118)) shouldBe Some("tt0052080")
    }
  }

  it should "send the User-Agent it is configured with (WIKIDATA_USER_AGENT) on every request" in {
    val routed = new clients.tools.UrlFragmentHttpFetch(Seq(
      "haswbstatement" -> FixtureFile.resource("/fixtures/wikidata/search_filmwebid_1118.json"),
      "wbgetentities"  -> FixtureFile.resource("/fixtures/wikidata/entities_Q722281.json")))
    val sent = scala.collection.mutable.ListBuffer.empty[Map[String, String]]
    val recording = new clients.tools.HeadersByUrlHttpFetch((url, headers) => { sent += headers; routed.get(url) })
    val agent = settings.WikidataUserAgent("kinowo-test/1.0 (+https://example.test)")
    thePoint {
      new WikidataClient(recording, agent).findImdbIdByFilmwebId(FilmwebId(1118)) shouldBe Some("tt0052080")
      sent.toSeq.distinct shouldBe Seq(Map("User-Agent" -> agent.value))
    }
  }

  it should "return None when no Wikidata item matches the Filmweb id" in {
    val client = wikidataStub(Map(
      "haswbstatement" -> FixtureFile.resource("/fixtures/wikidata/search_filmwebid_notfound.json"),
    ))
    thePoint {
      client.findImdbIdByFilmwebId(FilmwebId(99999999)) shouldBe None
    }
  }

  it should "return None when the matched Wikidata item has no P345 claim" in {
    val noP345 =
      """{"entities":{"Q99":{"claims":{"P5032":[{"mainsnak":{"datavalue":{"value":"99"}}}]}}}}"""
    val client = wikidataStub(Map(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q99"}]}}""",
      "wbgetentities"  -> noP345,
    ))
    thePoint {
      client.findImdbIdByFilmwebId(FilmwebId(99)) shouldBe None
    }
  }

  it should "THROW, not answer None, when the HTTP call fails" in {
    // It answered None, so the resolver ladders read a Wikidata outage as "no such film".
    val client = new WikidataClient(new FailingHttpFetch((_, _) => new java.io.IOException("network error")))
    thePoint {
      a[java.io.IOException] should be thrownBy client.findImdbIdByFilmwebId(FilmwebId(1118))
    }
  }

  it should "THROW on Wikimedia's 200 maxlag error document (recorded) rather than read it as no hits" in {
    val client = wikidataStub(Map("srsearch=" -> FixtureFile.resource("/fixtures/wikidata/search_maxlag_error.json")))
    thePoint {
      (the[tools.UnexpectedBodyException] thrownBy client.findImdbIdByFilmwebId(FilmwebId(1118))).getMessage should include("no query.search")
    }
  }

  it should "take the IMDb id of an item stating every film database's" in {
    // Filmweb ID 33986 = "The Matrix" (1999) = Wikidata Q83495, which states TMDB, RT, Metacritic and Letterboxd ids too.
    val client = wikidataStub(Map(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q83495"}]}}""",
      "wbgetentities"  -> FixtureFile.resource("/fixtures/wikidata/entities_Q83495_allids.json"),
    ))
    thePoint {
      client.findImdbIdByFilmwebId(FilmwebId(33986)) shouldBe Some(ImdbId("tt0133093"))
    }
  }

  // The search asks for up to three Q-IDs and the harvest fetches them in ONE call, so
  // the ids list is usually plural — and a plural list is where the separator appears.
  // Every other test here happens to search up a single Q-ID, which is exactly why a
  // client that could not send a multi-id URL at all looked healthy: `mkString` emits no
  // separator for one element. Here the winning claim sits on the SECOND item, so the
  // call cannot be satisfied by asking for the first alone.
  it should "harvest across every Q-ID the search returned, not just the first" in {
    val client = wikidataStub(Map(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q1"},{"title":"Q2"}]}}""",
      "wbgetentities"  ->
        """{"entities":{
          |"Q1":{"claims":{}},
          |"Q2":{"claims":{"P345":[{"mainsnak":{"datavalue":{"value":"tt0052080"}}}]}}
          |}}""".stripMargin,
    ))
    thePoint {
      client.findImdbIdByFilmwebId(FilmwebId(1118)) shouldBe Some("tt0052080")
    }
  }

  // ── direct-title lookup (the TMDB-less / no-Filmweb-page rung) ────────────────

  private val titleSearchHit =
    """{"query":{"search":[{"ns":0,"title":"Q100"}]}}"""
  private def entitiesBody(label: String, imdbId: String, year: Int) =
    s"""{"entities":{"Q100":{"labels":{"en":{"value":"$label"}},"claims":{
       |"P345":[{"mainsnak":{"datavalue":{"value":"$imdbId"}}}],
       |"P577":[{"mainsnak":{"datavalue":{"value":{"time":"+$year-01-01T00:00:00Z"}}}}]}}}}""".stripMargin

  "findImdbIdByTitle" should "bind the imdbId when the label + year corroborate" in {
    val client = wikidataStub(Map(
      "list=search"    -> titleSearchHit,
      "wbgetentities"  -> entitiesBody("Cactus Pears", "tt31000001", 2026)))
    thePoint {
      client.findImdbIdByTitle("Cactus Pears", Some(2026)) shouldBe Some("tt31000001")
    }
  }

  it should "refuse a year-contradicting hit (a different same-named film)" in {
    val client = wikidataStub(Map(
      "list=search"    -> titleSearchHit,
      "wbgetentities"  -> entitiesBody("Alpha", "tt999", 2015)))
    thePoint {
      client.findImdbIdByTitle("Alpha", Some(2026)) shouldBe None
    }
  }

  it should "return None when the title search finds nothing" in {
    thePoint {
      wikidataStub(Map("list=search" -> """{"query":{"search":[]}}"""))
        .findImdbIdByTitle("Nothing Here", Some(2026)) shouldBe None
    }
  }

  // ── the pure reads of a response ───────────────────────────────────────────

  "searchHitIds" should "keep the item ids of a list=search body, and be none for a body without the result" in {
    thePoint {
      WD.searchHitIds(play.api.libs.json.Json.parse("""{"query":{"search":[{"title":"Q1"},{"title":"Talk:X"}]}}""")) shouldBe Some(Seq("Q1"))
      WD.searchHitIds(play.api.libs.json.Json.parse("""{"error":{}}""")) shouldBe None
    }
  }

  "asksNothing" should "hold for a batch with no property or no value" in {
    thePoint {
      WD.asksNothing(Seq.empty, Seq("1")) shouldBe true
      WD.asksNothing(Seq("P1"), Seq.empty) shouldBe true
      WD.asksNothing(Seq("P1"), Seq("1")) shouldBe false
    }
  }

  "filmRecord" should "build the record from the item, the director items read and the countries, with no title none" in {
    val item = play.api.libs.json.Json.parse(
      """{"labels":{"en":{"value":"Ashes"}},"claims":{"P57":[{"mainsnak":{"datavalue":{"value":{"id":"Q9"}}}}]}}""").as[WikidataWire.Entity]
    val named = Map("Q9" -> play.api.libs.json.Json.parse("""{"labels":{"en":{"value":"Wajda"}}}""").as[WikidataWire.Entity])
    val (film, crossIds) = WD.filmRecord("Q1", item, "en", named, Seq("PL")).get
    thePoint {
      film.directors shouldBe Some(Seq("Wajda"))
      film.countries shouldBe Some(Seq("PL"))
      crossIds("wikidata") shouldBe "Q1"
      WD.filmRecord("Q1", play.api.libs.json.Json.parse("{}").as[WikidataWire.Entity], "en", Map.empty, Seq.empty) shouldBe None
    }
  }
}
