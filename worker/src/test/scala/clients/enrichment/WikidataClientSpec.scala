package clients.enrichment

import clients.tools.{FailingHttpFetch, FixtureFile}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.{WikidataClient, WikidataClient as WD, WikidataIds}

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

  // ── filmwebEntityId ────────────────────────────────────────────────────────

  "filmwebEntityId" should "extract the numeric id from a canonical film URL" in {
    WD.filmwebEntityId("https://www.filmweb.pl/film/Popi%C3%B3%C5%82+i+diament-1958-1118") shouldBe Some("1118")
  }

  it should "extract from a serial URL" in {
    WD.filmwebEntityId("https://www.filmweb.pl/serial/Pucio-2026-10016294") shouldBe Some("10016294")
  }

  it should "return None for a search-redirect URL" in {
    WD.filmwebEntityId("https://www.filmweb.pl/search?query=Fargo") shouldBe None
  }

  it should "return None for a URL with no trailing numeric segment" in {
    WD.filmwebEntityId("https://www.filmweb.pl/film/SomeTitle") shouldBe None
  }

  // ── itemsStating (SPARQL) ──────────────────────────────────────────────────

  "itemsStating" should "map a batch of Webedia ids to the items stating them, with their TMDB and IMDb ids (recorded)" in {
    // A real query.wikidata.org answer for four DE Webedia ids: "Maria's Lovers" (234), "Fantasy" (325279), "Mein neues altes
    // Ich" (1000032825, an item TMDB links no id on) and "Die Unbeugsamen" (144766, on no item).
    val client = wikidataStub(Map("query.wikidata.org/sparql" -> FixtureFile.resource("/fixtures/wikidata/sparql_webedia_items.json")))
    client.itemsStating(Seq("P1265", "P8531"), Seq("325279", "234", "1000032825", "144766")) shouldBe Map(
      "234"        -> Seq(WD.StatingItem("Q2706930", "P1265", Some(77985), Some("tt0087682"))),
      "325279"     -> Seq(WD.StatingItem("Q135441923", "P1265", Some(1318829), Some("tt36112899"))),
      "1000032825" -> Seq(WD.StatingItem("Q138644118", "P8531", None, None)))
  }

  it should "ask one SPARQL query naming every value and property, in a stable order" in {
    WD.catalogueQuery(Seq("P8531", "P1265"), Seq("325279", "234")) shouldBe
      "SELECT ?value ?property ?item ?tmdb ?imdb WHERE { VALUES ?value { \"234\" \"325279\" } VALUES ?property { wdt:P1265 wdt:P8531 } " +
        "?item ?property ?value . OPTIONAL { ?item wdt:P4947 ?tmdb } OPTIONAL { ?item wdt:P345 ?imdb } }"
  }

  // ── findImdbIdByFilmwebId ──────────────────────────────────────────────────

  "findImdbIdByFilmwebId" should "return the IMDb id when Wikidata has a P5032→P345 cross-reference" in {
    // Filmweb ID 1118 = "Popiół i diament" (1958) = Wikidata Q722281 = IMDb tt0052080
    val client = wikidataStub(Map(
      "haswbstatement"  -> FixtureFile.resource("/fixtures/wikidata/search_filmwebid_1118.json"),
      "wbgetentities"   -> FixtureFile.resource("/fixtures/wikidata/entities_Q722281.json"),
    ))
    client.findImdbIdByFilmwebId("1118") shouldBe Some("tt0052080")
  }

  it should "send the User-Agent it is configured with (WIKIDATA_USER_AGENT) on every request" in {
    val routed = new clients.tools.UrlFragmentHttpFetch(Seq(
      "haswbstatement" -> FixtureFile.resource("/fixtures/wikidata/search_filmwebid_1118.json"),
      "wbgetentities"  -> FixtureFile.resource("/fixtures/wikidata/entities_Q722281.json")))
    val sent = scala.collection.mutable.ListBuffer.empty[Map[String, String]]
    val recording = new tools.HttpFetch {
      def get(url: String): String = routed.get(url)
      def post(url: String, body: String, contentType: String): String = routed.post(url, body, contentType)
      override def get(url: String, headers: Map[String, String]): String = { sent += headers; routed.get(url, headers) }
    }
    val agent = settings.WikidataUserAgent("kinowo-test/1.0 (+https://example.test)")
    new WikidataClient(recording, agent).findImdbIdByFilmwebId("1118") shouldBe Some("tt0052080")
    sent.toSeq.distinct shouldBe Seq(Map("User-Agent" -> agent.value))
  }

  it should "return None when no Wikidata item matches the Filmweb id" in {
    val client = wikidataStub(Map(
      "haswbstatement" -> FixtureFile.resource("/fixtures/wikidata/search_filmwebid_notfound.json"),
    ))
    client.findImdbIdByFilmwebId("99999999") shouldBe None
  }

  it should "return None when the matched Wikidata item has no P345 claim" in {
    val noP345 =
      """{"entities":{"Q99":{"claims":{"P5032":[{"mainsnak":{"datavalue":{"value":"99"}}}]}}}}"""
    val client = wikidataStub(Map(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q99"}]}}""",
      "wbgetentities"  -> noP345,
    ))
    client.findImdbIdByFilmwebId("99") shouldBe None
  }

  it should "THROW, not answer None, when the HTTP call fails" in {
    // It answered None, so the resolver ladders read a Wikidata outage as "no such film".
    val client = new WikidataClient(new FailingHttpFetch((_, _) => new java.io.IOException("network error")))
    a[java.io.IOException] should be thrownBy client.findImdbIdByFilmwebId("1118")
  }

  it should "THROW on Wikimedia's 200 maxlag error document (recorded) rather than read it as no hits" in {
    val client = wikidataStub(Map("srsearch=" -> FixtureFile.resource("/fixtures/wikidata/search_maxlag_error.json")))
    (the[tools.UnexpectedBodyException] thrownBy client.findImdbIdByFilmwebId("1118")).getMessage should include("no query.search")
  }

  // ── findIdsByFilmwebId (full external-id harvest) ───────────────────────────

  "findIdsByFilmwebId" should "harvest every film-database id from one claims call" in {
    // Filmweb ID 33986 = "The Matrix" (1999) = Wikidata Q83495, carrying all five
    // external-id claims (P345 IMDb, P4947 TMDB, P1258 RT, P1712 MC, P6127 LBXD).
    val client = wikidataStub(Map(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q83495"}]}}""",
      "wbgetentities"  -> FixtureFile.resource("/fixtures/wikidata/entities_Q83495_allids.json"),
    ))
    client.findIdsByFilmwebId("33986") shouldBe Some(WikidataIds(
      imdbId           = Some("tt0133093"),
      tmdbId           = Some(603),
      rottenTomatoesId = Some("m/the_matrix"),
      metacriticId     = Some("movie/the-matrix"),
      letterboxdId     = Some("the-matrix")
    ))
  }

  it should "omit ids the item doesn't record (partial harvest)" in {
    // A repertoire item that has only IMDb + RT, no TMDB/MC/Letterboxd.
    val partial =
      """{"entities":{"Q1":{"claims":{
        |"P345": [{"mainsnak":{"datavalue":{"value":"tt0052080"}}}],
        |"P1258":[{"mainsnak":{"datavalue":{"value":"m/ashes_and_diamonds"}}}]
        |}}}}""".stripMargin
    val client = wikidataStub(Map(
      "haswbstatement" -> """{"query":{"search":[{"title":"Q1"}]}}""",
      "wbgetentities"  -> partial,
    ))
    client.findIdsByFilmwebId("1118") shouldBe Some(WikidataIds(
      imdbId = Some("tt0052080"), tmdbId = None,
      rottenTomatoesId = Some("m/ashes_and_diamonds"), metacriticId = None, letterboxdId = None
    ))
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
    client.findImdbIdByFilmwebId("1118") shouldBe Some("tt0052080")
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
    client.findImdbIdByTitle("Cactus Pears", Some(2026)) shouldBe Some("tt31000001")
  }

  it should "refuse a year-contradicting hit (a different same-named film)" in {
    val client = wikidataStub(Map(
      "list=search"    -> titleSearchHit,
      "wbgetentities"  -> entitiesBody("Alpha", "tt999", 2015)))
    client.findImdbIdByTitle("Alpha", Some(2026)) shouldBe None
  }

  it should "return None when the title search finds nothing" in {
    wikidataStub(Map("list=search" -> """{"query":{"search":[]}}"""))
      .findImdbIdByTitle("Nothing Here", Some(2026)) shouldBe None
  }

  // ── the pure reads of a response ───────────────────────────────────────────

  "searchHitIds" should "keep the item ids of a list=search body, and be none for a body without the result" in {
    WD.searchHitIds(play.api.libs.json.Json.parse("""{"query":{"search":[{"title":"Q1"},{"title":"Talk:X"}]}}""")) shouldBe Some(Seq("Q1"))
    WD.searchHitIds(play.api.libs.json.Json.parse("""{"error":{}}""")) shouldBe None
  }

  "asksNothing" should "hold for a batch with no property or no value" in {
    WD.asksNothing(Seq.empty, Seq("1")) shouldBe true
    WD.asksNothing(Seq("P1"), Seq.empty) shouldBe true
    WD.asksNothing(Seq("P1"), Seq("1")) shouldBe false
  }

  "filmRecord" should "build the record from the item, the director items read and the countries, with no title none" in {
    val item = play.api.libs.json.Json.parse(
      """{"labels":{"en":{"value":"Ashes"}},"claims":{"P57":[{"mainsnak":{"datavalue":{"value":{"id":"Q9"}}}}]}}""")
    val named = Map("Q9" -> play.api.libs.json.Json.parse("""{"labels":{"en":{"value":"Wajda"}}}"""))
    val (film, crossIds) = WD.filmRecord("Q1", item, "en", named, Seq("PL")).get
    film.directors shouldBe Some(Seq("Wajda"))
    film.countries shouldBe Some(Seq("PL"))
    crossIds("wikidata") shouldBe "Q1"
    WD.filmRecord("Q1", play.api.libs.json.Json.parse("{}"), "en", Map.empty, Seq.empty) shouldBe None
  }
}
