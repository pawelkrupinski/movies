package clients.enrichment

import tools.{RendezvousHttpFetch, RequestJournal, SpecTimeouts, UpstreamNotFound}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.enrichment.RottenTomatoesClient
import clients.tools.{FixtureFile, ScriptedByUrlHttpFetch}
import tools.ThePoint.thePoint

class RottenTomatoesClientSpec extends AnyFlatSpec with Matchers {

  "slugify" should "use underscores instead of hyphens" in {
    thePoint {
      RottenTomatoesClient.slugify("The Dark Knight") shouldBe "the_dark_knight"
    }
  }

  it should "drop apostrophes" in {
    thePoint {
      RottenTomatoesClient.slugify("Schindler's List") shouldBe "schindlers_list"
    }
  }

  it should "strip accents and Polish ł" in {
    thePoint {
      RottenTomatoesClient.slugify("Wartość sentymentalna") shouldBe "wartosc_sentymentalna"
    }
  }

  it should "collapse runs of separators and trim edges" in {
    thePoint {
      RottenTomatoesClient.slugify("  Top   Gun!! ") shouldBe "top_gun"
    }
  }

  private def stub(notFound: Set[String]) = new ScriptedByUrlHttpFetch(url =>
      if (notFound.exists(url.contains)) UpstreamNotFound(url)
      else "OK")

  "canonicalUrl" should "return Some when 200" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.canonicalUrl("The Dark Knight") shouldBe
        Some("https://www.rottentomatoes.com/m/the_dark_knight")
    }
  }

  it should "return None when 404" in {
    val c = new RottenTomatoesClient(stub(Set("/m/")))
    thePoint {
      c.canonicalUrl("Foo Bar") shouldBe None
    }
  }

  "urlFor" should "return None when canonical 404s (search URLs are never persisted)" in {
    val c = new RottenTomatoesClient(stub(Set("/m/")))
    thePoint {
      c.urlFor("Foo Bar") shouldBe None
    }
  }

  // Regression: RT often drops the leading "the_" (e.g. /m/sting not
  // /m/the_sting). Try the de-articled slug as a second probe.
  it should "try the slug with 'the_' stripped when the primary 404s" in {
    val c = new RottenTomatoesClient(stub(Set("/m/the_sting")))
    thePoint {
      c.urlFor("The Sting") shouldBe Some("https://www.rottentomatoes.com/m/sting")
    }
  }

  it should "try the slug with 'a_' stripped when the primary 404s" in {
    val c = new RottenTomatoesClient(stub(Set("/m/a_beautiful_mind")))
    thePoint {
      c.urlFor("A Beautiful Mind") shouldBe
        Some("https://www.rottentomatoes.com/m/beautiful_mind")
    }
  }

  it should "leave non-article-leading titles untouched (primary still wins)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.urlFor("Viridiana") shouldBe Some("https://www.rottentomatoes.com/m/viridiana")
    }
  }

  // Regression: "Ostatnia sesja w Paryżu" (A Private Life, 2025). RT has both
  // /m/a_private_life (a stub page, 200 but no aggregateRating) and
  // /m/a_private_life_2025 (the real film page with the Tomatometer). Without
  // year-suffix preference, our `canonicalUrl` returned the stub and the score
  // never resolved. With year provided, we try `slug_year` FIRST.
  it should "prefer the year-suffixed slug when year is provided (RT's disambiguation convention)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))  // both 200
    thePoint {
      c.urlFor("A Private Life", None, Some(2025)) shouldBe
        Some("https://www.rottentomatoes.com/m/a_private_life_2025")
    }
  }

  it should "fall back to the unsuffixed slug when the year-suffixed one 404s" in {
    // Year provided, but /m/title_year doesn't exist → plain /m/title still wins.
    val c = new RottenTomatoesClient(stub(Set("_2025")))
    thePoint {
      c.urlFor("A Private Life", None, Some(2025)) shouldBe
        Some("https://www.rottentomatoes.com/m/a_private_life")
    }
  }

  it should "not append a year suffix when no year is given (existing callers unchanged)" in {
    val c = new RottenTomatoesClient(stub(Set("/m/inception_2010")))
    // Without year, only plain /m/inception is probed — the _year variant
    // isn't tried.
    thePoint {
      c.urlFor("Inception") shouldBe Some("https://www.rottentomatoes.com/m/inception")
    }
  }

  // A minimal RT movie page carrying the `"releaseYear"` origin field the year
  // guard trusts (RT dropped JSON-LD datePublished).
  private def rtMoviePage(year: Int): String =
    s"""<html><body><script>{"mediaType":"movie","releaseYear":"$year"}</script></body></html>"""

  "parseReleaseYear" should "read the origin year from RT's releaseYear field" in {
    thePoint {
      RottenTomatoesClient.parseReleaseYear(rtMoviePage(2025)) shouldBe Some(2025)
    }
  }

  // Regression: RT's `releaseDate` is the theatrical/RE-release date, not the
  // origin — "The Conversation" (1974) carries releaseDate "Oct 1, 2011". The
  // guard reads `releaseYear` (1974) and IGNORES releaseDate, else it would
  // reject the real film.
  it should "read releaseYear and ignore a much-later releaseDate (re-release trap)" in {
    val html = """<html><body><script>{"releaseDate":"Oct 1, 2011","releaseYear":"1974"}</script></body></html>"""
    thePoint {
      RottenTomatoesClient.parseReleaseYear(html) shouldBe Some(1974)
    }
  }

  // Wajda's "Brzezina" (1970) has NO releaseYear on RT, only a restoration
  // releaseDate "Aug 25, 2018". The guard must abstain (None), never guess 2018
  // off the releaseDate — otherwise the 48-year gap would drop the real film.
  it should "abstain (None) when the page has only a re-release releaseDate and no releaseYear" in {
    val html = """<html><body><script>{"mediaType":"movie","releaseDate":"Aug 25, 2018"}</script></body></html>"""
    thePoint {
      RottenTomatoesClient.parseReleaseYear(html) shouldBe None
    }
  }

  // Regression (RT twin of the MC "north"/"michael" collisions): a bare slug can
  // 200 onto an unrelated same-named film from another decade. When the film's
  // year is known and conflicts, that probe is rejected. Here the year-suffixed
  // and de-articled probes 404; the plain /m/north 200s but is a 1994 film.
  "canonicalUrl with a year" should "reject a probed slug whose page year conflicts" in {
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url =>
        if (url.endsWith("/m/north")) rtMoviePage(1994)
        else UpstreamNotFound(url)))
    thePoint {
      c.canonicalUrl("North", Some(2026)) shouldBe None
    }
  }

  it should "accept a probed slug whose page year matches within tolerance" in {
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url =>
        if (url.endsWith("/m/the_north")) rtMoviePage(2025)
        else UpstreamNotFound(url)))
    // slug_year (the_north_2026) 404s, plain the_north 200s with a 2025 page —
    // one year off, inside tolerance → accepted.
    thePoint {
      c.canonicalUrl("The North", Some(2026)) shouldBe
        Some("https://www.rottentomatoes.com/m/the_north")
    }
  }

  // Regression: same empty-slug class of bug as MC — slugify of a CJK-only
  // title returns "". `/m/` (RT's movie landing page) returns 200, so without
  // a guard `canonicalUrl` would silently store a bogus URL.
  "candidateSlugs" should "return empty when slugify produces an empty string (CJK / Cyrillic)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.candidateSlugs("")               shouldBe empty
      c.candidateSlugs("大紅燈籠高高掛") shouldBe empty
    }
  }

  "canonicalUrl" should "return None when the slug is empty (bogus /m/ probe protection)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.canonicalUrl("大紅燈籠高高掛") shouldBe None
    }
  }

  // ── Search-page scrape (last-resort fallback, mirrors MC) ─────────────────
  //
  // Fixture: test/resources/fixtures/rottentomatoes/search_top_gun.html — first
  // 6 <search-page-media-row> cards from a real /search?search=top%20gun
  // response. Each card carries the title/slug/year as attributes on the
  // custom element, with the link in a child <a data-qa="info-name" href="…/m/…">.


  private val SearchTopGunFixture        = "/fixtures/rottentomatoes/search_top_gun.html"
  private val MovieTheDarkKnightFixture = "/fixtures/rottentomatoes/movie_the_dark_knight.html"
  // Real `media-scorecard-json` block trimmed off RT's current The Dark Knight
  // page (https://www.rottentomatoes.com/m/the_dark_knight). Carries the new
  // `criticsScore.score` ("94") and — like most current RT pages — has NO
  // JSON-LD `aggregateRating`, so it exercises the scorecard path in isolation.
  private val MovieScorecardFixture     = "/fixtures/rottentomatoes/movie_scorecard_criticsscore.html"

  "parseSearchResults" should "extract (slug, title, year) for every search-page-media-row in RT's HTML" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = c.parseSearchResults(FixtureFile.resource(SearchTopGunFixture))
    thePoint {
      hits.map(_.slug)  shouldBe Seq(
        "top_gun_maverick", "top_gun", "10008578-top_gun",
        "tomcat_top_gun_2_resurrecting_the_f_14",
        "tomcat_top_gun_2_resurrecting_the_f_14_2022",
        "top_gun_over_moscow"
      )
      hits.map(_.title) shouldBe Seq(
        "Top Gun: Maverick", "Top Gun", "Top Gun",
        "Tomcat: Top Gun 2 Resurrecting the F-14",
        "Tomcat: Top Gun 2 Resurrecting the F-14",
        "Top Gun over Moscow"
      )
      hits.map(_.year)  shouldBe Seq(Some(2022), Some(1986), Some(1955), Some(2022), Some(2022), Some(1996))
    }
  }

  "pickBestSearchHit" should "prefer an exact-title match and use year as the tie-breaker" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = c.parseSearchResults(FixtureFile.resource(SearchTopGunFixture))
    // Two exact "Top Gun" matches in the fixture (1986 and 1955). With
    // year=1986 the 1986 cut must win; with year=1955 the 1955 print wins.
    thePoint {
      c.pickBestSearchHit(hits, "Top Gun", Some(1986)).map(_.slug) shouldBe Some("top_gun")
      c.pickBestSearchHit(hits, "Top Gun", Some(1955)).map(_.slug) shouldBe Some("10008578-top_gun")
      // No year hint → still picks an exact match (the first one MC scoring sees,
      // i.e. the more famous/popular one in the SERP order — that's what we get).
      c.pickBestSearchHit(hits, "Top Gun", None).map(_.slug) should (be(Some("top_gun")) or be(Some("10008578-top_gun")))
    }
  }

  it should "reject partial-only matches (no wild guessing — better None than wrong)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = c.parseSearchResults(FixtureFile.resource(SearchTopGunFixture))
    // Nothing exact-matches "Tomcat" alone; the picker must NOT return any of
    // the "Tomcat: Top Gun 2 …" rows (different film). Return None instead.
    thePoint {
      c.pickBestSearchHit(hits, "Inconnu de la Grande Arche", Some(2025)) shouldBe None
    }
  }

  it should "accept a modifier-suffix match (re-release / restored variants)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(
      RottenTomatoesClient.SearchHit("top_gun_re_release", "Top Gun - Re-Release", Some(2024), None),
      RottenTomatoesClient.SearchHit("unrelated_film",      "Topsy Turvy",          Some(1999), None)
    )
    thePoint {
      c.pickBestSearchHit(hits, "Top Gun", Some(2024)).map(_.slug) shouldBe Some("top_gun_re_release")
    }
  }

  // The prod leak: `lalka|2026` (Maciej Kawalski's new film) stored
  // rottentomatoes.com/m/lalka_1969 — Wojciech Has's 1968 picture. The slug
  // ladder rejected nothing because it never reached that slug; the SEARCH
  // fallback did, on an exact title match, and this picker had no year guard at
  // all. A hit that declines to say WHEN is not evidence that it is the right
  // film — and /m/lalka_1969 publishes no releaseYear on the page either, so
  // nothing downstream caught it either.
  it should "REJECT an exact-title hit that names no year when the film's year is known" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(RottenTomatoesClient.SearchHit("lalka_1969", "Lalka", None, None))
    thePoint {
      c.pickBestSearchHit(hits, "Lalka", Some(2026)) shouldBe None
    }
  }

  it should "REJECT an exact-title hit a different film's distance away" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(RottenTomatoesClient.SearchHit("lalka_1969", "Lalka", Some(1969), None))
    thePoint {
      c.pickBestSearchHit(hits, "Lalka", Some(2026)) shouldBe None
    }
  }

  it should "still take a yearless hit when the film's own year is unknown" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(RottenTomatoesClient.SearchHit("lalka_1969", "Lalka", None, None))
    thePoint {
      c.pickBestSearchHit(hits, "Lalka", None).map(_.slug) shouldBe Some("lalka_1969")
    }
  }

  it should "return None for an empty hit list" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.pickBestSearchHit(Seq.empty, "anything", None) shouldBe None
    }
  }

  // Regression: a query with a plain hyphen must still exact-match an RT title
  // carrying an en-dash (and vice versa) — both fold to ASCII '-' before compare.
  it should "fold dash variants so a hyphen query matches an en-dash title" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(
      RottenTomatoesClient.SearchHit("chainsaw_man_the_movie_reze_arc", "Chainsaw Man – The Movie: Reze Arc", Some(2025), None)
    )
    thePoint {
      c.pickBestSearchHit(hits, "Chainsaw Man - The Movie: Reze Arc", Some(2025)).map(_.slug) shouldBe
        Some("chainsaw_man_the_movie_reze_arc")
    }
  }

  // urlFor's chain falls through to the search-page scrape when every slug
  // probe 404s — same pattern MC uses.
  "urlFor" should "fall through to the search-page scrape when slug probes 404" in {
    val fixture = FixtureFile.resource(SearchTopGunFixture)
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url =>
        if (url.contains("/m/")) UpstreamNotFound(url)
        else if (url.contains("/search")) fixture
        else throw new RuntimeException(s"unexpected URL: $url")))
    // Primary slug "top_gun" 404s; the search scrape sees "Top Gun" as an
    // exact title match and (with year=1986) picks the 1986 cut.
    thePoint {
      c.urlFor("Top Gun", None, Some(1986)) shouldBe Some("https://www.rottentomatoes.com/m/top_gun")
    }
  }

  it should "use the fallback title when the primary 404s (CJK / wrong-language original)" in {
    // Primary "Foreign Title" 404s and has no leading article; fallback's slug
    // resolves on the first probe.
    val c = new RottenTomatoesClient(stub(Set("/m/foreign_title")))
    thePoint {
      c.urlFor("Foreign Title", Some("Raise the Red Lantern")) shouldBe
        Some("https://www.rottentomatoes.com/m/raise_the_red_lantern")
    }
  }

  it should "return None when neither primary nor fallback resolve and the search yields nothing" in {
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url =>
        if (url.contains("/m/")) UpstreamNotFound(url)
        else "<html><body></body></html>"))
    thePoint {
      c.urlFor("foo", Some("bar")) shouldBe None
    }
  }

  // ── Tomatometer score scrape ───────────────────────────────────────────────
  //
  // Fixture: test/resources/fixtures/rottentomatoes/movie_the_dark_knight.html —
  // a real RT movie page trimmed to the JSON-LD <script type="application/ld+json">
  // block carrying the schema.org `aggregateRating.ratingValue` we parse.

  // Regression: RT removed `aggregateRating.ratingValue` from the JSON-LD on
  // most movie pages (~120 films left with a null Tomatometer). The percentage
  // now lives in the `media-scorecard-json` data island's `criticsScore.score`.
  // Before the scorecard parser this returned None (no JSON-LD); now it's 94.
  "parseScore" should "extract the Tomatometer percentage from the media-scorecard-json criticsScore (no JSON-LD)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.parseScore(FixtureFile.resource(MovieScorecardFixture)) shouldBe Some(94)
    }
  }

  it should "extract the Tomatometer percentage from the JSON-LD aggregateRating block (fallback for pages that still carry it)" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.parseScore(FixtureFile.resource(MovieTheDarkKnightFixture)) shouldBe Some(94)
    }
  }

  // The zeroed-scorecard shape RT serves for films with no rated critics:
  // `criticsScore` is present but has no `score` field. Must not persist 0.
  it should "return None when the scorecard criticsScore has no score and there is no JSON-LD" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val noScore =
      """<script id="media-scorecard-json" type="application/json">{"criticsScore":{"likedCount":0,"ratingCount":0,"title":"Tomatometer"}}</script>"""
    thePoint {
      c.parseScore(noScore) shouldBe None
    }
  }

  it should "return None when the page has no aggregateRating ld+json" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.parseScore("<html><body>no rating here</body></html>") shouldBe None
    }
  }

  it should "return None when ratingValue is non-numeric or out of [0, 100]" in {
    val c = new RottenTomatoesClient(stub(Set.empty))
    val bogus =
      """<script type="application/ld+json">{"@type":"Movie","aggregateRating":{"@type":"AggregateRating","ratingValue":"N/A"}}</script>"""
    c.parseScore(bogus) shouldBe None
    val outOfRange =
      """<script type="application/ld+json">{"@type":"Movie","aggregateRating":{"@type":"AggregateRating","ratingValue":"150"}}</script>"""
    thePoint {
      c.parseScore(outOfRange) shouldBe None
    }
  }

  "scoreFor" should "fetch the URL and return the parsed Tomatometer percentage" in {
    val fixture = FixtureFile.resource(MovieTheDarkKnightFixture)
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url =>
        if (url == "https://www.rottentomatoes.com/m/the_dark_knight") fixture
        else throw new RuntimeException(s"unexpected URL: $url")))
    thePoint {
      c.scoreFor("https://www.rottentomatoes.com/m/the_dark_knight") shouldBe Some(94)
    }
  }

  it should "return None when the page is gone, and THROW when the read failed" in {
    thePoint {
      new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url => UpstreamNotFound(url))).scoreFor("https://www.rottentomatoes.com/m/whatever") shouldBe None
      // Was Try(http.get(url)).toOption: a 503 read as "no Tomatometer".
      a[tools.HttpStatusException] should be thrownBy new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(503, "GET", url, None))).scoreFor("https://www.rottentomatoes.com/m/whatever")
    }
  }

  it should "throw, not answer None, when the read fails — a blocked RT is no verdict on the score" in {
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url => throw new tools.HttpStatusException(503, "GET", url, None)))
    thePoint {
      a [tools.HttpStatusException] should be thrownBy c.scoreFor("https://www.rottentomatoes.com/m/whatever")
      a [tools.HttpStatusException] should be thrownBy c.pageFor("https://www.rottentomatoes.com/m/whatever")
    }
  }

  it should "refuse to fetch a non-canonical URL (search URLs must never round-trip through scoreFor)" in {
    // scoreFor is meant for /m/<slug> pages only. If a caller hands it a
    // /search?... URL we should bail with None rather than try to parse it.
    val c = new RottenTomatoesClient(stub(Set.empty))
    thePoint {
      c.scoreFor("https://www.rottentomatoes.com/search?search=foo") shouldBe None
    }
  }

  // ── Request economy ────────────────────────────────────────────────────────
  //
  // RottenTomatoesRatings has three candidate titles to try, and their slug
  // lists overlap — "The Sting" de-articles to the same "sting" its cleanTitle
  // slugs to directly. One attempt across all three probes each URL once.

  /** Every URL asked for is logged (`gets`): the client's slug-variant probes run
   *  CONCURRENTLY (`ConcurrentCandidateProbe`), which `RequestJournal`'s queue survives. */
  private def recording(respond: String => String) = new RequestJournal(new ScriptedByUrlHttpFetch(respond))

  private def notFound: String => String = url => UpstreamNotFound(url)

  "a resolution attempt" should "probe a slug shared by two candidate titles only once" in {
    val fetch = recording(notFound)
    new RottenTomatoesClient(fetch).urlFor("The Sting", Some("Sting"), Some(1973))

    val probes = fetch.gets.filter(_.contains("/m/")).toList
    thePoint {
      probes.distinct shouldBe probes
      probes should contain ("https://www.rottentomatoes.com/m/sting")
    }
  }

  "urlForAny" should "walk each title's ladder in turn, fetching no URL twice" in {
    val fetch = recording(notFound)
    new RottenTomatoesClient(fetch).urlForAny(Seq("The Sting", "Sting", "The Sting"), Some("Sting"), Some(1973))

    thePoint {
      fetch.gets.distinct shouldBe fetch.gets
    }
  }

  it should "return the first title that resolves and stop there" in {
    val fetch = recording(url =>
      if (url.endsWith("/m/inception")) rtMoviePage(2010)
      else UpstreamNotFound(url))
    val c = new RottenTomatoesClient(fetch)

    thePoint {
      c.urlForAny(Seq("Poczatek", "Inception", "Never Reached")) shouldBe
        Some("https://www.rottentomatoes.com/m/inception")
      fetch.gets.exists(_.contains("never_reached")) shouldBe false
    }
  }

  it should "not take a lone Restored hit dated as the ORIGINAL film" in {
    // The other door to the same leak: RT lists only "Lalka - Restored" (1968) and no
    // bare exact title, so the modifier arm was reached with no year check at all and
    // handed back /m/lalka_1969 for a 2026 query — 58 years off.
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(RottenTomatoesClient.SearchHit("lalka_1969", "Lalka - Restored", Some(1968), None))
    c.pickBestSearchHit(hits, "Lalka", Some(2026)) shouldBe None

    // An UNDATED re-issue still passes — that is what this arm is for.
    val undated = Seq(RottenTomatoesClient.SearchHit("lalka_rr", "Lalka - Re-Release", None, None))
    thePoint {
      c.pickBestSearchHit(undated, "Lalka", Some(2026)).map(_.slug) shouldBe Some("lalka_rr")
    }
  }

  it should "not let a Restored hit rescue an exact title that failed the year" in {
    // A "- Restored" / "- Re-Release" hit carries the RE-RELEASE year, so it confirms
    // against a 2026 query while its page is the 1968 film. Year-filtering the modifier
    // rather than suppressing it therefore reopens the /m/lalka_1969 leak — which is why
    // the fallback is gated on there being no exact title AT ALL.
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(
      RottenTomatoesClient.SearchHit("lalka_1969", "Lalka", Some(1968), None),
      RottenTomatoesClient.SearchHit("lalka_restored", "Lalka - Restored", Some(2026), None))
    thePoint {
      c.pickBestSearchHit(hits, "Lalka", Some(2026)) shouldBe None
    }
  }

  it should "refuse rather than fall through to a modifier when the exact title fails the year" in {
    // The year guard filters the EXACT set; emptying it used to hand control to the
    // MODIFIER branch, which is unguarded on purpose. So a 2026 "Lalka" whose exact
    // hit carries no year could still land on a 1968 ":  Restored" re-issue — a worse
    // answer than the one the guard just rejected. An exact title that failed the year
    // means "not this film", not "try something looser".
    val c = new RottenTomatoesClient(stub(Set.empty))
    val hits = Seq(
      RottenTomatoesClient.SearchHit("lalka", "Lalka", None, None),
      RottenTomatoesClient.SearchHit("lalka_1969", "Lalka: Restored", Some(1968), None))
    thePoint {
      c.pickBestSearchHit(hits, "Lalka", Some(2026)) shouldBe None
    }
  }

  // ── Concurrent slug-variant probing ───────────────────────────────────────
  //
  // canonicalUrl fires its candidate slugs (via ConcurrentCandidateProbe)
  // concurrently rather than one at a time — see tools.ConcurrentCandidateProbeSpec
  // for the primitive's own tests. These two pin the two things that matter at
  // the CLIENT level: the probes actually overlap, and priority order still decides
  // the winner rather than whichever candidate answers first.

  it should "probe candidate slugs concurrently, not sequentially" in {
    val http = new RendezvousHttpFetch()
    val c = new RottenTomatoesClient(http)
    // "The North" + year has 4 candidate slugs (year-suffixed/bare x primary/de-articled); probed one at a time, no two requests would ever be in flight together.
    thePoint {
      c.canonicalUrl("The North", Some(2026)) shouldBe None
      http.peakInFlight should be >= 2
    }
  }

  // The RT twin of MetacriticClientSpec's "Odyssey" regression: the correct
  // year-suffixed slug answers SLOWLY, while a lower-priority, undated slug
  // (which the year guard can't reject — see "abstain (None) when the page has
  // only a re-release releaseDate and no releaseYear" above) answers INSTANTLY.
  // If candidate resolution picked whichever response landed first, the
  // undated (possibly wrong) page would win.
  it should "keep priority order deciding the winner even when a later, undated candidate answers faster" in {
    val undatedAnswered = new java.util.concurrent.CountDownLatch(1)
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(url =>
        if (url.endsWith("/m/the_north_2026")) {
          // The dated page answers only once the undated one already has (bounded, in case it is never asked).
          undatedAnswered.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
          rtMoviePage(2026)
        }
        else if (url.endsWith("/m/the_north"))
          try """<html><body><script>{"mediaType":"movie"}</script></body></html>""" finally undatedAnswered.countDown()
        else UpstreamNotFound(url)))
    thePoint {
      c.canonicalUrl("The North", Some(2026)) shouldBe
        Some("https://www.rottentomatoes.com/m/the_north_2026")
    }
  }

  "pageFor" should "read the film's record off its page: name, origin year, director, details-list runtime and cast" in {
    // Recorded 2026-10-04 (trimmed): Dune's page also carries its trailer's length ("2:29", a 149.858 s PROMO video);
    // the film's own runtime is the details list's "2h 35m". RT names the film "Dune (2021)" to tell it from Lynch's.
    val page = FixtureFile.resource("fixtures/rottentomatoes/movie_dune_2021_runtime_beside_trailer.html")
    val c = new RottenTomatoesClient(new ScriptedByUrlHttpFetch(_ => page))
    val read = c.pageFor(RottenTomatoesClient.movieUrl("dune_2021")).get
    thePoint {
      (read.title, read.year, read.runtime, read.directors) shouldBe ((Some("Dune"), Some(2021), Some(155), Set("Denis Villeneuve")))
      read.cast should contain ("Timothée Chalamet")
    }
  }

  "parseRuntime" should "read hours and minutes, minutes alone, and nothing when the details list has no runtime" in {
    def details(value: String) = s"""<rt-text class="key" size="0.875" data-qa="item-label">Runtime</rt-text>\n</dt>\n<dd data-qa="item-value-group">\n<rt-text data-qa="item-value">$value</rt-text>"""
    thePoint {
      RottenTomatoesClient.parseRuntime(details("1h 27m")) shouldBe Some(87)
      RottenTomatoesClient.parseRuntime(details("58m")) shouldBe Some(58)
      RottenTomatoesClient.parseRuntime(details("2h")) shouldBe Some(120)
      RottenTomatoesClient.parseRuntime("""<rt-text slot="iconic-video-runtime" size="0.75">2:29</rt-text>""") shouldBe None
    }
  }

  "ownName" should "drop only the year RT appends to a namesake's name" in {
    thePoint {
      RottenTomatoesClient.ownName("Dune (2021)") shouldBe "Dune"
      RottenTomatoesClient.ownName("Dune") shouldBe "Dune"
      RottenTomatoesClient.ownName("1984 (1956)") shouldBe "1984"
    }
  }
}
