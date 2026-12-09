package services.enrichment


import services.movies.{CaffeineMovieCache, InMemoryMovieRepository}
import clients.HttpTmdbClient
import models.{Filmweb, MovieRecord, Multikino, Source, SourceData, Tmdb}
import org.scalatest.flatspec.AnyFlatSpec
import clients.tools.{FailingHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.matchers.should.Matchers
import tools.{RoutingHttpFetch, UpstreamNotFound}
import services.movies.SingleCountryNormalizer.titleNormalizer

/**
 * Tests for `FilmwebRatings` — the extracted Filmweb stage. Mirrors the
 * other ratings specs (`ImdbRatingsSpec`, `RottenTomatoesRatingsSpec`).
 */
class FilmwebRatingsSpec extends AnyFlatSpec with Matchers {

  // Filmweb's fake speaks the real site's vocabulary: a URL it doesn't serve is
  // a 404 ("no such film"), not a generic error ("the site is broken"). The
  // clients now tell those apart — see tools.ReadOutcome.
  private def filmwebSite(routes: Map[String, String]) =
    new RoutingHttpFetch(routes, unroutedIsNotFound = true)


  // ── Scaffolding ─────────────────────────────────────────────────────────────

  // Filmweb's API endpoints we stub here:
  //   /live/search?query=...  → search hits
  //   /film/{id}/info         → title + year
  //   /film/{id}/rating       → rate
  // `RoutingHttpFetch` matches by URL substring.

  /** TmdbClient with no API key — every method short-circuits to None / empty
   *  without making a network call. Used by tests whose path doesn't exercise
   *  URL discovery (i.e. row already has a filmwebUrl). */
  private val disabledTmdb = new HttpTmdbClient(FailingHttpFetch.Unexpected, apiKey = None)

  private def mkEnrichment(
    imdbId:        String,
    filmwebUrl:    Option[String] = None,
    filmwebRating: Option[Double] = None
  ): MovieRecord =
    MovieRecord(
      imdbId        = Some(imdbId), tmdbId = Some(42),
      filmwebUrl    = filmwebUrl,
      filmwebRating = filmwebRating
    )

  // ── refreshOneSync: existing URL → rating-only refresh ─────────────────────

  // The third face of the same prod leak (see `RottenTomatoesRatingsSpec` /
  // `MetascoreRatingsSpec`): `zaproszenie|1986` — Wanda Jakubowska's war drama —
  // stored filmweb.pl/film/Zaproszenie-2026-10109168, Olivia Wilde's film. A
  // Filmweb URL carries its film's year in the path, so the contradiction is
  // readable without fetching anything; re-resolution can never clear it,
  // because it writes only when it finds a page and there is none to find.
  "a stored URL naming a different film's year" should "be dropped rather than refreshed" in {
    val url = "https://www.filmweb.pl/film/Zaproszenie-2026-10109168"
    val repository = new InMemoryMovieRepository(Seq(
      ("Zaproszenie", Some(1986), mkEnrichment("tt0092281", filmwebUrl = Some(url), filmwebRating = Some(7.4))
        .copy(data = Map[Source, SourceData](Filmweb -> SourceData(
          originalTitle = Some("The Invite"), director = Seq("Olivia Wilde"), releaseYear = Some(2026)))))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map("/film/10109168/rating" -> """{"rate":7.4,"count":1000}""")))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Zaproszenie", Some(1986)))

    val row = cache.get(cache.keyOf("Zaproszenie", Some(1986)))
    row.flatMap(_.filmwebUrl)    shouldBe None
    row.flatMap(_.filmwebRating) shouldBe None
    // The page's credits/original title came off the same wrong film — they'd
    // keep feeding display fields and re-resolution hints if left behind.
    row.flatMap(_.data.get(Filmweb)) shouldBe None
  }

  // The director exemption (a retrospective's screening year vs the film's own:
  // "Przekleństwa niewinności" 2026 is Coppola's 1999 film) must be decided by
  // the TRUSTED side — TMDB's credit or the cinemas' — agreeing with the page.
  // The Filmweb slot was written off the suspect page itself, so its credit can
  // only ever agree with itself.
  private def retrospective(slots: Map[Source, SourceData]) = {
    val url = "https://www.filmweb.pl/film/Przekle%C5%84stwa+niewinno%C5%9Bci-1999-1084"
    val repository = new InMemoryMovieRepository(Seq(
      ("Przekleństwa niewinności", Some(2026),
        mkEnrichment("tt0159097", filmwebUrl = Some(url), filmwebRating = Some(7.4)).copy(data = slots))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map("/film/1084/rating" -> """{"rate":7.4,"count":1000}""")))
    SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb).refreshOneSync(cache.keyOf("Przekleństwa niewinności", Some(2026)))
    cache.get(cache.keyOf("Przekleństwa niewinności", Some(2026))).flatMap(_.filmwebUrl)
  }
  private val pageCredit = Filmweb -> SourceData(director = Seq("Sofia Coppola"), releaseYear = Some(1999))

  it should "be kept across a retrospective's year when TMDB credits the page's director" in {
    retrospective(Map(pageCredit, Tmdb -> SourceData(director = Seq("Sofia Coppola")))) shouldBe defined
  }

  it should "be dropped when only the suspect page's own slot credits that director" in {
    retrospective(Map(pageCredit)) shouldBe None
  }

  it should "be dropped when the trusted credit names someone else" in {
    retrospective(Map(pageCredit, Tmdb -> SourceData(director = Seq("Wanda Jakubowska")))) shouldBe None
  }

  it should "be kept when the URL's year agrees with the film's" in {
    val url = "https://www.filmweb.pl/film/Zaproszenie-2026-10109168"
    val repository = new InMemoryMovieRepository(Seq(
      ("Zaproszenie", Some(2026), mkEnrichment("tt14173636", filmwebUrl = Some(url), filmwebRating = Some(6.0)))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map("/film/10109168/rating" -> """{"rate":7.4,"count":1000}""")))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Zaproszenie", Some(2026)))

    val row = cache.get(cache.keyOf("Zaproszenie", Some(2026)))
    row.flatMap(_.filmwebUrl)    shouldBe Some(url)
    row.flatMap(_.filmwebRating) shouldBe Some(7.4)
  }

  it should "be kept when the URL carries no year — silence is not a contradiction" in {
    val url = "https://www.filmweb.pl/film/Lalka-1174"
    val repository = new InMemoryMovieRepository(Seq(
      ("Lalka", Some(1968), mkEnrichment("tt0064570", filmwebUrl = Some(url), filmwebRating = Some(6.0)))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map("/film/1174/rating" -> """{"rate":6.6,"count":1000}""")))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Lalka", Some(1968)))

    cache.get(cache.keyOf("Lalka", Some(1968))).flatMap(_.filmwebUrl) shouldBe Some(url)
  }

  "refreshOneSync" should "fetch the rating via the stored URL's id and write it back when it changes" in {
    val url = "https://www.filmweb.pl/film/Mortal+Kombat+II-2026-10007434"
    val repository = new InMemoryMovieRepository(Seq(
      ("Mortal Kombat II", Some(2026), mkEnrichment("tt1", filmwebUrl = Some(url), filmwebRating = Some(6.0)))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/film/10007434/rating" -> """{"rate":6.72,"count":1000}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Mortal Kombat II", Some(2026)))

    // Stored at the badge's one-decimal display precision (6.72 → "6.7"), not the
    // raw vote average — see RatingDisplay.
    cache.get(cache.keyOf("Mortal Kombat II", Some(2026))).flatMap(_.filmwebRating) shouldBe Some(6.7)
  }

  it should "skip search + info when the URL and its slot are present (cheap rating-only path)" in {
    // Verify by stubbing ONLY the rating endpoint; any other call would throw
    // "unstubbed URL".
    val url = "https://www.filmweb.pl/film/Title-9999"
    val repository = new InMemoryMovieRepository(Seq(("X", None, mkEnrichment("tt1", filmwebUrl = Some(url))
      .copy(data = Map[Source, SourceData](Filmweb -> SourceData(originalTitle = Some("Title")))))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/film/9999/rating" -> """{"rate":7.5,"count":1}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    noException should be thrownBy ratings.refreshOneSync(cache.keyOf("X", None))
    cache.get(cache.keyOf("X", None)).flatMap(_.filmwebRating) shouldBe Some(7.5)
  }

  // A page the projection linked -- the resolver's Filmweb fallback for a film TMDB has no record of
  // (FilmRecordDrafts.heldLinks, which drops the slot of the page it replaces) -- arrives as a URL alone. The
  // rating-only refresh never read its content, so PL "Flow" (2024) showed no original title, genres or plot; the
  // same page found by a title search first kept them. A URL with no slot is read whole, as a discovery is.
  it should "read the whole page of a stored URL the row holds no Filmweb slot for" in {
    val url = "https://www.filmweb.pl/film/Flow-2024-10052360"
    val repository = new InMemoryMovieRepository(Seq(("Flow", Some(2024), MovieRecord(filmwebUrl = Some(url),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Flow"), releaseYear = Some(2024)))))), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/film/10052360/info"    -> """{"title":"Flow","originalTitle":"Straume","year":2024}""",
      "/film/10052360/preview" -> """{"directors":[{"id":1,"name":"Gints Zilbalodis"}],"genres":[{"id":2,"name":{"text":"Animacja"}}],"plot":{"synopsis":"Kot w łódce."}}""",
      "/film/10052360/rating"  -> """{"rate":8.04,"count":900}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Flow", Some(2024)))

    val row = cache.get(cache.keyOf("Flow", Some(2024))).get
    row.filmwebUrl    shouldBe Some(url)
    row.filmwebRating shouldBe Some(8.0)
    val slot = row.data(Filmweb)
    slot.originalTitle shouldBe Some("Straume")
    slot.releaseYear   shouldBe Some(2024)
    slot.director      shouldBe Seq("Gints Zilbalodis")
    slot.genres        shouldBe Seq("Animacja")
    slot.synopsis      shouldBe Some("Kot w łódce.")
  }

  // ── refreshOneSync: missing URL → full lookup ──────────────────────────────

  "refreshOneSync (no stored URL)" should "fall through to filmweb.lookup, populating both URL and rating" in {
    val repository  = new InMemoryMovieRepository(Seq(("Drama", Some(2024), mkEnrichment("tt1"))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"          -> """{"searchHits":[{"id":555,"type":"film","matchedTitle":"Drama"}]}""",
      "/film/555/info"        -> """{"title":"Drama","year":2024}""",
      "/film/555/rating"      -> """{"rate":7.2,"count":500}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Drama", Some(2024)))

    val after = cache.get(cache.keyOf("Drama", Some(2024))).get
    after.filmwebUrl    should not be empty
    after.filmwebUrl.get should endWith ("-555")
    after.filmwebRating shouldBe Some(7.2)
  }

  // ── refreshOneSync: URL discovery uses TMDB-derived fallback + directors ───

  it should "pass TMDB's originalTitle as fallback and TMDB credits as directors to filmweb.lookup" in {
    // Cinema scrapes "Diuna: Część druga" (Polish title); the row already
    // carries an `originalTitle` (the cinema-reported English/original), a
    // tmdbId, and one cinema's director slot. The lookup should:
    //   - Search Filmweb with the Polish title (succeeds, one hit).
    //   - Verify the Filmweb /preview director matches TMDB's credits.
    //   - Persist the URL + rating.
    val tmdbBody    = """{"id":693134,"title":"Dune: Part Two","release_date":"2024-02-27","alternative_titles":{"titles":[]}}"""
    val creditsBody = """{"id":693134,"crew":[{"job":"Director","name":"Denis Villeneuve"}]}"""
    val tmdb = new HttpTmdbClient(http = new ScriptedByUrlHttpFetch(url =>
        if (url.contains("/movie/693134?")) tmdbBody
        else if (url.contains("/movie/693134/credits")) creditsBody
        else UpstreamNotFound(url)), apiKey = Some(settings.TmdbApiKey("stub")))

    val repository = new InMemoryMovieRepository(Seq(
      ("Diuna: Część druga", Some(2024), MovieRecord(
        imdbId        = Some("tt15239678"),
        tmdbId        = Some(693134),
        data = Map[Source, SourceData](
          Multikino -> SourceData(
            title    = Some("Diuna: Część druga"),
            director = Seq("Denis Villeneuve")
          ),
          Tmdb -> SourceData(originalTitle = Some("Dune: Part Two"))
        )
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"          -> """{"searchHits":[{"id":779836,"type":"film","matchedTitle":"Diuna"}]}""",
      "/film/779836/info"     -> """{"title":"Diuna: Część druga","originalTitle":"Dune: Part Two","year":2024}""",
      "/film/779836/preview"  -> """{"directors":[{"id":1,"name":"Denis Villeneuve"}]}""",
      "/film/779836/rating"   -> """{"rate":8.2,"count":100}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, tmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Diuna: Część druga", Some(2024)))

    val after = cache.get(cache.keyOf("Diuna: Część druga", Some(2024))).get
    after.filmwebUrl    should not be empty
    after.filmwebUrl.get should include ("-779836")
    after.filmwebRating shouldBe Some(8.2)
  }

  it should "drop a row whose only Filmweb candidate has a director that doesn't match TMDB's" in {
    // Same shape, but Filmweb returns the wrong "Belle" (Asante, 2013); TMDB
    // knows the cinema is screening Hosoda's 2021 anime. Director mismatch
    // → tightened lookup returns None → row stays URL-less.
    val tmdbBody    = """{"id":682507,"title":"Belle","release_date":"2021-07-16","alternative_titles":{"titles":[]}}"""
    val creditsBody = """{"id":682507,"crew":[{"job":"Director","name":"Mamoru Hosoda"}]}"""
    val tmdb = new HttpTmdbClient(http = new ScriptedByUrlHttpFetch(url =>
        if (url.contains("/movie/682507?")) tmdbBody
        else if (url.contains("/movie/682507/credits")) creditsBody
        else UpstreamNotFound(url)), apiKey = Some(settings.TmdbApiKey("stub")))

    val repository = new InMemoryMovieRepository(Seq(
      ("Belle", Some(2021), MovieRecord(
        tmdbId = Some(682507),
        data   = Map[Source, SourceData](Tmdb -> SourceData(originalTitle = Some("Belle")))
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"      -> """{"searchHits":[{"id":1,"type":"film","matchedTitle":"Belle"}]}""",
      "/film/1/info"      -> """{"title":"Belle","year":2013}""",
      "/film/1/preview"   -> """{"directors":[{"id":10,"name":"Amma Asante"}]}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, tmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Belle", Some(2021)))

    val after = cache.get(cache.keyOf("Belle", Some(2021))).get
    after.filmwebUrl    shouldBe None
    after.filmwebRating shouldBe None
  }

  it should "read a parenthesised (YYYY) off the cinema title as the Filmweb lookup year for a year-less row" in {
    // "Konwicki: Lawa (1989)" — a yearless retrospective TMDB never resolved (no
    // tmdbId, no director). Filmweb's fuzzy search surfaces BOTH the unrelated
    // "Lawa"/orig "Lava" (2014, id 719437) and the real 1989 Konwicki film
    // (id 111). Without the embedded-year hint the lookup had no year to gate the
    // collision and took the first hit (2014); reading "(1989)" off the cinema
    // title lets the year gate drop the 2014 film and land the 1989 one.
    val repository = new InMemoryMovieRepository(Seq(
      ("Lawa", None, MovieRecord(
        data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Konwicki: Lawa (1989)")))
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val fetch = filmwebSite(Map(
      "/live/search"      -> """{"searchHits":[
        |  {"id":719437,"type":"film","matchedTitle":"Lawa"},
        |  {"id":111,"type":"film","matchedTitle":"Lawa"}
        |]}""".stripMargin,
      "/film/719437/info" -> """{"title":"Lawa","originalTitle":"Lava","year":2014}""",
      "/film/111/info"    -> """{"title":"Lawa","year":1989}""",
      "/film/111/rating"  -> """{"rate":7.1,"count":500}"""
    ))
    val filmweb = new FilmwebClient(fetch)
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    // The row keys on its derived display title (year-less scraped key); grab it
    // rather than reconstruct the sanitisation here.
    val key = cache.entries.head._1
    key.year shouldBe None
    ratings.refreshOneSync(key)

    val after = cache.get(key).get
    after.filmwebUrl.get should include ("-111")
    after.filmwebUrl.get should not include ("719437")
  }

  it should "store Filmweb's originalTitle, year, directors, genres and plot on the Filmweb slot" in {
    // Filmweb-only row (TMDB never resolved). On URL discovery it must persist a
    // FULL content slot — the Filmweb counterpart of an IMDb/TMDB slot — so the
    // Polish plot, directors, original title and year are available to back the
    // display fields when no other source has them.
    val repository = new InMemoryMovieRepository(Seq(
      ("Ostatni konsjerż", None, MovieRecord(
        data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Ostatni konsjerż"), releaseYear = Some(2025)))
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"      -> """{"searchHits":[{"id":900,"type":"film","matchedTitle":"Ostatni konsjerż"}]}""",
      "/film/900/info"    -> """{"title":"Ostatni konsjerż","originalTitle":"Der letzte Concierge","year":2025}""",
      "/film/900/preview" -> """{"directors":[{"id":1,"name":"Gastón Solnicki"}],"genres":[{"id":2,"name":{"text":"Dramat"}}],"plot":{"synopsis":"Lucius Glantz walczy o hotel."}}""",
      "/film/900/rating"  -> """{"rate":4.7,"count":50}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    val key = cache.entries.head._1
    ratings.refreshOneSync(key)

    val slot = cache.get(key).get.data(Filmweb)
    slot.originalTitle shouldBe Some("Der letzte Concierge")
    slot.releaseYear   shouldBe Some(2025)
    slot.director      shouldBe Seq("Gastón Solnicki")
    slot.genres        shouldBe Seq("Dramat")
    slot.synopsis      shouldBe Some("Lucius Glantz walczy o hotel.")
  }

  it should "re-kick IMDb-id resolution when URL discovery adds a director/originalTitle to a tmdbNoMatch row" in {
    // End-to-end: a film TMDB missed (tmdbNoMatch) gains a Filmweb slot with an
    // original title + director; the write must fire the enrichment retrigger with
    // ResolveImdbId so Filmweb's data re-attempts the IMDb id.
    import services.movies.RetriggerKind
    val captured = scala.collection.mutable.ListBuffer.empty[Set[RetriggerKind]]
    val repository = new InMemoryMovieRepository(Seq(
      ("Ostatni konsjerż", None, MovieRecord(
        tmdbAttempt = Some(models.TmdbAttempt.Legacy),
        // The cinema dates it: a TMDB-less row is linked only to a page that agrees (`TmdbLessRatingLinks`).
        data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Ostatni konsjerż"), releaseYear = Some(2025)))
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, retrigger = (_, _, kinds, _) => { captured += kinds; () }, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"      -> """{"searchHits":[{"id":900,"type":"film","matchedTitle":"Ostatni konsjerż"}]}""",
      "/film/900/info"    -> """{"title":"Ostatni konsjerż","originalTitle":"Der letzte Concierge","year":2025}""",
      "/film/900/preview" -> """{"directors":[{"id":1,"name":"Gastón Solnicki"}],"genres":[{"id":2,"name":{"text":"Dramat"}}]}""",
      "/film/900/rating"  -> """{"rate":4.7,"count":50}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.entries.head._1)

    val kinds = captured.flatten.toSet
    kinds should contain (RetriggerKind.ResolveImdbId)
  }

  // ── Failure handling ───────────────────────────────────────────────────────

  // Was "swallow Filmweb fetch failures without throwing". A failed read is not
  // an answer of "no rating": it now reaches RatingHandler so the attempt is
  // recorded, freshness and the cadence are left alone, and the queue retries.
  // The stored rating must still survive untouched. See tools.ReadOutcome.
  it should "propagate a Filmweb fetch failure while leaving the stored rating intact" in {
    val url  = "https://www.filmweb.pl/film/Foo-7"
    val repository = new InMemoryMovieRepository(Seq(("Foo", None, mkEnrichment("tt1", filmwebUrl = Some(url), filmwebRating = Some(6.0)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val brokenFilmweb = new FilmwebClient(RoutingHttpFetch.dead("boom"))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, brokenFilmweb)

    a[RuntimeException] should be thrownBy ratings.refreshOneSync(cache.keyOf("Foo", None))
    cache.get(cache.keyOf("Foo", None)).flatMap(_.filmwebRating) shouldBe Some(6.0)
  }

  it should "be a no-op when the cache has no entry for the key" in {
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, new FilmwebClient(RoutingHttpFetch.dead("unused")))
    noException should be thrownBy ratings.refreshOneSync(cache.keyOf("Missing", None))
  }

  it should "not write back when the rating is unchanged (idempotent)" in {
    val url = "https://www.filmweb.pl/film/Foo-12"
    val repository = new InMemoryMovieRepository(Seq(("Foo", None, mkEnrichment("tt1", filmwebUrl = Some(url), filmwebRating = Some(7.5)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    val filmweb = new FilmwebClient(filmwebSite(Map("/film/12/rating" -> """{"rate":7.5,"count":1}""")))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Foo", None))

    repository.upserts shouldBe empty
  }

  it should "not write back when the rating drifts below display precision (vote-count noise)" in {
    // Filmweb's vote average creeps by ~1e-5 every fetch; the badge shows one
    // decimal, so a stored 7.5 seeing a fresh 7.53 is invisible. Rewriting the row
    // (and re-projecting the read model) for it is the steady per-refresh write
    // churn — the stored value already sits at display precision (RatingDisplay).
    val url = "https://www.filmweb.pl/film/Foo-12"
    val repository = new InMemoryMovieRepository(Seq(
      ("Foo", None, mkEnrichment("tt1", filmwebUrl = Some(url), filmwebRating = Some(7.5)))), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.upserts.clear()
    val filmweb = new FilmwebClient(filmwebSite(Map("/film/12/rating" -> """{"rate":7.53,"count":1001}""")))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    ratings.refreshOneSync(cache.keyOf("Foo", None))

    repository.upserts shouldBe empty
  }

  // ── refreshAll ──────────────────────────────────────────────────────────────

  "refreshAll" should "do the cheap rating-only path for rows with a URL and full lookup for rows without" in {
    val urlA = "https://www.filmweb.pl/film/A-1"
    val urlB = "https://www.filmweb.pl/film/B-2"
    val repository = new InMemoryMovieRepository(Seq(
      ("A", None, mkEnrichment("tt1", filmwebUrl = Some(urlA), filmwebRating = Some(5.0))),  // changed
      ("B", None, mkEnrichment("tt2", filmwebUrl = Some(urlB), filmwebRating = Some(6.0))),  // unchanged
      ("C", None, mkEnrichment("tt3"))                                                       // full lookup
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/film/1/rating"   -> """{"rate":7.4,"count":1}""",
      "/film/2/rating"   -> """{"rate":6.0,"count":1}""",
      "/live/search"     -> """{"searchHits":[{"id":33,"type":"film","matchedTitle":"C"}]}""",
      "/film/33/info"    -> """{"title":"C","year":2024}""",
      "/film/33/rating"  -> """{"rate":8.1,"count":1}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    val result = ratings.refreshAll()

    // The walk fans its rows over a pool and swallows every per-row failure to a
    // debug log, so a read that THREW (rather than answering "no such film")
    // used to surface only as a missing URL three assertions later. Name it here.
    withClue("a per-row failure means the stubbed fetch threw, not that Filmweb had no match: ") {
      result.failed shouldBe Some(0)
    }
    cache.get(cache.keyOf("A", None)).flatMap(_.filmwebRating) shouldBe Some(7.4)
    cache.get(cache.keyOf("B", None)).flatMap(_.filmwebRating) shouldBe Some(6.0)
    val c = cache.get(cache.keyOf("C", None)).get
    c.filmwebUrl.get  should endWith ("-33")
    c.filmwebRating shouldBe Some(8.1)
  }

  // ── auditOneSync (backfill API) ────────────────────────────────────────────

  "auditOneSync" should "drop a stored URL whose canonical id no longer matches the row's identity" in {
    // Row carries a stale Filmweb URL pointing at a completely unrelated film
    // (the legacy buggy lookup picked it). The tightened re-resolve returns
    // None because no candidate clears the title bar → URL + rating cleared.
    val staleUrl = "https://www.filmweb.pl/film/Its+About+Time-2015-838929"
    val repository = new InMemoryMovieRepository(Seq(
      ("Wartość sentymentalna", Some(2025), mkEnrichment(
        "tt1", filmwebUrl = Some(staleUrl), filmwebRating = Some(7.5)
      ))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"     -> """{"searchHits":[{"id":838929,"type":"film","matchedTitle":"Wartość sentymentalna"}]}""",
      "/film/838929/info" -> """{"title":"It's About Time","year":2015}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    val outcome = ratings.auditOneSync("Wartość sentymentalna", Some(2025))

    outcome shouldBe SiteRatings.Dropped(staleUrl)
    val after = cache.get(cache.keyOf("Wartość sentymentalna", Some(2025))).get
    after.filmwebUrl    shouldBe None
    after.filmwebRating shouldBe None
  }

  it should "report Corrected when re-resolution picks a different canonical URL" in {
    val staleUrl  = "https://www.filmweb.pl/film/Wrong-2015-111"
    val rightId   = 222
    val repository = new InMemoryMovieRepository(Seq(
      ("Foo", Some(2024), mkEnrichment("tt1", filmwebUrl = Some(staleUrl), filmwebRating = Some(5.0)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"          -> s"""{"searchHits":[{"id":$rightId,"type":"film","matchedTitle":"Foo"}]}""",
      s"/film/$rightId/info"  -> """{"title":"Foo","year":2024}""",
      s"/film/$rightId/rating"-> """{"rate":8.0,"count":1}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    val outcome = ratings.auditOneSync("Foo", Some(2024))

    outcome shouldBe a [SiteRatings.Corrected]
    val after = cache.get(cache.keyOf("Foo", Some(2024))).get
    after.filmwebUrl.get should include (s"-$rightId")
    after.filmwebRating  shouldBe Some(8.0)
  }

  it should "report Kept when re-resolution returns the same canonical URL" in {
    val rightId = 333
    val rightUrl = s"https://www.filmweb.pl/film/Foo-2024-$rightId"
    val repository = new InMemoryMovieRepository(Seq(
      ("Foo", Some(2024), mkEnrichment("tt1", filmwebUrl = Some(rightUrl), filmwebRating = Some(7.0)))
    ), normalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"           -> s"""{"searchHits":[{"id":$rightId,"type":"film","matchedTitle":"Foo"}]}""",
      s"/film/$rightId/info"   -> """{"title":"Foo","originalTitle":"Foo Original","year":2024}""",
      s"/film/$rightId/preview"-> """{"directors":[{"id":1,"name":"Jane Doe"}],"genres":[{"id":2,"name":{"text":"Dramat"}}],"plot":{"synopsis":"Blurb po polsku."}}""",
      s"/film/$rightId/rating" -> """{"rate":7.0,"count":1}"""
    )))
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb)

    val outcome = ratings.auditOneSync("Foo", Some(2024))

    outcome shouldBe SiteRatings.Kept(rightUrl)
    val after = cache.get(cache.keyOf("Foo", Some(2024))).get
    after.filmwebUrl    shouldBe Some(rightUrl)
    after.filmwebRating shouldBe Some(7.0)
    // A Kept (same-URL) audit still BACKFILLS the full Filmweb content slot, so a
    // row enriched before Filmweb became a full source gains its metadata.
    val slot = after.data(models.Filmweb)
    slot.originalTitle shouldBe Some("Foo Original")
    slot.director      shouldBe Seq("Jane Doe")
    slot.genres        shouldBe Seq("Dramat")
    slot.synopsis      shouldBe Some("Blurb po polsku.")
  }

  // ── hint-keyed url cache ─────────────────────────────────────────────────────

  // `auditOneSync` re-resolves the url on every call, so two audits of the same
  // row exercise url discovery twice. The cache should make the SECOND audit
  // skip the Filmweb `/live/search` (the expensive discovery), rebuilding the
  // rating/genres from the cached url instead.
  private def countedFilmwebSite(): RoutingHttpFetch = filmwebSite(Map(
    "/live/search"     -> """{"searchHits":[{"id":555,"type":"film","matchedTitle":"Foo"}]}""",
    "/film/555/info"   -> """{"title":"Foo","year":2024}""",
    "/film/555/rating" -> """{"rate":7.2,"count":500}"""
  ))

  private def searches(site: RoutingHttpFetch): Int = site.calls.count(_._2.contains("/live/search"))

  // ── onImdbIdMissing callback ─────────────────────────────────────────────────

  "refreshOneSync (url discovered, no imdbId)" should "fire the callback so Wikidata resolution is triggered" in {
    val repository = new InMemoryMovieRepository(Seq(
      ("Popiół i diament", Some(1958),
        MovieRecord(tmdbId = Some(1), data = Map(Tmdb -> SourceData(originalTitle = Some("Ashes and Diamonds")))))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/live/search"    -> s"""{"searchHits":[{"id":1118,"type":"film","matchedTitle":"Popiół i diament"}]}""",
      "/film/1118/info" -> """{"title":"Popiół i diament","year":1958}""",
      "/film/1118/rating" -> """{"rate":8.1,"count":2000}"""
    )))
    var fired: Option[(String, Option[Int], String)] = None
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb,
      onImdbIdMissing = (title, year, search) => fired = Some((title, year, search)))

    ratings.refreshOneSync(cache.keyOf("Popiół i diament", Some(1958)))

    fired shouldBe Some(("Popiół i diament", Some(1958), "Ashes and Diamonds"))
  }

  "refreshOneSync (url already set, no imdbId)" should "fire the callback on rating-only refresh to catch existing rows" in {
    val url        = "https://www.filmweb.pl/film/Popiół+i+diament-1958-1118"
    val repository = new InMemoryMovieRepository(Seq(
      ("Popiół i diament", Some(1958), MovieRecord(tmdbId = Some(1), filmwebUrl = Some(url)))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/film/1118/rating" -> """{"rate":8.1,"count":2000}"""
    )))
    var fired = false
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb,
      onImdbIdMissing = (_, _, _) => fired = true)

    ratings.refreshOneSync(cache.keyOf("Popiół i diament", Some(1958)))

    fired shouldBe true
  }

  it should "NOT fire the callback when imdbId is already resolved" in {
    val url        = "https://www.filmweb.pl/film/Popiół+i+diament-1958-1118"
    val repository = new InMemoryMovieRepository(Seq(
      ("Popiół i diament", Some(1958),
        MovieRecord(imdbId = Some("tt0052080"), tmdbId = Some(1), filmwebUrl = Some(url)))
    ), normalizer = titleNormalizer)
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val filmweb = new FilmwebClient(filmwebSite(Map(
      "/film/1118/rating" -> """{"rate":8.1,"count":2000}"""
    )))
    var fired = false
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, filmweb,
      onImdbIdMissing = (_, _, _) => fired = true)

    ratings.refreshOneSync(cache.keyOf("Popiół i diament", Some(1958)))

    fired shouldBe false
  }

  "the Filmweb url cache" should "search once across two audits of the same row" in {
    val site = countedFilmwebSite()
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Foo", Some(2024), mkEnrichment("tt1"))), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, new FilmwebClient(site),
      new services.resolution.WriteThroughResolutionCache(new services.resolution.InMemoryResolutionStore(normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned)))

    ratings.auditOneSync("Foo", Some(2024))
    ratings.auditOneSync("Foo", Some(2024))
    searches(site) shouldBe 1
  }

  it should "search on every audit without the cache (control)" in {
    val site = countedFilmwebSite()
    val cache = new CaffeineMovieCache(new InMemoryMovieRepository(Seq(("Foo", Some(2024), mkEnrichment("tt1"))), normalizer = titleNormalizer), normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val ratings = SiteRatingsOf.filmweb(cache, disabledTmdb, new FilmwebClient(site),
      services.resolution.ResolutionCache.passthrough)

    ratings.auditOneSync("Foo", Some(2024))
    ratings.auditOneSync("Foo", Some(2024))
    searches(site) shouldBe 2
  }

}
