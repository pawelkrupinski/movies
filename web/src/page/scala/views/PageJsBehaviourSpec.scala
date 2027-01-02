package views

import models.{StoredMovieRecord, TmdbId}

import tools.SpecClock.given

import services.movies.SingleCountryNormalizer.titleNormalizer

import testsupport.TestMessages.given

import com.sun.net.httpserver.HttpExchange
import models.{CinemaCityWroclavia, CinemaShowing, MovieRecord, Poznan, Showtime, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import deploy.RepoFile
import play.api.libs.json.{JsObject, JsString, JsValue, Json}
import tools.{CdpPage, FixtureTestWiring, ServedPageSuite, TestHttpServer}
import tools.contracts.RetryClassificationTable

import java.net.URLDecoder
import java.time.{LocalDate, LocalDateTime}
import java.util.Locale
import testsupport.RootUrls.given

/**
 * JavaScript-behaviour regression for the rendered pages. Spins up a
 * tiny embedded HTTP server in front of the same `08-06-2026` fixture-
 * rendered HTML the snapshot spec asserts on, drives the pages in a
 * headless Chrome over CDP, and asserts on actual DOM state after JS
 * interactions (pill click, search input, URL pinning, reload).
 *
 * Complements `PageSnapshotSpec`: that spec catches "the markup the
 * server emits" regressions; this spec catches "the JS that decides
 * what to show in that markup" regressions — `applyFilters` math,
 * the single-cinema label toggle, the day-stepping wrap, the date ↔
 * URL sync via `history.replaceState`.
 *
 * Why an HTTP server and not file://: `history.replaceState` (called by
 * `syncDateToURL` to rewrite `?date=` on a day change) throws a
 * SecurityError under file:// — the target URL isn't same-origin with
 * the file's directory-scoped origin. Without http://, the rewrite
 * throws synchronously and the rest of the handler (the `applyFilters()`
 * call that updates the DOM) never runs, so every test would look broken
 * even when prod is fine.
 *
 * Skips gracefully when Chrome isn't installed locally — CI images that
 * lack a browser get a green spec with `cancelled` tests; developers
 * with Chrome installed get the full coverage.
 */
class PageJsBehaviourSpec extends AnyFlatSpec with Matchers with ServedPageSuite {

  private val now = LocalDateTime.of(2026, 6, 8, 0, 0)

  private given city: models.City = Poznan
  private val cityPrefix = s"/${city.slug}"

  // One Chrome + one TestHttpServer for the whole spec. Each individual
  // test still gets a fresh tab (clean localStorage, fresh module state)
  // via `openPage`, but pays the cost of wiring + rendering + Chrome
  // boot exactly once across all tests.
  // Every path Chrome fetched as a speculative prefetch (`Sec-Purpose: prefetch`), in arrival order —
  // what the speculation-rules test reads. Written on the server's handler thread, read on the test's.
  private val prefetchedPaths = new java.util.concurrent.ConcurrentLinkedQueue[String]()
  private def recordPrefetch(exchange: HttpExchange): Unit =
    if Option(exchange.getRequestHeaders.getFirst("Sec-Purpose")).exists(_.contains("prefetch")) then
      prefetchedPaths.add(exchange.getRequestURI.getRawPath)

  // `/api/me/state`'s served body — an `AtomicReference`, not a plain var: the
  // language reconcile tests below mutate it from the test thread while
  // `TestHttpServer`'s own handler thread reads it for the reload that test
  // triggers, and a plain var gives no visibility guarantee across that gap
  // (see this file's other notes on this exact class of cross-thread /
  // cross-origin flake). Declared here rather than inline in `beforeAll` so
  // the test methods below can reach it. `disabledCinemas` is a SENTINEL —
  // it stopped being a server-synced field, so a non-empty, distinctive
  // value makes any accidental client-side pull-in visible rather than
  // coincidentally matching an empty local default; nothing in shared.js
  // reads it from here any more (hiddenFilms moved to the granular API,
  // disabledCinemas never round-trips at all), so this route is kept only
  // for the disabledCinemas tests' own "no PUT fires here" negative check
  // and for `language`'s reconcile, which still shares this document.
  private val userStateJson = new java.util.concurrent.atomic.AtomicReference(
    """{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":null}""")

  // This whole spec exercises the Polish (default) deployment. `i18n.js`'s
  // boot no longer sniffs the browser's own locale (see
  // `[[project_client_side_language_switch]]`) — it only ever applies an
  // explicit stored pick — so the served pages stay in Polish regardless of
  // this runner's own Chrome locale, with no pinning needed here.
  private lazy val wiring = {
    val wiring = new FixtureTestWiring("08-06-2026")
    // Load the read-model snapshot instead of the ~110s corpus boot (this spec
    // exercises rendered-page JS, not the pipeline). See ReadModelSnapshot.
    wiring.bootFromSnapshotOrPipeline()
    wiring
  }
  // Web read transform over the worker-projected read model (the shared seam).
  private lazy val service     = new controllers.MovieControllerService(wiring.webReadModel, wiring.clock)
  private lazy val noOauth = Set.empty[String]
  private lazy val cinemas = city.cinemaDisplayNames
  private lazy val schedules       = service.toSchedules(city, now)
  private lazy val corpusFilmCount: Int = schedules.size
  private lazy val firstFixtureTitle: String = schedules.head.movie.title

  // The city-selection landing (`/` with no city cookie) — drives the
  // inline city-search filter. City-independent, so served off-prefix.
  private lazy val pickerFragments = controllers.PickerFragments.rendered()
  private lazy val landingHtml: String = views.html.landing(models.Country.default, isApex = false, pickerFragments).body

  // The GROUPED landing — the same page for a country whose places are found
  // through a heading (`Country.cityGroups`). Poland's is one flat list, so
  // nothing above reaches the disclosure the US and the UK render instead:
  // 52 collapsed states over 1,995 places, and the three that are a state and
  // a single place at once. Rendered under the English bundle that host serves.
  private lazy val groupedLandingHtml: String =
    views.html.landing(models.Country.UnitedStates, isApex = false, pickerFragments)(using testsupport.TestMessages.forLang("en")).body

  // …and the NESTED one. The UK puts a county between its nation and its
  // places, so a heading there sits inside another heading — the shape the
  // filter has to open a whole chain of, and the one the US page cannot
  // exercise at all.
  // The GERMAN landing. Its names are the ones a stripped-diacritics fold gets
  // wrong — nobody types "koln" — and its 16 Bundesländer all arrive shut, so
  // the search box is the way in rather than a convenience.
  private lazy val germanLandingHtml: String =
    views.html.landing(models.Country.Germany, isApex = false, pickerFragments)(using testsupport.TestMessages.forLang("en")).body

  private lazy val nestedLandingHtml: String =
    views.html.landing(models.Country.UnitedKingdom, isApex = false, pickerFragments)(using testsupport.TestMessages.forLang("en")).body

  private lazy val pills = city.cinemaPillMap
  private lazy val indexHtml: String = views.html.repertoire(
    schedules, cinemas, pills, devMode = false, minifier = tools.Minify, pinnedToday = wiring.pinnedToday,
    oauthProviders = noOauth, renderedAt = now
  ).body

  // `/movie/{slug}` mirrors the `MovieController.filmBySlug` action: re-slug
  // the fixture corpus's titles, match, and render the per-film page. Used
  // by the layout-sweep tests to drive /movie through every phone viewport,
  // and by the card-tap tests, which navigate to whatever `data-slug` the
  // card carries.
  private def renderFilm(slug: String): String =
    schedules.find(s => tools.Slugify(s.movie.title) == slug) match {
      case Some(s) =>
        views.html.film(s, s"http://test.local/movie/$slug",
          ogDescription = "", ogImageUrl = controllers.ShareCardUrl.forFilm(s.resolved, city),
          minifier = tools.Minify, pinnedToday = wiring.pinnedToday).body
      case None    => "<html><body>Film not found</body></html>"
    }
  // The first fixture film once the worker has drawn its share card: `og:image` names the
  // card on the country's host instead of the city's static card.
  private lazy val shareCardFilmHtml: String = {
    val s = schedules.head
    val withCard = s.copy(resolved = s.resolved.copy(shareCard = Some(PageJsBehaviourSpec.ShareCardFile)))
    views.html.film(withCard, "http://test.local/movie-share-card", ogDescription = "",
      ogImageUrl = controllers.ShareCardUrl.forFilm(withCard.resolved, city), minifier = tools.Minify, pinnedToday = wiring.pinnedToday).body
  }
  // A purpose-built /movie render for the cinema-fold test: the Poznań
  // fixture corpus tops out at a handful of venues a day, but the fold
  // only bites past ten — London's `one-night-only` runs 62. Take the
  // first schedule and re-seat its single day at 12 distinct cinemas.
  private lazy val manyCinemasHtml: String = views.html.film(
    tools.ManyCinemaFilm(schedules.head), "http://test.local/movie-many",
    ogDescription = "", minifier = tools.Minify, pinnedToday = wiring.pinnedToday).body
  // A /movie render whose showtimes vary in dimension AND version, for the tag pills.
  private lazy val taggedFormatsHtml: String = views.html.film(
    tools.TaggedFormatsFilm(schedules.head), "http://test.local/movie-tags",
    ogDescription = "", minifier = tools.Minify, pinnedToday = wiring.pinnedToday).body
  // Isolated /movie render carrying two sibling-city links — drives the
  // "W innych miastach" popup without depending on the fixture corpus
  // actually having a cross-city duplicate on hand.
  private lazy val otherCitiesHtml: String = views.html.film(
    schedules.head, "http://test.local/movie-other-cities",
    ogDescription = "", minifier = tools.Minify, pinnedToday = wiring.pinnedToday,
    otherCities = tools.OtherCitiesFixture.links).body
  // The listing re-seated with 10,500 synthetic showtimes on one film —
  // crosses `MovieControllerService.LargeCityShowtimeThreshold` so the
  // day carousel's instant-swap path (shared.js `usesInstantDayChange`)
  // can be driven without a real city's worth of scraped data.
  private lazy val manyShowtimesSchedules = tools.ManyShowtimesCity(schedules, now)
  private lazy val manyShowtimesHtml: String = views.html.repertoire(
    manyShowtimesSchedules, cinemas, pills, devMode = false, minifier = tools.Minify, pinnedToday = wiring.pinnedToday,
    oauthProviders = noOauth, renderedAt = now,
    isLargeCity = controllers.MovieControllerService.totalShowtimes(manyShowtimesSchedules) >
      controllers.MovieControllerService.LargeCityShowtimeThreshold
  ).body
  // The listing with every IMAX token stripped -- a city with no IMAX
  // screen, whose Filtry panel renders no IMAX checkbox at all.
  private lazy val noImaxHtml: String = views.html.repertoire(
    schedules.map(s => s.copy(showings = s.showings.map { case (day, cinemas) =>
      day -> cinemas.map(c => c.copy(showtimes = c.showtimes.map(t => t.copy(format = t.format.filterNot(_ == "IMAX")))))
    })),
    cinemas, pills, devMode = false, minifier = tools.Minify, pinnedToday = wiring.pinnedToday,
    oauthProviders = noOauth, renderedAt = now
  ).body
  // The facet listing (`/{city}/filmy?country=…|director=…|cast=…|genre=…`).
  // Same cards as `/`, but its own inline `applyFilters` — no day, cinema or
  // format axes, just the hidden-films set — so it needs its own coverage;
  // nothing else on the page-test side renders this template.
  private lazy val browseHtml: String = views.html.browse(
    schedules, "Filmy", minifier = tools.Minify, pinnedToday = wiring.pinnedToday, oauthProviders = noOauth
  ).body
  // The signed-in index — WHICH IS THE SAME HTML AS THE SIGNED-OUT ONE.
  // Nothing server-rendered names a visitor any more (that is what lets the
  // real listing carry an `s-maxage`), so "logged in" is not a render at all:
  // it is this page plus an `/api/me` that answers, which `hydrateAuth` turns
  // into the avatar menu. Served at `/li`, with a provider configured because
  // a deployment with none has nothing to sign in to and never asks — which
  // is also what keeps every OTHER fixture page here signed out.
  //
  // `/api/me` and `/api/me/state` below stand in for AuthController and
  // UserStateController, and let the boot reconcile (first-login union vs.
  // server-authoritative replace) be driven over CDP.
  private lazy val loggedInHtml: String = views.html.repertoire(
    schedules, cinemas, pills, devMode = false, minifier = tools.Minify, pinnedToday = wiring.pinnedToday,
    oauthProviders = Set("google"), renderedAt = now
  ).body
  private lazy val meJson =
    """{"displayName":"Tester","email":"tester@example.com","avatarUrl":null,"provider":"google"}"""
  // The global-corpus /debug page (not city-scoped) — a few corpus rows to
  // populate the main #t table under test.
  // Ratings are distinct so the "Ratings" column sorts by the COMBINED
  // weighted score (MovieRecord.weightedRating), like the main page does:
  //   Unresolved 0.0  <  Pending 6.0  <  Done 9.0.
  // "Done Film" tops it on Metacritic+RT alone with NO imdbRating — proving
  // the sort reads weightedRating, not the old raw-IMDb key (which was both
  // empty here AND never matched its header, so the column never sorted).
  private lazy val debugRows = Seq(
    StoredMovieRecord.synthesised("Pending Film",    Some(2024), MovieRecord(tmdbId = Some(TmdbId(1)), imdbRating = Some(6.0)), services.movies.SingleCountryNormalizer.titleNormalizer),
    StoredMovieRecord.synthesised("Unresolved Film", Some(2023), MovieRecord(), services.movies.SingleCountryNormalizer.titleNormalizer),
    StoredMovieRecord.synthesised("Done Film",       Some(2022), MovieRecord(tmdbId = Some(TmdbId(7)), metascore = Some(90), rottenTomatoes = Some(90)), services.movies.SingleCountryNormalizer.titleNormalizer),
  )
  private lazy val debugHtml: String = views.html.debugCorpus(controllers.DebugCorpusTable.of(debugRows, titleNormalizer, testsupport.RootUrls.siteUrls), titleNormalizer, current = models.Country.Poland).body
  // A purpose-built corpus row for the Cinemas-cell layout test: ONE venue
  // (CinemaCityWroclavia) listing the film under TWO titles → `cinemaData` =
  // 1 distinct cinema, `cinemaSlots` = 2 per-title slots, so `_debugRow`
  // renders the bracketed slot count `1 (2)`. Served on its own path so the
  // shared `/debug` corpus-count + sort tests (which assert exactly 3 rows)
  // stay untouched.
  private lazy val slotsRow = StoredMovieRecord.synthesised("Slots Film", Some(2024), MovieRecord(
    tmdbId = Some(TmdbId(99)),
    data = Map(
      CinemaShowing(CinemaCityWroclavia, "slots-film")     -> SourceData(title = Some("Slots Film")),
      CinemaShowing(CinemaCityWroclavia, "slots-film-org") -> SourceData(title = Some("Slots Film Org")))), services.movies.SingleCountryNormalizer.titleNormalizer)
  private lazy val slotsDebugHtml: String = views.html.debugCorpus(controllers.DebugCorpusTable.of(Seq(slotsRow), titleNormalizer, testsupport.RootUrls.siteUrls), titleNormalizer, current = models.Country.Poland).body
  private lazy val slotsRowId: String = slotsRow.id.value
  // The /debug/readmodel page: one film with one showtime, whose booking URL is
  // the marker the lazy-screenings test looks for — in the fetched fragment,
  // never in the page itself.
  private lazy val readModelFixture = services.readmodel.TestReadModel.store(Seq(("Readmodel Film", Some(2024),
    MovieRecord(data = Map(CinemaCityWroclavia -> SourceData(title = Some("Readmodel Film"),
      showtimes = Seq(Showtime(_root_.tools.SpecClock.PinnedDay.plusDays(2).atTime(18, 30), bookingUrl = Some("https://book.example/readmodel")))))))))
  private lazy val readModelHtml: String =
    views.html.debugReadModel(controllers.ReadModelDump.read(readModelFixture).get, models.Country.Poland, "the serving database").body
  private def readModelScreenings(id: String): String = readModelFixture.findCard(models.CardId(id)).answered
    .map(card => views.html.debugReadModelScreenings(id, card.screenings).body).getOrElse("")
  // Change-stream frames for the no-op-guard test, rendered by the SAME
  // `_debugRow` partial DebugStreamController ships. One re-asserts `slotsRow`
  // UNCHANGED (the common scrape-tick write, which bumps only `updatedAt`);
  // the other adds a SHOWTIME to an existing slot — a real change that leaves
  // the light data row byte-identical (same cinema count, same ids), so only
  // the details digest can tell the two apart.
  private lazy val slotsUnchangedFrame: String = views.html._debugRow(slotsRow, titleNormalizer, tools.SpecClock.latestTitleYear).body
  private lazy val slotsChangedFrame: String = views.html._debugRow(slotsRow.copy(record = slotsRow.record.copy(
    data = slotsRow.record.data.map { case (showing, source) =>
      showing -> source.copy(showtimes = Seq(
        Showtime(LocalDateTime.of(2026, 6, 8, 18, 30), bookingUrl = Some("https://example.test/book"))))
    })), titleNormalizer, tools.SpecClock.latestTitleYear).body
  // Pages are served under `/{city}/…` (production hard-cut). `onPath`
  // prepends the prefix, so strip it here, then match the in-city sub-path.
  def sub(p: String): String = p.stripPrefix(cityPrefix)
  // The fake of `UserStateController`'s per-country API: `GET/PUT/DELETE /api/me/pl/hidden-films(/:title)`
  // — the granular API `bootMergeFromServer`/`hideFilmOnServer`/`unhideFilmOnServer`/`clearHiddenFilmsOnServer` call —
  // and the legacy `PUT /api/me/state`'s language. A path-to-body map has no method awareness,
  // so this is `TestHttpServer`'s `dynamicRoute`. Deliberately STATIC, like `userStateJson`: always answers
  // `["Film A"]` regardless of what a PUT/DELETE claims, so the tests assert on LOCAL state plus which
  // URL/method a request hit, never on the fake server's own constancy.
  private val Bucket = "/api/me/pl/hidden-films"
  private val BucketTitle = (Bucket + "/(.+)").r
  private val FixtureEtag = "\"fixture-etag\""

  private def accountApi(exchange: HttpExchange): Boolean = {
    def writeJson(status: Int, body: String): Boolean =
      TestHttpServer.respond(exchange, status, body.getBytes(java.nio.charset.StandardCharsets.UTF_8), Some("application/json; charset=UTF-8"),
        Seq("ETag" -> FixtureEtag, "Last-Modified" -> "Tue, 19 May 2026 12:00:00 GMT"))
    (exchange.getRequestMethod, exchange.getRequestURI.getPath) match {
      // Honours `If-None-Match` like the real controller does: a client replaying the validator it was last handed gets a
      // bodiless 304 — which is what proves a reconcile that MUST see the body (the first one after a login, or one whose
      // local list mirrors another country) doesn't send it.
      case ("GET", Bucket) if Option(exchange.getRequestHeaders.getFirst("If-None-Match")).contains(FixtureEtag) =>
        TestHttpServer.respond(exchange, 304, Array.emptyByteArray, None, Seq("ETag" -> FixtureEtag))
      case ("GET", Bucket)                      => writeJson(200, """{"hiddenFilms":["Film A"]}""")
      case ("PUT", BucketTitle("Rejected"))     => writeJson(500, """{"error":"boom"}""")
      case ("PUT", BucketTitle(_))              => writeJson(200, """{"hiddenFilms":["Film A"]}""")
      case ("DELETE", BucketTitle(_) | Bucket)  => writeJson(200, """{"hiddenFilms":[]}""")
      // A language this server does not know — as an older pod answers a newer page's pick mid-rollout: refused for good,
      // as the real controller refuses it.
      case ("PUT", "/api/me/state") if new String(exchange.getRequestBody.readAllBytes(),
          java.nio.charset.StandardCharsets.UTF_8).contains("\"language\":\"it\"") =>
        writeJson(400, """{"error":"language must be one of pl, en, de, es, got it"}""")
      case _                                    => false
    }
  }


  /** Every page served at one exact path-plus-query, each rendered here, on the test thread, before the server starts: a first
   *  render on the server's handler thread would run the snapshot boot inside the first request. Pages are served under
   *  `/{city}/…` (production hard-cut); `onPath` prepends the prefix. */
  private lazy val exactPages: Map[String, String] = Map(
    cityPrefix + "/"                   -> indexHtml,
    cityPrefix + "/li"                 -> loggedInHtml,
    "/api/me"                          -> meJson,
    // The dev-only visual-tuning page — rendered with real fixture films so its slider panel (and the ± step buttons) can be
    // driven over CDP.
    cityPrefix + "/debug/tune"         -> views.html.tune(schedules.take(3)).body,
    // Isolated /movie renders: 12 cinemas on one date (the cinema-fold unfold button), two sibling-city links (the "W innych
    // miastach" popup) and a share card drawn.
    cityPrefix + "/movie-many"         -> manyCinemasHtml,
    cityPrefix + "/movie-other-cities" -> otherCitiesHtml,
    cityPrefix + "/movie-tags"         -> taggedFormatsHtml,
    cityPrefix + "/movie-share-card"   -> shareCardFilmHtml,
    // A large city's listing — crosses the instant-day-swap threshold.
    cityPrefix + "/many-showtimes"     -> manyShowtimesHtml,
    // A listing without a single IMAX showtime.
    cityPrefix + "/no-imax"            -> noImaxHtml,
    // The city-selection landing (no city prefix — there's no city yet), its grouped, two-level and German variants.
    "/landing"                         -> landingHtml,
    "/landing-grouped"                 -> groupedLandingHtml,
    "/landing-nested"                  -> nestedLandingHtml,
    "/landing-german"                  -> germanLandingHtml,
    // The global-corpus /debug page (no city prefix), and its single-row variant for the Cinemas-cell layout test.
    "/debug"                           -> debugHtml,
    "/debug-slots"                     -> slotsDebugHtml,
    "/debug/readmodel"                 -> readModelHtml)

  /** The pages whose path takes a tail, by the prefix of path-plus-query, each a function of the rest of the key. */
  private lazy val prefixPages: Seq[(String, String => String)] = Seq(
    // `/{city}/` accepts arbitrary query strings (e.g. `?date=tomorrow`) — the real Play routes do too, and the day-selector ↔ URL
    // tests need to boot the page with the parameter already in `location.search`.
    cityPrefix + "/?"                  -> (_ => indexHtml),
    // The page's own city-picker link (`goToCityPicker()`) goes to the bare `/?pick=city`, which this spec's index also stands for.
    "/?"                               -> (_ => indexHtml),
    cityPrefix + "/no-imax?"           -> (_ => noImaxHtml),
    cityPrefix + "/filmy"              -> (_ => browseHtml),
    cityPrefix + "/movie/"             -> renderFilm,
    // Every other country's picker pane, fetched by the landing once it is up.
    "/api/picker/"                     -> (rest => pickerFragments.body(rest.takeWhile(_ != '?')).fold("")(_.text)),
    // One film's screenings fetched on row expand, mirroring DebugReadModelController.debugReadModelScreenings.
    "/debug/readmodel/screenings?"     -> (query => readModelScreenings(URLDecoder.decode(query.split("id=", 2).lift(1).getOrElse("").takeWhile(_ != '&'), "UTF-8"))),
    // A corpus row's per-source breakdown, fetched lazily when its /debug table row is expanded (the heavy subtree is no
    // longer rendered inline); the `id` query param is the row's `_id`, mirroring DebugController.debugDetails.
    "/debug/details?"                  -> { query =>
      val id = URLDecoder.decode(query.split("id=", 2).lift(1).getOrElse(""), "UTF-8")
      (debugRows :+ slotsRow).find(r => r.id.value == id)
        .map(r => views.html.debugDetails(r.title, r.year, r.record, titleNormalizer, Map.empty[String, String], latestYear = tools.SpecClock.latestTitleYear, now = tools.SpecClock.Pinned.instant()).body)
        .getOrElse("")
    })

  /** Exact pages first, then `/api/me/state` (read per request: the reconcile tests change it), then the prefixes. */
  protected def servePages(): TestHttpServer = {
    val exact = exactPages
    val prefixed = prefixPages
    new TestHttpServer(
      exact
        .orElse { case "/api/me/state" => userStateJson.get() }
        .orElse(Function.unlift((key: String) => prefixed.collectFirst { case (prefix, page) if key.startsWith(prefix) => page(key.stripPrefix(prefix)) })),
      dynamicRoute = exchange => { recordPrefetch(exchange); accountApi(exchange) })
  }

  /** The in-page helper APIs this spec's tests call (`web/src/page/resources/`,
   *  see [[tools.PageScripts]]): pure definitions, installed in every tab before
   *  its body runs and again ahead of every document it loads after. */
  private val PageHelpers = Seq(
    "common/dom.js", "debug/corpus-table.js", "film/film-page.js", "layout/navbar.js", "listing/carousel.js",
    "listing/expiry.js", "listing/filtry.js", "listing/grid.js", "listing/posters.js", "listing/vectors.js",
    "user-state/user-state.js", "common/shared-scripts.js")

  /** Open `path` in a fresh tab with [[PageHelpers]] installed. */
  private def open(path: String)(body: CdpPage => Any): Unit = openPage(path, PageHelpers*)(body)

  /** Open `path`, an in-city sub-path ("/", "/movie/{slug}"); pages live under
   *  `/{city}/…`, so the city prefix is prepended. */
  private def onPath(path: String)(body: CdpPage => Any): Unit =
    open(cityPrefix + path)(body)

  /** Open the city-selection landing page (not city-scoped). Server-rendered
   *  Polish (the fixture's default deployment), and `i18n.js`'s boot no
   *  longer sniffs the browser's own locale, so the page stays in Polish
   *  with no forcing needed. */
  private def onLanding(body: CdpPage => Any): Unit =
    open("/landing")(body)

  /** Open the GROUPED city-selection landing — the US one, whose metros sit
   *  behind a state heading. */
  private def onGroupedLanding(body: CdpPage => Any): Unit =
    open("/landing-grouped")(body)

  /** Open the GERMAN city-selection landing — the one whose place names carry
   *  umlauts the search has to fold both ways. */
  private def onGermanLanding(body: CdpPage => Any): Unit =
    open("/landing-german")(body)

  /** Open the two-level city-selection landing — the UK one, whose places sit
   *  behind a county heading behind a nation heading. */
  private def onNestedLanding(body: CdpPage => Any): Unit =
    open("/landing-nested")(body)

  /** Open the global-corpus `/debug` page (not city-scoped). */
  private def onDebug(body: CdpPage => Any): Unit =
    open("/debug")(body)

  /** Open the single-row `/debug-slots` variant of the corpus table — the row
   *  carries real cinema slots, so it drives both the Cinemas-cell layout and the
   *  change-stream no-op guard without disturbing `/debug`'s three-row tests. */
  private def onDebugSlots(body: CdpPage => Any): Unit =
    open("/debug-slots")(body)

  /** Open the index as a signed-in visitor and WAIT FOR THE AVATAR TO ARRIVE.
   *
   *  The document itself is the anonymous one — it has to be, or no shared cache
   *  could hold it — so "signed in" only becomes true once `hydrateAuth` has been
   *  told so by `/api/me`. Every spec below that reaches for `#auth-menu`, the
   *  sign-out form or the server-state reconcile depends on that having landed,
   *  so the wait lives here rather than in each of them.
   *
   *  This is also the page that carries the hidden login pill the sign-out swap
   *  puts back, since hydration is what hid it. */
  private def onLoggedInIndex(body: CdpPage => Any): Unit =
    open(cityPrefix + "/li") { page =>
      page.waitFor("!!document.getElementById('auth-menu')")
      body(page)
    }

  // ── Server-state reconcile on boot (logged-in users) ─────────────────────
  //
  // Regression for "I un-hide a film / re-enable a cinema and it comes back on
  // the next page load". The old boot did a blind union of localStorage with
  // the server on EVERY page load, so a union could only ever add — removals
  // were resurrected from the server's stale copy. The fix makes the server
  // authoritative after the one-time first-login migration.

  /** Put the device back to "never synced" and wait for THIS document's boot to
   *  have reconciled — returning only once the write that boot makes is visible.
   *
   *  Both reconcile tests used to open by waiting for `serverStateSynced` to be
   *  '1', meaning "this document has reconciled". `localStorage` is per ORIGIN,
   *  not per tab, so it meant no such thing: measured at entry, the flag is
   *  ALREADY '1' in both — set by an earlier spec on the same origin, before
   *  either test's own `bootMergeFromServer` has run. The guard returned at once
   *  and the test went on against a boot still in flight, whose own
   *  `setHidden(…)` was then free to land on top of the write the
   *  test made next.
   *
   *  Wiping first makes both halves this document's own work: after the clear,
   *  "Film A" can only be in `hiddenFilms` because THIS boot fetched it.
   *
   *  Not claimed to be what CI tripped on — that was a timeout, addressed by the
   *  budgets these waits now carry, and neither 3x-core CPU load nor a 300ms
   *  delay injected into `/api/me/state` reproduced it locally. This closes the
   *  separate hole of a guard that did not wait for what it said it did.
   *
   *  The window that leaves — the previous document's own `/api/me/state`
   *  resolving between this clear and the reload committing, and its write
   *  satisfying a wait meant for the next boot — is shut by asking `performance`
   *  rather than localStorage. Resource entries are per-DOCUMENT and empty after
   *  a navigation, so they answer "did the boot now running fetch this?", which
   *  is the question; an origin-wide store cannot.
   *
   *  5s for the same reason the other waits here carry one: it spans a fresh
   *  document plus the chained fetches its boot makes. */
  // hiddenFilms moved off `/api/me/state` onto the granular, per-country
  // `/api/me/pl/hidden-films` — this fixture's city (Poznań) resolves to
  // country "pl" via `CURRENT_COUNTRY`. The synced flag is per-country too
  // (`hiddenFilmsSynced:pl`), replacing the old single `serverStateSynced`.
  private def awaitOwnReconcile(page: CdpPage): Unit = {
    clearLocalStorage(page)
    page.reload()
    // THIS document's own fetch, not merely a value some document wrote.
    // `performance` entries are per-document and start empty after a navigation,
    // so a `/api/me/pl/hidden-films` resource entry here is proof that the boot
    // now running went and asked — which localStorage, shared across every tab
    // on this origin, can never be. The two state reads then confirm the answer
    // landed.
    page.waitFor("__userState.requested('/api/me/pl/hidden-films') && __userState.synced('Film A')")
    // ...and its language reconcile: a read still out when the test picks pushes that pick once more (Main #2201).
    page.waitFor("__userState.stateReadsSettled()")
  }

  "server-state reconcile" should
    "drop a local-only hidden film once synced (server is authoritative)" in {
    onLoggedInIndex { page =>
      // First boot migrated from server = ["Film A"] and set the synced flag.
      awaitOwnReconcile(page)
      // Mimic a device still carrying a stale local-only entry the server never
      // had, with the sync flag already set. A blind union would keep "Film B"
      // forever; an authoritative reconcile must drop it on the next load.
      // Such drift comes from a write that never reached the server, and a
      // failed write forgets this country's validators (so the reconcile is
      // not answered with a 304 that would keep the drift) — mimic that too.
      page.eval("setHidden(['Film A','Film B']); localStorage.removeItem('hiddenFilmsEtag:pl')")
      page.reload()
      // `Film A` comes from the server, so this is the same round-trip again.
      page.waitFor("getHidden().indexOf('Film B') === -1 && getHidden().indexOf('Film A') !== -1")
      val hidden = page.evalString("JSON.stringify(getHidden())")
      hidden should include ("Film A")
      hidden should not include "Film B"
    }
  }

  it should "union local picks with the server on the first reconcile after login" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      // Re-arm migration as a fresh login would, plus an anonymous local pick.
      page.eval("localStorage.removeItem('hiddenFilmsSynced:pl')")
      page.eval("setHidden(['Local Z'])")
      page.reload()
      // WAIT FOR BOTH HALVES OF THE UNION, not just the local one. The old
      // condition asked for the synced flag and `Local Z` — the value this
      // device already had, true the instant the page reloads — and then
      // asserted on `Film A`, which arrives with the server fetch. So the wait
      // could fall through before the half being asserted existed, and CI read
      // `["Local Z"]` on a boot that was merely unfinished. The sibling test
      // above has always waited on its server-side value; this one did not.
      // 5s, not the 2s default: the condition now includes `Film A`, which only
      // exists once the SERVER fetch has landed, so this wait spans a network
      // round-trip rather than a local read. It timed out on CI's slower runner
      // across several unrelated commits on 2026-09-05 while passing locally —
      // the condition was already right, the budget was not. Matches the 5s the
      // sibling waits in this file already use for post-login server state.
      page.waitFor("__userState.synced('Local Z') && __userState.synced('Film A')")
      val hidden = page.evalString("JSON.stringify(getHidden())")
      hidden should include ("Film A")  // pulled from the server
      hidden should include ("Local Z") // migrated up from this device
    }
  }

  // Re-login regression: the synced flag was cleared on the anonymous page,
  // but the validators from the PREVIOUS login were still cached, so the next
  // login's reconcile sent them, got a 304, and returned before the union —
  // the anonymous picks never reached the account. The union test above now
  // covers exactly that (the fixture 304s a replayed validator); this one
  // pins the other half: a reconcile after an anonymous page carries no
  // validator at all.
  it should "not replay a cached validator on the first reconcile after a login" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      page.evalString("String(localStorage.getItem('hiddenFilmsEtag:pl'))") shouldBe "\"fixture-etag\""
      page.eval("localStorage.removeItem('hiddenFilmsSynced:pl')")
      page.eval("setHidden(['Local Z'])")
      page.reload()
      page.waitFor("__userState.synced('Film A')")
      page.evalString("JSON.stringify(getHidden())") should include ("Local Z")
    }
  }

  it should "forget this country's validators when a write fails to reach the server" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      page.evalString("String(localStorage.getItem('hiddenFilmsEtag:pl'))") shouldBe "\"fixture-etag\""
      page.eval("hideFilmOnServer('Rejected')")
      page.waitFor("localStorage.getItem('hiddenFilmsEtag:pl') === null")
    }
  }

  // Cross-country regression. showtimes.cc serves /uk, /de, /us and /es from
  // one origin, and the local list used to be ONE per origin while the server
  // keeps one per country: coming back to a country whose validators were
  // cached, the reconcile 304'd and kept the list the OTHER country had just
  // written locally; arriving at a country for the first time, it unioned the
  // other country's list and PUT every title of it into this one's. The local
  // lists are per country now (`hiddenFilms:<cc>`); /uk's is simulated here.
  it should "not show, trust or union another country's local list" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)  // pl synced, pl validators cached
      page.eval("setHidden(['UK Film'], 'uk')")
      page.reload()
      page.waitFor("getHidden().indexOf('Film A') !== -1")
      page.evalString("JSON.stringify(getHidden())") should not include "UK Film"
    }
  }

  it should "not push another country's hidden films into this country on its first reconcile" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      page.eval("localStorage.removeItem('hiddenFilmsSynced:pl')")
      page.eval("setHidden(['UK Film'], 'uk')")
      page.reload()
      page.waitFor("__userState.synced('Film A')")
      awaitHiddenFilmsWrites(page)
      page.evalBool("__userState.requested('/api/me/pl/hidden-films/UK%20Film')") shouldBe false
      page.evalString("JSON.stringify(getHidden())") should not include "UK Film"
    }
  }

  // The single per-origin list earlier builds kept moves into the bucket of the
  // country its marker named, or this page's when it named none — never into
  // another country's.
  it should "move the old single hidden list into the bucket of the country it belonged to" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      page.eval("localStorage.setItem('hiddenFilms', JSON.stringify(['UK Film'])); localStorage.setItem('hiddenFilmsCountry', 'uk')")
      page.evalString("JSON.stringify(getHidden())") shouldBe "[]"
      page.evalString("JSON.stringify(getHidden('uk'))") shouldBe """["UK Film"]"""
      page.eval("localStorage.setItem('hiddenFilms', JSON.stringify(['Mine']))")
      page.evalString("JSON.stringify(getHidden())") shouldBe """["Mine"]"""
      page.evalString("String(localStorage.getItem('hiddenFilms')) + String(localStorage.getItem('hiddenFilmsCountry'))") shouldBe "nullnull"
      clearLocalStorage(page)
    }
  }

  // Upgrade regression. Before the per-country lists, a synced country's
  // validators were only replayed while the one per-origin list mirrored THAT
  // country — they vouched for a list the upgrade then moved elsewhere. Here the
  // old list mirrored /uk, so pl's bucket starts empty while pl's validators
  // still describe the server's ["Film A"]: a 304 kept the empty bucket.
  it should "not let a pre-upgrade validator 304 an emptied bucket" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)  // pl synced, pl validators cached
      page.eval("localStorage.removeItem('hiddenFilms:pl')")
      page.eval("localStorage.setItem('hiddenFilms', JSON.stringify(['UK Film'])); localStorage.setItem('hiddenFilmsCountry', 'uk')")
      page.reload()
      page.waitFor("__userState.requested('/api/me/pl/hidden-films')")
      page.waitFor("getHidden().indexOf('Film A') !== -1")
      page.evalString("JSON.stringify(getHidden('uk'))") shouldBe """["UK Film"]"""
    }
  }

  // Logout regression. Signing out renders an anonymous page, which re-arms
  // the first-login migration. The local lists stay, and with one list per
  // origin the next sign-in took the last account's /uk titles for "this
  // device's own picks" and unioned (and PUT) them into another country: UK
  // and US share English titles, so hiding "Dune" in the UK hid it in the US.
  // Simulated as a /uk list, then an anonymous page, then a sign-in here (pl).
  it should "not carry the last account's other-country hides into this country across a logout" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      page.eval("setHidden(['UK Film'], 'uk')")
      page.navigate(baseUrl + cityPrefix + "/")          // signed out: the anonymous boot runs
      page.waitFor("localStorage.getItem('hiddenFilmsSynced:pl') === null")
      page.navigate(baseUrl + cityPrefix + "/li")        // signed back in, on pl
      page.waitFor("__userState.synced('Film A')")
      awaitHiddenFilmsWrites(page)
      page.evalBool("__userState.requested('/api/me/pl/hidden-films/UK%20Film')") shouldBe false
      page.evalString("JSON.stringify(getHidden())") should not include "UK Film"
    }
  }

  // A hide that never reached the server (offline, 5xx) must not vanish at the
  // next reconcile: forgetting the validators makes that reconcile take the
  // server's list, which does not have it. It stays hidden and is sent again.
  it should "keep, and resend, a hide whose write failed across the next reconcile" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      page.eval("setHidden(getHidden().concat(['Rejected'])); hideFilmOnServer('Rejected')")
      page.waitFor("localStorage.getItem('hiddenFilmsEtag:pl') === null")
      page.reload()
      page.waitFor("__userState.requestedMatching('/api/me/pl/hidden-films$') && getHidden().indexOf('Film A') !== -1")
      page.evalString("JSON.stringify(getHidden())") should include ("Rejected")
      page.waitFor("__userState.requested('/api/me/pl/hidden-films/Rejected')")
    }
  }

  /** Answer this page's hidden-films writes with `status`, write `title`, and
   *  return the pending queue it leaves. */
  private def pendingAfterWriteAnswered(page: CdpPage, status: Int, title: String): String =
    try {
      page.eval(s"__userState.writeAnswered($status, '$title')")
      page.waitFor("__userState.written === true")
      page.evalString("String(localStorage.getItem('hiddenFilmsPending:pl'))")
    } finally page.eval("__userState.restore(); localStorage.removeItem('hiddenFilmsPending:pl')")

  // Only the controller's own refusals (400 over-long title or unknown country,
  // 413 full bucket) are for good. A 403 is as likely a Cloudflare challenge in
  // front of the app, and dropping the hide on one lost it for the account
  // (f3fb9230e). Every status is the retry-classification table's row: a
  // permanent one drops the hide, anything else keeps it owed.
  it should "drop or keep a hide exactly as the retry-classification table says, status by status" in {
    val rows = RetryClassificationTable.load.rowsFor("user-state:hidden-films-write")
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      rows.foreach { row =>
        val title = s"Answered ${row.status.get}"
        withClue(s"$row: ") {
          pendingAfterWriteAnswered(page, row.status.get, title).contains(title) shouldBe
            (row.verdict != RetryClassificationTable.Verdict.Permanent)
        }
      }
    }
  }

  // A stateful `/api/me/pl/hidden-films` server installed in the page, over
  // `fetch` (`__userState.serveHiddenFilms`): the fixture's is static (it never
  // records a write), so a reconcile that re-asks after an edit could only be
  // driven through it by a 304. With `holdFirstGet` the first GET is held until
  // `__userState.releaseGet()`.
  private def withHiddenFilmsServer(page: CdpPage, serverList: Seq[String], holdFirstGet: Boolean)(body: => Any): Unit =
    try {
      page.eval(s"__userState.serveHiddenFilms(${Json.toJson(serverList)}, $holdFirstGet)")
      body
    } finally page.eval("__userState.restore()")

  /** [[withHiddenFilmsServer]] holding its first GET, with a `bootMergeFromServer`
   *  started behind it (`__userState.reconciled` once it is done). */
  private def reconcileAgainstHeldServer(page: CdpPage, serverList: Seq[String])(body: => Any): Unit =
    withHiddenFilmsServer(page, serverList, holdFirstGet = true) {
      page.eval("__userState.reconcile()")
      page.waitFor("typeof __userState.releaseGet === 'function'")
      body
    }

  /** Hide `title` locally and on the server while the held reconcile's fetch is
   *  out, then let the fetch answer and wait for the reconcile to finish. */
  private def hideDuringHeldFetch(page: CdpPage, title: String): Unit = {
    page.eval(s"setHidden(getHidden().concat(['$title'])); hideFilmOnServer('$title'); 0")
    page.waitFor(s"__userState.server.list.indexOf('$title') !== -1")
    page.eval("__userState.releaseGet()")
    page.waitFor("__userState.reconciled === true")
  }

  // A hide made while a reconcile's fetch is out: the answer predates the hide's
  // write, and replacing the local list with it took the film back off the
  // screen (the write itself still landed, so the NEXT load showed it hidden
  // again).
  it should "keep a hide made while the reconcile's fetch is out" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      reconcileAgainstHeldServer(page, Seq("Film A")) {
        hideDuringHeldFetch(page, "Made Meanwhile")
        page.evalString("JSON.stringify(getHidden())") should include ("Made Meanwhile")
      }
    }
  }

  // The same race when the fetch went out because ANOTHER device had changed the
  // list: the hide's write lands and hands back validators for the server's new
  // list, so a conditional re-ask answered 304 — and this device never took the
  // other device's change, then or on any later load its own writes validated.
  it should "take another device's change when a hide made during the reconcile's fetch forces a re-ask" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      reconcileAgainstHeldServer(page, Seq("Film A", "Other Device")) {
        hideDuringHeldFetch(page, "Made Meanwhile")
        val hidden = page.evalString("JSON.stringify(getHidden())")
        hidden should include ("Made Meanwhile")
        hidden should include ("Other Device")
      }
    }
  }

  // A write's answer carries validators for the server's WHOLE list. Stored when
  // another device had changed that list since this page last asked, they made
  // every later reconcile 304 onto the local list, so the other device's hide
  // never showed here — until the list next changed somewhere else.
  it should "not keep a write's validators when its answer is not the local list" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      withHiddenFilmsServer(page, Seq("Film A", "Other Device"), holdFirstGet = false) {
        page.eval("setHidden(getHidden().concat(['Mine'])); __userState.write('Mine')")
        page.waitFor("__userState.written === true")
        page.eval("__userState.reconcile()")
        page.waitFor("__userState.reconciled === true")
        page.evalString("JSON.stringify(getHidden())") should include ("Other Device")
      }
    }
  }

  // ── hiddenFilms writes are immediate, per-title, no debounce ─────────────
  //
  // Regression for the granular-API migration: the old bulk PUT batched a
  // burst of toggles into one 400ms-debounced request. The new per-title
  // endpoint has nothing to batch — hideFilmOnServer/unhideFilmOnServer/
  // clearHiddenFilmsOnServer fire as soon as they're called.

  it should "PUT to the per-title endpoint immediately on hide — well under the old 400ms debounce" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      page.eval("hideFilmOnServer('New Hide')")
      // 150ms: comfortably under the retired 400ms debounce window, so this
      // only passes if the request fires immediately rather than waiting.
      page.waitFor("__userState.requested('/api/me/pl/hidden-films/New%20Hide')", timeoutMs = 150)
    }
  }

  it should "hit the bare bucket URL (no trailing /title) on clear-all" in {
    onLoggedInIndex { page =>
      // awaitOwnReconcile's own boot GET already hits this exact bucket URL, so
      // isolating clearHiddenFilmsOnServer's OWN request needs a before/after
      // count, not mere presence — same shape as the disabledCinemas "never
      // PUT" test above.
      awaitOwnReconcile(page)
      def bucketHits(): Int = page.evalInt("__userState.requestsEndingWith('/api/me/pl/hidden-films')")
      val before = bucketHits()
      page.eval("clearHiddenFilmsOnServer()")
      awaitHiddenFilmsWrites(page)
      bucketHits() shouldBe (before + 1)
    }
  }

  // ── disabledCinemas is device-local — the server never sees it ──────────
  //
  // Regression for the cinema-sync retirement: disabledCinemas used to travel
  // both directions alongside hiddenFilms in exactly the code above (the same
  // PUT body, the same boot reconcile). It's now local-only, in every
  // direction — these two tests are the negative-space of the pair above.

  it should "never PUT to the server when only disabledCinemas changes" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      // `awaitOwnReconcile` lands on the FIRST (union) reconcile. Reload once
      // more to land on the "already synced" branch, which pushes nothing of
      // its own for hiddenFilms.
      page.reload()
      page.waitFor("__userState.synced('Film A')")
      // `reconcileLanguage()` (shared.js) fires its OWN GET to `/api/me/state`
      // on every logged-in boot — unconditionally, and unawaited alongside
      // `bootMergeFromServer()` in the same `hydrateAuth().then(...)` block —
      // so it is NOT guaranteed to have landed by the time the hiddenFilms
      // wait above resolves; the two reconciles race each other's own
      // fetches independently. Without waiting for it here too, that GET
      // (same URL, not a PUT, but indistinguishable from one by name alone
      // in `performance`'s resource entries) could land AFTER `before` is
      // captured below, flipping `after` — the intermittent CI failure this
      // test actually hit ("[1]" was not equal to "[0]"), not a real extra
      // PUT. Waiting for it explicitly turns that race into a fixed point.
      page.waitFor("__userState.requested('/api/me/state')")
      val before = page.evalInt("__userState.requests('/api/me/state')")
      page.eval("setDisabledCinemas(['Local Only Cinema'])")
      // Past the 400ms debounce a hiddenFilms write would have used — long
      // enough that a PUT, if one fired, would already be a resource entry.
      Thread.sleep(700)
      val after = page.evalInt("__userState.requests('/api/me/state')")
      after shouldBe before
    }
  }

  it should "never adopt the server's disabledCinemas — on the union reconcile or the authoritative one" in {
    onLoggedInIndex { page =>
      // First reconcile is the UNION phase — still must not touch disabledCinemas.
      awaitOwnReconcile(page)
      page.eval("setDisabledCinemas(['Device Pick'])")
      page.evalString("JSON.stringify(getDisabledCinemas())") should include ("Device Pick")
      page.evalString("JSON.stringify(getDisabledCinemas())") should not include "Server-Only Cinema"

      // Second reconcile is the AUTHORITATIVE-REPLACE phase for hiddenFilms —
      // confirm disabledCinemas still isn't touched even there.
      page.reload()
      page.waitFor("__userState.synced('Film A')")
      val disabled = page.evalString("JSON.stringify(getDisabledCinemas())")
      disabled should include ("Device Pick")
      disabled should not include "Server-Only Cinema"
    }
  }

  // Language sync is deliberately NOT gated by the per-country hiddenFilms
  // migration flags the tests above exercise — see `shared.js`'s
  // `reconcileLanguage` comment for why a scalar pick skips that two-phase
  // dance (and runs as its own fetch, independent of the hiddenFilms
  // reconcile). Tested separately here so a change to one never masks a
  // regression in the other.

  it should "restore the account's explicit language pick on login" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)  // this device has no explicit pick yet (fixture's language: null)
      userStateJson.set("""{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":"de"}""")
      try {
        page.reload()
        page.waitFor(
          "document.documentElement.lang === 'de' && localStorage.getItem('kinowo_lang') === 'de'")
      } finally {
        // Both halves: the fixture (read by whatever boots next) AND the pick
        // this test itself landed in `kinowo_lang` — `localStorage` is per
        // ORIGIN, not per test, so leaving 'de' there would silently switch
        // every later test on this origin (landing page pickers, etc.) into
        // German. See this file's other notes on that exact class of leak.
        userStateJson.set("""{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":null}""")
        page.eval("localStorage.removeItem('kinowo_lang')")
      }
    }
  }

  // Storage blocked (Safari private mode, site data refused): the account's pick cannot be stored, but the page
  // still takes it, instead of staying in the wrong language.
  it should "apply the account's language when storage is blocked, storing nothing" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      userStateJson.set("""{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":"de"}""")
      try {
        page.send("Page.addScriptToEvaluateOnNewDocument", play.api.libs.json.Json.obj("source" ->
          """const realGet = Storage.prototype.getItem;
            |window.__realStored = key => realGet.call(window.localStorage, key);
            |Storage.prototype.getItem = function () { throw new DOMException('blocked', 'SecurityError'); };
            |Storage.prototype.setItem = function () { throw new DOMException('blocked', 'SecurityError'); };
            |""".stripMargin))
        page.reload()
        page.waitFor("document.documentElement.lang === 'de'")
        page.evalString("String(window.__realStored('kinowo_lang'))") shouldBe "null"
      } finally {
        userStateJson.set("""{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":null}""")
      }
    }
  }

  // A pick the server refuses for good (400) can never land: kept pending, it
  // was re-pushed on every load and the account's own pick never came back.
  it should "drop a pending pick the server refuses for good, and take the account's" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      userStateJson.set("""{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":"de"}""")
      try {
        page.eval("localStorage.setItem('kinowo_lang', 'it'); localStorage.setItem('kinowo_lang_pending', 'it')")
        page.reload()
        page.waitFor(
          "localStorage.getItem('kinowo_lang_pending') === null && localStorage.getItem('kinowo_lang') === 'de'")
      } finally {
        userStateJson.set("""{"hiddenFilms":["Film A"],"disabledCinemas":["Server-Only Cinema"],"language":null}""")
        page.eval("localStorage.removeItem('kinowo_lang'); localStorage.removeItem('kinowo_lang_pending')")
      }
    }
  }

  // Only a 400 (the controller's answer to a language it does not know) is
  // for good. A 403 is as likely a Cloudflare challenge in front of the app as
  // anything the app said, and dropping the pick on one lost it for good
  // (78a6c72a2). Every status is the retry-classification table's row: a
  // permanent one stops owing the pick, anything else keeps it pending.
  for row <- RetryClassificationTable.load.rowsFor("user-state:language-push") do {
    it should s"settle a language push as the retry-classification table says: $row" in {
      onLoggedInIndex { page =>
        awaitOwnReconcile(page)
        try {
          page.eval(s"__userState.answerLanguagePush(${row.status.get})")
          page.eval("onLanguageChange('es')")
          page.waitFor("__userState.pushHandled === true")
          val pending = page.eval("localStorage.getItem('kinowo_lang_pending')").asOpt[String]
          pending shouldBe (if row.verdict == RetryClassificationTable.Verdict.Permanent then None else Some("es"))
        } finally {
          page.eval("__userState.restore(); localStorage.removeItem('kinowo_lang'); localStorage.removeItem('kinowo_lang_pending')")
        }
      }
    }
  }

  // The decisions the sync reads, apart from the requests that carry them out: values in, a verdict out.
  it should "decide the account-sync verdicts from plain values" in {
    onLoggedInIndex { page =>
      def verdict(call: String): String = page.evalString(s"JSON.stringify($call)")
      // A finished language push: landed, refused for good (400 only), or still owed, and always owed when a newer pick is pending.
      verdict("languagePushOutcome({ok: true, status: 200}, 'es', 'es')") shouldBe "\"landed\""
      verdict("languagePushOutcome({ok: true, status: 200}, 'de', 'es')") shouldBe "\"owed\""
      verdict("languagePushOutcome({ok: false, status: 400}, 'es', 'es')") shouldBe "\"refused\""
      verdict("languagePushOutcome({ok: false, status: 400}, 'de', 'es')") shouldBe "\"owed\""
      verdict("languagePushOutcome({ok: false, status: 403}, 'es', 'es')") shouldBe "\"owed\""
      verdict("languagePushOutcome({ok: false, status: 503}, 'es', 'es')") shouldBe "\"owed\""
      // The account's pick against this device's own: every case of language-settlement.json, which iOS and Android
      // read too, so the three clients settle alike.
      for settle <- (vectorFile("language-settlement.json") \ "cases").as[Seq[JsObject]] do {
        val arguments = Seq("account", "local", "adoptOnly", "pending").map(field => Json.stringify(settle(field))).mkString(", ")
        withClue((settle \ "why").as[String]) {
          verdict(s"languageSettlement($arguments)") shouldBe Json.stringify(settle("settlement"))
        }
      }
      // `/api/me`: a 401 answers "signed out", an error answers nothing.
      verdict("meAnswer({ok: true, status: 200})") shouldBe "\"signedIn\""
      verdict("meAnswer({ok: false, status: 401})") shouldBe "\"signedOut\""
      verdict("meAnswer({ok: false, status: 502})") shouldBe "\"unanswered\""
      // A write owed to the account (a hidden film, a language pick): sent when signed in, owed when the session could
      // not be confirmed, else dropped.
      verdict("accountWriteRoute(true, false)") shouldBe "\"send\""
      verdict("accountWriteRoute(false, true)") shouldBe "\"owe\""
      verdict("accountWriteRoute(false, false)") shouldBe "\"drop\""
      // The anonymous nag: due once a day has passed since it was last shown, and when it never was.
      verdict("anonymousNagDue(null, 1766000000000)") shouldBe "true"
      verdict("anonymousNagDue('1000', 1000 + 86400000 - 1)") shouldBe "false"
      verdict("anonymousNagDue('1000', 1000 + 86400000)") shouldBe "true"
      // A finished hidden-films write: landed, refused for good (400, 413), else owed.
      verdict("hiddenFilmsWriteOutcome({ok: true, status: 200})") shouldBe "\"landed\""
      verdict("hiddenFilmsWriteOutcome({ok: false, status: 400})") shouldBe "\"refused\""
      verdict("hiddenFilmsWriteOutcome({ok: false, status: 413})") shouldBe "\"refused\""
      verdict("hiddenFilmsWriteOutcome({ok: false, status: 403})") shouldBe "\"owed\""
      verdict("hiddenFilmsWriteOutcome({ok: false, status: 503})") shouldBe "\"owed\""
      // The writes still owed once one settled: its own op replaces the title's earlier one; a clear replaces them all.
      verdict("pendingAfterWrite([['PUT', 'A'], ['PUT', 'B']], 'DELETE', 'A', true)") shouldBe """[["PUT","B"],["DELETE","A"]]"""
      verdict("pendingAfterWrite([['PUT', 'A'], ['PUT', 'B']], 'PUT', 'A', false)") shouldBe """[["PUT","B"]]"""
      verdict("pendingAfterWrite([['PUT', 'A']], 'DELETE', null, true)") shouldBe """[["DELETE",null]]"""
      verdict("pendingAfterWrite([['PUT', 'A']], 'DELETE', null, false)") shouldBe "[]"
      // A reconcile's request: conditional only once synced, by the ETag before the Last-Modified.
      verdict("hiddenFilmsReadHeaders(true, 'e1', 'lm')") shouldBe """{"Accept":"application/json"}"""
      verdict("hiddenFilmsReadHeaders(false, 'e1', 'lm')") shouldBe """{"Accept":"application/json","If-None-Match":"e1"}"""
      verdict("hiddenFilmsReadHeaders(false, null, 'lm')") shouldBe """{"Accept":"application/json","If-Modified-Since":"lm"}"""
      verdict("hiddenFilmsReadHeaders(false, null, null)") shouldBe """{"Accept":"application/json"}"""
      // A fetched answer: unchanged (a 304), asked again when edited while it was out, else merged.
      verdict("hiddenFilmsAnswerUse(null, 1, 1)") shouldBe "\"unchanged\""
      verdict("hiddenFilmsAnswerUse({hiddenFilms: []}, 1, 2)") shouldBe "\"askAgain\""
      verdict("hiddenFilmsAnswerUse({hiddenFilms: []}, 1, 1)") shouldBe "\"merge\""
      // A sync's list: a first sync unions local and server and migrates the local-only titles up; later the server's
      // list replaces local; the owed writes are played over either.
      verdict("hiddenFilmsMerge(['B', 'L'], ['B', 'S'], [], true)") shouldBe """{"list":["B","L","S"],"localOnly":["L"]}"""
      verdict("hiddenFilmsMerge(['B', 'L'], ['B', 'S'], [], false)") shouldBe """{"list":["B","S"],"localOnly":[]}"""
      verdict("hiddenFilmsMerge(['L'], ['S'], [['DELETE', 'S'], ['PUT', 'P']], false)") shouldBe """{"list":["P"],"localOnly":[]}"""
      verdict("hiddenFilmsMerge([], undefined, [], false)") shouldBe """{"list":[],"localOnly":[]}"""
      verdict("hiddenFilmsMerge(['L'], ['S'], [['DELETE', null]], true)") shouldBe """{"list":[],"localOnly":[]}"""
      // The legacy single list belongs to the country its marker names, when that is a country code, else this page's.
      verdict("legacyHiddenFilmsOwner('de', 'uk')") shouldBe "\"de\""
      verdict("legacyHiddenFilmsOwner(null, 'uk')") shouldBe "\"uk\""
      verdict("legacyHiddenFilmsOwner('garbage', 'uk')") shouldBe "\"uk\""
      verdict("hiddenFilmsUnion(['A', 'B'], ['B', 'C'])") shouldBe """["A","B","C"]"""
      verdict("hiddenFilmsUnion(['A'], {not: 'a list'})") shouldBe """["A"]"""
      // Validators vouch only for exactly the local list with no write still owed.
      verdict("hiddenFilmsValidatorsVouch(['A', 'B'], ['B', 'A'], 0)") shouldBe "true"
      verdict("hiddenFilmsValidatorsVouch(['A'], ['A', 'B'], 0)") shouldBe "false"
      verdict("hiddenFilmsValidatorsVouch(['A', 'C'], ['A', 'B'], 0)") shouldBe "false"
      verdict("hiddenFilmsValidatorsVouch(['A'], ['A'], 1)") shouldBe "false"
      verdict("hiddenFilmsValidatorsVouch(null, [], 0)") shouldBe "false"
      // The stored pick applied at boot: only a pick other than the deployment's own that the page carries a pack for.
      verdict("storedPickToApply(null)") shouldBe "null"
      verdict("storedPickToApply(DEFAULT_LANG)") shouldBe "null"
      val other = page.evalString("Object.keys(I18N_PACKS).find(code => code !== DEFAULT_LANG)")
      verdict(s"storedPickToApply('$other')") shouldBe s"\"$other\""
      verdict("storedPickToApply('xx-no-pack')") shouldBe "null"
      // The boot reconcile: wait when who is looking is unknown, forget when anonymous, else sync.
      verdict("hiddenFilmsBootRoute(true, false)") shouldBe "\"wait\""
      verdict("hiddenFilmsBootRoute(false, false)") shouldBe "\"forget\""
      verdict("hiddenFilmsBootRoute(false, true)") shouldBe "\"sync\""
    }
  }

  // The day change's, the cinema filter's, the swipe hint's and the date labels' decisions, apart from the DOM and
  // the storage that carry them out: values in, a verdict out.
  it should "decide the day change, cinema filter, swipe hint and date verdicts from plain values" in {
    onLoggedInIndex { page =>
      def verdict(call: String): String = page.evalString(s"JSON.stringify($call)")
      val ring = "['d1', 'd2', 'd3', 'd4']"
      def plan(applied: String, animating: Boolean, select: String, instant: Boolean, target: String, dir: String = "undefined") =
        verdict(s"dayChangePlan({appliedDay: '$applied', animating: $animating, selectValue: '$select', instant: $instant, ring: $ring}, '$target', $dir)")
      // The day on screen with nothing in flight: nothing to do, or the select put back on it; neither retires the hint.
      plan("d1", animating = false, "d1", instant = false, "d1") shouldBe """{"kind":"already","retireHint":false}"""
      plan("d1", animating = false, "d2", instant = false, "d1") shouldBe """{"kind":"resync","retireHint":false}"""
      // Otherwise the hint retires: an instant page commits in place, a running slide queues, an idle one slides.
      plan("d1", animating = false, "d2", instant = true, "d2") shouldBe """{"kind":"commit","retireHint":true}"""
      plan("d1", animating = true, "d1", instant = false, "d1") shouldBe """{"kind":"queue","retireHint":true}"""
      plan("d1", animating = true, "d1", instant = false, "d3") shouldBe """{"kind":"queue","retireHint":true}"""
      plan("d1", animating = false, "d2", instant = false, "d2") shouldBe """{"kind":"slide","dir":1,"retireHint":true}"""
      plan("d1", animating = false, "d2", instant = false, "d2", "-1") shouldBe """{"kind":"slide","dir":-1,"retireHint":true}"""
      // A day outside the ring has no direction: commit it in place.
      plan("d1", animating = false, "d2", instant = false, "elsewhere") shouldBe """{"kind":"commit","retireHint":true}"""
      // The shorter way round the ring: a tie goes forward, a day outside it has none.
      verdict(s"shorterWayRound($ring, 'd1', 'd2')") shouldBe "1"
      verdict(s"shorterWayRound($ring, 'd1', 'd4')") shouldBe "-1"
      verdict(s"shorterWayRound($ring, 'd1', 'd3')") shouldBe "1"
      verdict(s"shorterWayRound($ring, 'nope', 'd3')") shouldBe "null"
      // The first-run swipe hint: a touch device, on the listing, not retired, not yet shown today.
      verdict("swipeHintDue(true, true, null, null, '2026-12-19')") shouldBe "true"
      verdict("swipeHintDue(true, true, null, '2026-12-18', '2026-12-19')") shouldBe "true"
      verdict("swipeHintDue(false, true, null, null, '2026-12-19')") shouldBe "false"
      verdict("swipeHintDue(true, false, null, null, '2026-12-19')") shouldBe "false"
      verdict("swipeHintDue(true, true, '1', null, '2026-12-19')") shouldBe "false"
      verdict("swipeHintDue(true, true, null, '2026-12-19', '2026-12-19')") shouldBe "false"
      // The disabled list after a switch: on drops, off adds once; an area and this city's whole set alike.
      verdict("withCinemaSwitched(['A', 'B'], 'A', true)") shouldBe """["B"]"""
      verdict("withCinemaSwitched(['B'], 'A', false)") shouldBe """["B","A"]"""
      verdict("withCinemaSwitched(['A', 'B'], 'A', false)") shouldBe """["A","B"]"""
      verdict("withAreaSwitched(['A', 'X'], {cinemas: ['A', 'B']}, true)") shouldBe """["X"]"""
      verdict("withAreaSwitched(['A', 'X'], {cinemas: ['A', 'B']}, false)") shouldBe """["X","A","B"]"""
      val here = page.evalString("ALL_CINEMAS[0]")
      verdict(s"withCityCinemasSwitched(['Elsewhere', '$here'], true)") shouldBe """["Elsewhere"]"""
      verdict("withCityCinemasSwitched(['Elsewhere'], false)") shouldBe page.evalString("JSON.stringify(['Elsewhere'].concat(ALL_CINEMAS))")
      // The funnel lights only where the picker is rendered and a cinema of THIS city is off.
      verdict(s"narrowsListing(true, ['$here'])") shouldBe "true"
      verdict("narrowsListing(true, ['Elsewhere'])") shouldBe "false"
      verdict(s"narrowsListing(false, ['$here'])") shouldBe "false"
      // The first-visit area picker asks in a split city that has not been asked yet.
      verdict("shouldAskAreas([{slug: 'a'}], null)") shouldBe "true"
      verdict("shouldAskAreas([{slug: 'a'}], '1')") shouldBe "false"
      verdict("shouldAskAreas([], null)") shouldBe "false"
      // The empty state: hidden while films show; the plain message; out-of-season venues when they are all that is left.
      try {
        page.eval("window.CINEMA_SEASONS = {[ALL_CINEMAS[0]]: {opens: 5, closes: 9, offSeason: true}}")
        verdict("emptyStateView(3, [])") shouldBe """{"kind":"hidden"}"""
        verdict("emptyStateView(0, [])") shouldBe """{"kind":"empty"}"""
        // Every cinema but the first is switched off, and the one left is out of season.
        val view = verdict("emptyStateView(0, ALL_CINEMAS.slice(1))")
        view should include (""""kind":"outOfSeason"""")
        view should include (""""season":{"opens":5,"closes":9,"offSeason":true}""")
      } finally page.eval("delete window.CINEMA_SEASONS")
      // The page's day: the pinned one, else the instant as a date in the city's zone.
      verdict("pageDay('2026-12-01', 0, 'Europe/Warsaw')") shouldBe "\"2026-12-01\""
      verdict("pageDay(undefined, Date.UTC(2026, 11, 18, 23, 30), 'Europe/Warsaw')") shouldBe "\"2026-12-19\""
      verdict("pageDay(undefined, Date.UTC(2026, 11, 18, 23, 30), 'Europe/London')") shouldBe "\"2026-12-18\""
      // A year label shows only when the date's year is not the page's.
      verdict("formatDateLabel('2026-06-04', '2026-12-19')") should not include "2026"
      verdict("formatDateLabel('2025-06-04', '2026-12-19')") should include ("2025")
      // The language picker's blank value is no pick.
      verdict("pickedLanguage('')") shouldBe "null"
      verdict("pickedLanguage(undefined)") shouldBe "null"
      verdict("pickedLanguage('de')") shouldBe "\"de\""
    }
  }

  // The day keys, the swipe's release, the filter pass, the submenu entries, the share link and a click on a card:
  // values in, a verdict out, apart from the DOM and the storage that carry them out.
  it should "decide the key step, swipe release, filter pass, submenu entries and link verdicts from plain values" in {
    onLoggedInIndex { page =>
      def verdict(call: String): String = page.evalString(s"JSON.stringify($call)")
      val ring = "['d1', 'd2', 'd3', 'd4']"
      // A key: the arrows step a day, unless a form field has the focus.
      verdict("stepOfKey('BODY', 'ArrowLeft')") shouldBe "-1"
      verdict("stepOfKey('BODY', 'ArrowRight')") shouldBe "1"
      verdict("stepOfKey('BODY', 'Enter')") shouldBe "0"
      verdict("stepOfKey('INPUT', 'ArrowLeft')") shouldBe "0"
      verdict("stepOfKey('SELECT', 'ArrowRight')") shouldBe "0"
      // The day a step reaches: from where we are heading, else the applied day, else the select; clamped at the ends.
      verdict(s"steppedDay($ring, {headDay: 'd2', appliedDay: 'd1'}, 'd1', 1)") shouldBe "\"d3\""
      verdict(s"steppedDay($ring, {headDay: null, appliedDay: 'd2'}, 'd1', -1)") shouldBe "\"d1\""
      verdict(s"steppedDay($ring, {headDay: null, appliedDay: null}, 'd3', 1)") shouldBe "\"d4\""
      verdict(s"steppedDay($ring, {headDay: 'd1', appliedDay: 'd1'}, 'd1', -1)") shouldBe "null"
      verdict(s"steppedDay($ring, {headDay: 'd4', appliedDay: 'd4'}, 'd4', 1)") shouldBe "null"
      verdict(s"steppedDay($ring, {headDay: 'elsewhere', appliedDay: 'd1'}, 'd1', 1)") shouldBe "null"
      verdict("steppedDay([], {headDay: null, appliedDay: null}, 'd1', 1)") shouldBe "null"
      // A pick is a change only with a select not already on the day.
      verdict("isNewPick({value: 'd1'}, 'd2')") shouldBe "true"
      verdict("isNewPick({value: 'd1'}, 'd1')") shouldBe "false"
      verdict("isNewPick(null, 'd1')") shouldBe "false"
      // The list-order direction, the fallback when a day is not in the ring, and the wrap.
      verdict(s"linearDir($ring, 'd2', 'd4', null)") shouldBe "1"
      verdict(s"linearDir($ring, 'd3', 'd1', null)") shouldBe "-1"
      verdict(s"linearDir($ring, 'nope', 'd1', null)") shouldBe "null"
      verdict(s"linearDir($ring, 'd1', 'nope', 1)") shouldBe "1"
      verdict("wrapped(3, 1, 4)") shouldBe "0"
      verdict("wrapped(0, -1, 4)") shouldBe "3"
      verdict("wrapped(1, 2, 4)") shouldBe "3"
      verdict("hasOptions({options: {length: 2}})") shouldBe "true"
      verdict("hasOptions({options: {length: 0}})") shouldBe "false"
      verdict("hasOptions(null)") shouldBe "false"
      // A queued day continues the slide only when it is not the day just committed.
      verdict("followOnDay('d3', 'd2')") shouldBe "\"d3\""
      verdict("followOnDay('d2', 'd2')") shouldBe "null"
      verdict("followOnDay(null, 'd2')") shouldBe "null"
      // The slide: where it ends, and that a transition of something inside the track settles nothing.
      verdict("slideEndPx(1, 300)") shouldBe "-600"
      verdict("slideEndPx(-1, 300)") shouldBe "0"
      verdict("finishDue(false, undefined, {})") shouldBe "true"
      verdict("finishDue(true, undefined, {})") shouldBe "false"
      verdict("(() => { const t = {}; return [finishDue(false, {target: t}, t), finishDue(false, {target: {}}, t)]; })()") shouldBe "[true,false]"
      // A lifted drag: nothing, no neighbour mounted, a commit either way (past the line or flicked), else back.
      def drag(axis: String, armed: Boolean, dx: Int, vx: Double) =
        verdict(s"dragOutcome({axis: $axis, armed: $armed, lastDx: $dx, vx: $vx}, 400)")
      verdict("dragOutcome(null, 400)") shouldBe "\"ignore\""
      drag("'y'", armed = true, -300, 0) shouldBe "\"ignore\""
      drag("null", armed = true, -300, 0) shouldBe "\"ignore\""
      drag("'x'", armed = false, -300, 0) shouldBe "\"unarmed\""
      drag("'x'", armed = true, -200, 0) shouldBe "\"next\""
      drag("'x'", armed = true, 200, 0) shouldBe "\"previous\""
      drag("'x'", armed = true, -100, 0) shouldBe "\"snap\""
      drag("'x'", armed = true, -100, -0.5) shouldBe "\"next\""
      drag("'x'", armed = true, -10, -0.5) shouldBe "\"snap\""
      // The filter pass: the day predicate over the bounds it is handed, the outside predicate only on "all days".
      val bounds = "{today: '2026-06-08', tomorrow: '2026-06-09', in7Days: '2026-06-14'}"
      verdict(s"['2026-06-08', '2026-06-09'].map(dayPredicate('today', $bounds))") shouldBe "[true,false]"
      verdict(s"['2026-06-08', '2026-06-09'].map(dayPredicate('tomorrow', $bounds))") shouldBe "[false,true]"
      verdict(s"['2026-06-07', '2026-06-14', '2026-06-15'].map(dayPredicate('week', $bounds))") shouldBe "[false,true,false]"
      verdict(s"['2026-06-10', '2026-06-11'].map(dayPredicate('2026-06-10', $bounds))") shouldBe "[true,false]"
      verdict(s"['x'].map(dayPredicate('anytime', $bounds))") shouldBe "[true]"
      val state = "{outsideDay: d => d === 'out', hasFmt: false, hasFrom: false, roomSet: null}"
      verdict(s"(() => { const p = filterPass($state, 'anytime', $bounds); return [p.perBadge, p.outside('out'), p.dateOk('x')]; })()") shouldBe "[false,true,true]"
      verdict(s"filterPass($state, 'today', $bounds).outside") shouldBe "null"
      verdict(s"filterPass({outsideDay: null, hasFmt: true, hasFrom: false, roomSet: null}, 'today', $bounds).perBadge") shouldBe "true"
      // A submenu: one entry per value with its card count, the most common first, ties alphabetical.
      verdict("submenuEntries([['b', 'a'], ['b'], ['c', 'a'], ['b']])") shouldBe
        """[{"value":"b","label":"b","count":3},{"value":"a","label":"a","count":2},{"value":"c","label":"c","count":1}]"""
      verdict("submenuEntries([])") shouldBe "[]"
      // The submenu panel to build: none when built already, or for a key that is no submenu.
      verdict("typeof unbuiltPanel('genre', {})") shouldBe "\"function\""
      verdict("unbuiltPanel('genre', {genre: true})") shouldBe "null"
      verdict("unbuiltPanel('nope', {})") shouldBe "null"
      // The share link names the cinemas on, but none while none is off; the link's own list comes back flattened.
      verdict("sharedCinemas(['B'], ['A', 'B', 'C'])") shouldBe """["A","C"]"""
      verdict("sharedCinemas([], ['A', 'B', 'C'])") shouldBe "[]"
      verdict("enabledCinemasParam({}, new URLSearchParams('cinema=A,B&cinema=C'))") shouldBe """["A","B","C"]"""
      verdict("enabledCinemasParam({}, new URLSearchParams('date=today'))") shouldBe "null"
      verdict("enabledCinemasParam(null, new URLSearchParams('cinema=A'))") shouldBe "null"
      // Back to a page whose controls changed since the last pass redraws; before the first pass nothing is owed.
      verdict("filtersDrifted(null, 'a')") shouldBe "false"
      verdict("filtersDrifted('a', 'a')") shouldBe "false"
      verdict("filtersDrifted('a', 'b')") shouldBe "true"
      // A click: the hide button hides, a card opens its film (the slug's address, else the title's query), links and buttons nothing.
      def tap(html: String) = verdict(s"""(() => { const root = document.createElement('div'); root.innerHTML = '$html'; const t = cardTap(root.querySelector('#t')); return t.kind === 'hide' ? {kind: t.kind, button: t.button.id} : t; })()""")
      val withSlug = """<div class="col" data-title="A b" data-slug="a-b"><div class="card"><span id="t">x</span></div></div>"""
      tap(withSlug) should include (""""kind":"open"""")
      tap(withSlug) should include ("/movie/a-b")
      tap("""<div class="col" data-title="A b"><div class="card"><span id="t">x</span></div></div>""") should include ("/movie?title=A%20b")
      tap("""<div class="col" data-title="A b"><div class="card"><button class="hide-btn" id="t">x</button></div></div>""") shouldBe """{"kind":"hide","button":"t"}"""
      tap("""<div class="col" data-title="A b"><div class="card"><a id="t">x</a></div></div>""") shouldBe """{"kind":"none"}"""
      tap("""<span id="t">x</span>""") shouldBe """{"kind":"none"}"""
      verdict("cardTap(document)") shouldBe """{"kind":"none"}"""
    }
  }

  it should "push an explicit language pick to the server for a logged-in user" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      try {
        // The reconcile above already made its own PUT (migrating the union
        // up), so proving THIS pick's push needs a rising count, not just
        // presence — a `.some(…)` check would pass on that earlier PUT alone.
        def putCount(): Int = page.evalInt("__userState.requests('/api/me/state')")
        val before = putCount()
        page.eval("onLanguageChange('es')")
        page.waitFor(s"__userState.requests('/api/me/state') > $before")
        page.evalString("document.documentElement.lang") shouldBe "es"
      } finally {
        // Same origin-wide leak concern as the test above.
        page.eval("localStorage.removeItem('kinowo_lang')")
      }
    }
  }

  // Two picks more than the debounce apart used to put two PUTs on the wire at
  // once; they can land in either order, leaving the account on the OLDER pick
  // while this page shows the newer one — which the next load then undid. One
  // push at a time, the latest pick last, as on both apps.
  //
  // The boot's own language reconcile answering late (a slow runner, Main #2201) found the first pick pending and
  // pushed it once more, so the count overshot 2: the test waits for that reconcile before it picks.
  it should "send language pushes one at a time, the latest pick last" in {
    onLoggedInIndex { page =>
      answerStateReadsLate(page, 1500)
      awaitOwnReconcile(page)
      try {
        page.eval("__userState.holdFirstLanguagePush()")
        page.eval("onLanguageChange('es')")
        page.waitFor("typeof __userState.releaseFirstPut === 'function'")
        page.eval("onLanguageChange('de')")
        page.eval("new Promise(resolve => setTimeout(resolve, 800))")
        page.evalInt("__userState.languagePuts.length") shouldBe 1
        page.eval("__userState.releaseFirstPut()")
        page.waitFor("__userState.languagePuts.length === 2 && __userState.languageInFlight === 0")
        page.evalString("JSON.stringify(__userState.languagePuts)") shouldBe """["es","de"]"""
        page.evalInt("__userState.languageMaxInFlight") shouldBe 1
        page.evalString("String(localStorage.getItem('kinowo_lang_pending'))") shouldBe "null"
      } finally {
        page.eval("__userState.restore(); localStorage.removeItem('kinowo_lang'); localStorage.removeItem('kinowo_lang_pending')")
      }
    }
  }

  // A push that never answers used to hold every later pick behind it for the life
  // of the page. It gives up after LANGUAGE_PUSH_TIMEOUT_MS (shortened here by
  // speeding up that one timer), and the next pick goes out.
  it should "give up on a language push that never answers, so the next pick still goes out" in {
    onLoggedInIndex { page =>
      awaitOwnReconcile(page)
      try {
        page.eval("__userState.hangFirstLanguagePush()")
        page.eval("onLanguageChange('es')")
        page.waitFor("__userState.languagePuts.length === 1")
        page.eval("onLanguageChange('de')")
        page.waitFor("__userState.languagePuts.length === 2")
        page.evalString("JSON.stringify(__userState.languagePuts)") shouldBe """["es","de"]"""
        page.waitFor("localStorage.getItem('kinowo_lang_pending') === null")
      } finally {
        page.eval("__userState.restore(); localStorage.removeItem('kinowo_lang'); localStorage.removeItem('kinowo_lang_pending')")
      }
    }
  }

  // ── the dynamic picker: static fallback replaced by JS on load ──────────

  "the landing page" should "show one level at a time once its script runs — the root, untitled" in {
    onLanding { page =>
      page.evalBool("document.documentElement.classList.contains('js')") shouldBe true
      page.evalBool("getComputedStyle(document.querySelector('.picker-level-title')).display === 'none'") shouldBe true
      pickerRowCount(page) shouldBe models.Country.default.cityGroups.size
      page.evalBool("getComputedStyle(document.getElementById('picker-search')).display !== 'none'") shouldBe true
    }
  }

  // ── the dynamic picker's search — CURRENT LEVEL only ─────────────────────
  //
  // The picker shows one level at a time (country → region → subregion →
  // city, mirroring the retired Filtry → Miasto popup and the iOS/Android
  // choosers), so the search box narrows THAT level's rows rather than the
  // whole tree — a query never surfaces a city from a country or region the
  // visitor hasn't drilled into. Diacritic-insensitive on both sides of the
  // fold: "lodz" finds "Łódź", "krakow" finds "Kraków".

  /** Type `q` into the dynamic picker's search box and fire the `input`
   *  handler. */
  private def typePickerSearch(page: CdpPage, q: String): Unit =
    page.eval(s"__dom.type('#picker-search', ${jsString(q)})")

  /** JSON array of the current level's row labels, in DOM order. Reads
   *  `.picker-item-label` rather than the row's own `.textContent` — a
   *  region/subregion row also carries a chevron `<span>`, whose text
   *  `.textContent` would otherwise run straight into the label's. */
  private def pickerRowLabels(page: CdpPage): String =
    page.evalString("JSON.stringify(__dom.texts('#picker-list .picker-item-label'))")

  private def pickerRowCount(page: CdpPage): Int =
    page.evalInt("document.querySelectorAll('#picker-list .picker-item').length")

  /** The search box's current placeholder — the level-aware copy
   *  `updatePickerSearchCopy` (`landing.scala.html`) writes on every
   *  `renderPickerBody`. */
  private def pickerSearchPlaceholder(page: CdpPage): String =
    page.evalString("document.getElementById('picker-search').getAttribute('placeholder')")

  /** Click the current level's row whose label is `label` — a region/
   *  subregion heading (drills in) or a city (would navigate; not exercised
   *  here, see `city-select.spec.ts`). */
  private def clickPickerRow(page: CdpPage, label: String): Unit =
    page.eval(s"__dom.clickText('#picker-list .picker-item-label', ${jsString(label)})")

  /** Click the country pill whose label is `label` — the country's name in
   *  the VISITOR's chosen UI language (its `data-i18n="country.<code>"`,
   *  relabelled by `applyLanguage`), not the country's own fixed native label. */
  private def clickCountryPill(page: CdpPage, label: String): Unit =
    page.eval(s"__dom.clickText('#picker-countries .picker-country-pill', ${jsString(label)})")

  "the dynamic picker's search" should "narrow the country's rows to a typed city name, across its groups" in {
    onLanding { page =>
      typePickerSearch(page, "wroc")
      pickerRowLabels(page) shouldBe """["Inowrocław i okolice","Wrocław"]"""
    }
  }

  it should "match Polish names typed without diacritics" in {
    onLanding { page =>
      // "lodz" must find "Łódź" — ł/ó folded away on both sides — along with
      // KŁODZko's cluster and the Łódzkie voivodeship itself.
      typePickerSearch(page, "lodz")
      pickerRowLabels(page) shouldBe """["Kłodzko i okolice","Łódź","Łódzkie"]"""
      typePickerSearch(page, "krakow")
      pickerRowLabels(page) shouldBe """["Kraków"]"""
      typePickerSearch(page, "czestochowa")
      pickerRowLabels(page) shouldBe """["Częstochowa"]"""
      typePickerSearch(page, "zielona")
      pickerRowLabels(page) shouldBe """["Zielona Góra"]"""
    }
  }

  it should "show the empty-state and no rows when nothing matches" in {
    onLanding { page =>
      typePickerSearch(page, "zzzzz")
      pickerRowCount(page) shouldBe 0
      page.evalBool(
        "getComputedStyle(document.getElementById('picker-empty')).display !== 'none'"
      ) shouldBe true
    }
  }

  it should "restore the full list when the query is cleared" in {
    onLanding { page =>
      typePickerSearch(page, "wroc")
      typePickerSearch(page, "")
      // Poland is grouped: the cleared list is its voivodeships again.
      pickerRowCount(page) shouldBe models.Country.default.cityGroups.size
    }
  }

  it should "name Poland's voivodeship level by its own term, then just ask for a city" in {
    onLanding { page =>
      pickerSearchPlaceholder(page) shouldBe "Szukaj: województwo lub miasto…"
      clickPickerRow(page, "Wielkopolskie")
      pickerSearchPlaceholder(page) shouldBe "Szukaj miasta…"
    }
  }

  // ── the dynamic picker's drill-down: region → subregion → city ──────────
  //
  // A country with 1,995 US places or ~260 UK pages does not get one A-to-Z:
  // the root level shows region headings (plus any place small enough to
  // collapse onto — `CityGroup.soleCity`), and opening one REPLACES the list
  // with that region's own rows, with a back row to return — one level per
  // tap, exactly the popup's own mechanism.

  "the grouped picker (the US)" should
    "start on region headings and direct places only, with no back row" in {
    onGroupedLanding { page =>
      // 55 states and territories — the whole list a visitor first sees.
      pickerRowCount(page) shouldBe models.Country.UnitedStates.cityGroups.size
      page.evalBool("getComputedStyle(document.getElementById('picker-back-row')).display === 'none'") shouldBe true
      pickerRowLabels(page) should include ("California")
      // The District of Columbia has one page, so Washington is a direct row
      // here — a heading you open to find one place buys nothing. See
      // `CityGroup.soleCity`.
      pickerRowLabels(page) should include ("Washington")
    }
  }

  it should "name the state level in the search box, and drop it once inside one" in {
    onGroupedLanding { page =>
      // English text, not Polish: this landing is rendered under the English
      // bundle showtimes.cc/us actually serves (see the `groupedLandingHtml`
      // comment above), and `i18n.js` no longer overrides a deployment's own
      // language with a browser-locale sniff — see `beforeAll`.
      pickerSearchPlaceholder(page) shouldBe "Search for a state or city…"
      clickPickerRow(page, "California")
      // One level, no subregion — once inside a state, only its own pages
      // are left to search for.
      pickerSearchPlaceholder(page) shouldBe "Search for a city…"
    }
  }

  it should "reveal a state's pages when its heading is clicked, with a back row to return" in {
    onGroupedLanding { page =>
      clickPickerRow(page, "California")
      page.evalBool("getComputedStyle(document.getElementById('picker-back-row')).display !== 'none'") shouldBe true
      page.evalString("document.getElementById('picker-subtitle').textContent") shouldBe "California"
      pickerRowLabels(page) should include ("Los Angeles")
      pickerRowLabels(page) should not include "Houston"

      page.eval("document.getElementById('picker-back-row').click()")
      page.evalBool("getComputedStyle(document.getElementById('picker-back-row')).display === 'none'") shouldBe true
      pickerRowCount(page) shouldBe models.Country.UnitedStates.cityGroups.size
    }
  }

  it should "search every level at once, not just the one it is showing" in {
    onGroupedLanding { page =>
      // "los angeles" is a CITY, one level below the root the box is
      // showing — the query still finds it: it scans the whole country,
      // not just the level currently drilled into.
      typePickerSearch(page, "los angeles")
      pickerRowLabels(page) shouldBe """["Los Angeles"]"""
      // The heading itself is a root-level term and matches too — alongside
      // the town of California, Maryland, whose page carries the name.
      typePickerSearch(page, "california")
      pickerRowLabels(page) shouldBe """["California","California area"]"""

      typePickerSearch(page, "")
      clickPickerRow(page, "California")
      // One level down, a DIFFERENT state's own name STILL matches — the
      // whole country is searched no matter how deep the visitor has
      // drilled, exactly like the root level did above.
      typePickerSearch(page, "texas")
      pickerRowLabels(page) shouldBe """["Texas"]"""
      typePickerSearch(page, "los angeles")
      pickerRowLabels(page) shouldBe """["Los Angeles"]"""
    }
  }

  it should "jump straight to the right state when a flattened result is picked from inside another one" in {
    onGroupedLanding { page =>
      clickPickerRow(page, "California")
      pickerRowLabels(page) should include ("Los Angeles")
      // "Texas" only matches at the ROOT level, yet it is offered from
      // inside California — picking it has to leave California behind and
      // land on Texas's own pages, not merely narrow California's list.
      typePickerSearch(page, "texas")
      clickPickerRow(page, "Texas")
      page.evalString("document.getElementById('picker-subtitle').textContent") shouldBe "Texas"
      pickerRowLabels(page) should not include "Los Angeles"
    }
  }

  "the two-level picker (the UK)" should
    "need two taps to reach a place — nation, then county" in {
    onNestedLanding { page =>
      // The fixed reading order every client agrees on now — `Catalog.json`
      // emits the UK's cities in `Country.cityGroups`' own nation order, and
      // the dynamic picker's row-building preserves that encounter order
      // rather than re-sorting it (which used to make this alphabetical and
      // disagree with the static tree and the apps).
      pickerRowLabels(page) shouldBe
        """["England","Scotland","Northern Ireland","Wales","Crown Dependencies"]"""

      clickPickerRow(page, "England")
      // A county holding ONE place is pulled up a level (`CityGroup.soleCity`)
      // — including where the county's own name differs from the place's
      // (Greater London → London); one holding several is a heading.
      pickerRowLabels(page) should include ("Bristol")
      pickerRowLabels(page) should include ("London")
      pickerRowLabels(page) should include ("West Midlands")
      pickerRowLabels(page) should not include "Greater London"
      pickerRowLabels(page) should not include "Birmingham"
      page.eval("document.getElementById('picker-back-row').click()")

      clickPickerRow(page, "Wales")
      pickerRowLabels(page) should include ("Glamorgan")
      pickerRowLabels(page) should not include "Cardiff"
      // The "Glamorgan" heading sits interleaved in its own alphabetical
      // position — between Dyfed and Gwent, not stranded ahead of every direct
      // place in Wales — the fix for the reported "West Midlands out of order"
      // bug.
      val wales = Json.parse(pickerRowLabels(page)).as[Seq[String]]
      wales.indexOf("Dyfed")     should be < wales.indexOf("Glamorgan")
      wales.indexOf("Glamorgan") should be < wales.indexOf("Gwent")

      clickPickerRow(page, "Glamorgan")
      page.evalString("document.getElementById('picker-subtitle').textContent") shouldBe "Wales — Glamorgan"
      pickerRowLabels(page) shouldBe """["Bridgend area","Cardiff","Merthyr Tydfil area","Swansea"]"""

      // Back pops ONE level at a time — county first, then nation.
      page.eval("document.getElementById('picker-back-row').click()")
      pickerRowLabels(page) should include ("Glamorgan")
      pickerRowLabels(page) should include ("Dyfed")
      page.eval("document.getElementById('picker-back-row').click()")
      pickerRowLabels(page) shouldBe
        """["England","Scotland","Northern Ireland","Wales","Crown Dependencies"]"""
    }
  }

  it should "narrow the search box's copy one level at a time — nation, then county, then city" in {
    onNestedLanding { page =>
      // English text throughout — see the note on the US state test above.
      // Two levels here — the root box names both, deepest last.
      pickerSearchPlaceholder(page) shouldBe "Search for a nation, county or city…"
      clickPickerRow(page, "Wales")
      // The nation is fixed now — only its counties and places are left.
      pickerSearchPlaceholder(page) shouldBe "Search for a county or city…"
      clickPickerRow(page, "Glamorgan")
      pickerSearchPlaceholder(page) shouldBe "Search for a city…"
    }
  }

  it should "find a county from the nation root, and land two levels deep in one tap" in {
    onNestedLanding { page =>
      // "Glamorgan" is a COUNTY two levels below the root the box shows
      // (nation → county → place) — the search scans the whole country
      // regardless of level, so it surfaces from the very first screen.
      typePickerSearch(page, "glamorgan")
      pickerRowLabels(page) shouldBe """["Glamorgan"]"""

      // Picking it has to land on the right NATION too, not just the
      // county — `buildSearchRows` carries the parent region along for
      // exactly this, since a bare subregion name says nothing about which
      // nation it belongs to.
      clickPickerRow(page, "Glamorgan")
      page.evalString("document.getElementById('picker-subtitle').textContent") shouldBe "Wales — Glamorgan"
      pickerRowLabels(page) shouldBe """["Bridgend area","Cardiff","Merthyr Tydfil area","Swansea"]"""
    }
  }

  it should "find a page by the name of a retired region that redirects to it" in {
    onNestedLanding { page =>
      // `/sandwell/` and `/tyrone/` 301 to these pages; their names ride on the
      // rows as `data-alias`, which the search reads.
      typePickerSearch(page, "sandwell")
      pickerRowLabels(page) shouldBe """["West Bromwich"]"""
      typePickerSearch(page, "tyrone")
      pickerRowLabels(page) should include ("Dungannon")
      typePickerSearch(page, "highlands and islands")
      pickerRowLabels(page) should include ("Inverness")
    }
  }

  "the search fold" should "find a German name by the spelling its own slug uses" in {
    onGermanLanding { page =>
      clickPickerRow(page, "Nordrhein-Westfalen")
      // "Köln" lives at `/koeln/`, so "koeln" is what a visitor types. A fold
      // that only strips the umlaut answers that with nothing.
      typePickerSearch(page, "koeln")
      pickerRowLabels(page) shouldBe """["Köln"]"""
      // …and by the stripped spelling too, and by the literal one.
      typePickerSearch(page, "koln")
      pickerRowLabels(page) shouldBe """["Köln"]"""
      typePickerSearch(page, "köln")
      pickerRowLabels(page) shouldBe """["Köln"]"""

      typePickerSearch(page, "")
      page.eval("document.getElementById('picker-back-row').click()")
      clickPickerRow(page, "Bayern")
      typePickerSearch(page, "muenchen")
      // München, and the cluster of small towns named after Grafing bei München.
      pickerRowLabels(page) shouldBe """["Grafing bei München und Umgebung","München"]"""

      // A root-level HEADING answers to both spellings for the same reason.
      typePickerSearch(page, "")
      page.eval("document.getElementById('picker-back-row').click()")
      typePickerSearch(page, "wuerttemberg")
      pickerRowLabels(page) shouldBe """["Baden-Württemberg"]"""
      typePickerSearch(page, "wurttemberg")
      pickerRowLabels(page) shouldBe """["Baden-Württemberg"]"""
    }
  }

  it should "find a Land holding several pages by its own name, and its city by the city's" in {
    onGermanLanding { page =>
      // Saarland was one 35 km region until 2026-10, pulled up a level onto
      // Saarbrücken, and the picker's old JSON carried no collapsed group's name, so
      // "saarland" found nothing. It holds seven town pages now: a heading again.
      typePickerSearch(page, "saarland")
      pickerRowLabels(page) shouldBe """["Saarland"]"""
      typePickerSearch(page, "saarbruecken")
      pickerRowLabels(page) shouldBe """["Saarbrücken"]"""
    }
  }

  it should "name the Bundesland level, then drop it once inside one" in {
    onGermanLanding { page =>
      // English text throughout — see the note on the US state test above.
      pickerSearchPlaceholder(page) shouldBe "Search for a state or city…"
      clickPickerRow(page, "Nordrhein-Westfalen")
      pickerSearchPlaceholder(page) shouldBe "Search for a city…"
    }
  }

  // ── country pills ─────────────────────────────────────────────────────

  "the picker's country row" should "switch to another deployed country's own root level" in {
    onLanding { page =>
      // The fixture serves every deployed country (`Country.switchable`),
      // same as production — `/landing` just opens on Poland's. Pills are
      // localized to the visitor's UI language (Polish here, the fixture's
      // default), so Germany's pill reads "Niemcy", not "Deutschland".
      awaitPanes(page)
      clickCountryPill(page, "Niemcy")
      pickerRowLabels(page) should include ("Bayern")
      pickerRowLabels(page) should not include "Wrocław"
      page.evalBool("getComputedStyle(document.getElementById('picker-back-row')).display === 'none'") shouldBe true
    }
  }

  it should "switch the search box's level term along with the country" in {
    onLanding { page =>
      // Poland: one level, the voivodeship — Polish copy, this fixture's own
      // page language.
      pickerSearchPlaceholder(page) shouldBe "Szukaj: województwo lub miasto…"
      // Germany: one level, its OWN term — not Poland's, not a bare "region".
      // `onLanding` renders in Polish, so the German term is Polish too
      // (`landing.level.de.region`), same as a Polish visitor browsing
      // another country from this page would see.
      awaitPanes(page)
      clickCountryPill(page, "Niemcy")
      pickerSearchPlaceholder(page) shouldBe "Szukaj: kraj związkowy lub miasto…"
    }
  }

  // ── the panes: the opening country in the page, the rest fetched at once ──
  //
  // The landing carries only the country it opens on; every other country's
  // pane comes from `/api/picker/:country`, requested in parallel as soon as
  // the script runs. These hold those requests in the page
  // (`landing/hold-picker-panes.js`, installed before any page script; its
  // `window.__panes` is what the tests below drive and read) to see what a
  // visitor sees while one is in flight, and fail them to see what a visitor
  // sees when one never lands.

  /** Reopen the landing with every pane fetch held until `__panes.release`, and
   *  those for `failing` answered 500 at once. */
  private def holdingPanes(page: CdpPage, failing: Set[String] = Set.empty): Unit = {
    page.installScript("landing/hold-picker-panes.js", s"window.__paneFailing = ${Json.toJson(failing.toSeq.sorted)};")
    page.reload()
  }

  private def releasePane(page: CdpPage, code: String): Unit = page.eval(s"__panes.release('$code')")
  private def waitForPane(page: CdpPage, code: String): Unit = page.waitFor(s"__panes.arrived('$code')")
  private def shown(page: CdpPage, id: String): Boolean = page.evalBool(s"__panes.shown('$id')")
  private def paneRequests(page: CdpPage, code: String): Int = page.evalInt(s"__panes.requestsFor('$code')")
  private def awaitSpinnerGone(page: CdpPage): Unit = page.waitFor("!__panes.shown('picker-loading')")

  /** Wait until every country's pane is in — what a test about browsing another
   *  country needs before it can click one without meeting the spinner. */
  private def awaitPanes(page: CdpPage): Unit =
    page.waitFor(s"document.getElementById('picker-panes').children.length === ${models.Country.switchable.size}")

  private val otherCountries: Seq[String] = models.Country.switchable.map(_.code).filterNot(_ == "pl")

  "the landing's picker" should "render its own country server-side, every place a link, with no script at all" in {
    onLanding { page =>
      page.send("Emulation.setScriptExecutionDisabled", Json.obj("value" -> true))
      page.reload()
      page.evalBool("document.documentElement.classList.contains('js')") shouldBe false
      // Every one of Poland's places is in the HTML as a real link to its page —
      // and no other country's.
      page.evalInt("document.querySelectorAll('#picker-panes a[data-slug]').length") shouldBe models.Country.Poland.cities.size
      page.evalInt("document.querySelectorAll('#picker-panes .picker-pane').length") shouldBe 1
      page.evalString("document.querySelector('a[data-slug=poznan]').getAttribute('href')") shouldBe "https://kinowo.net/poznan/"
      // With no script to move between levels, they all show, each titled.
      page.evalBool("document.querySelector('a[data-slug=poznan]').getClientRects().length > 0") shouldBe true
      page.evalBool("document.querySelector('.picker-level-title').getClientRects().length > 0") shouldBe true
      // The pills are links to each country's own picker; the script-only search stays out of the way.
      page.evalString("document.querySelector('.picker-country-pill[data-country=de]').getAttribute('href')") shouldBe
        "https://showtimes.cc/de/?pick=city"
      page.evalBool("document.getElementById('picker-search').getClientRects().length === 0") shouldBe true
    }
  }

  it should "fetch every other country's pane once, all at once, as soon as it loads" in {
    onLanding { page =>
      holdingPanes(page)
      page.waitFor(s"__panes.requests.length === ${otherCountries.size}")
      Json.parse(page.evalString("JSON.stringify(__panes.requests.slice().sort())")).as[Seq[String]] shouldBe otherCountries.sorted
      // In parallel: every request was open before any answered.
      page.evalInt("__panes.maxOpen") shouldBe otherCountries.size
      otherCountries.foreach(releasePane(page, _))
      awaitPanes(page)
      page.evalInt("__panes.requests.length") shouldBe otherCountries.size
      // Slotted in hidden: Poland still shows, alone.
      page.evalInt("__panes.shownPanes()") shouldBe 1
      pickerRowLabels(page) should include ("Wielkopolskie")
    }
  }

  it should "show a spinner for a country whose pane is still on its way, then its places once it lands" in {
    onLanding { page =>
      holdingPanes(page)
      page.waitFor("__panes.requestsFor('de') === 1")
      clickCountryPill(page, "Niemcy")
      shown(page, "picker-loading") shouldBe true
      page.evalString("getComputedStyle(document.querySelector('#picker-loading .picker-spinner')).animationName") shouldBe "picker-spin"
      pickerRowCount(page) shouldBe 0

      releasePane(page, "de")
      waitForPane(page, "de")
      awaitSpinnerGone(page)
      pickerRowLabels(page) should include ("Bayern")
      pickerRowLabels(page) should not include "Wielkopolskie"
      // …and Poland, already here, never waits.
      clickCountryPill(page, "Polska")
      shown(page, "picker-loading") shouldBe false
      pickerRowLabels(page) should include ("Wielkopolskie")
    }
  }

  it should "pick the nearest place only once every pane is in, waiting with a spinner" in {
    onLanding { page =>
      holdingPanes(page)
      page.waitFor(s"__panes.requests.length === ${otherCountries.size}")
      // Berlin, answered at once — the panes are what it waits on. Stubbed after
      // load, so the page's own automatic (Poland-only) check is not handed it.
      page.eval("__panes.locateAt(52.52, 13.405)")
      shown(page, "picker-locate-status") shouldBe true
      page.evalBool("!document.querySelector('#picker-locate-status .picker-spinner').hidden") shouldBe true
      // Every pane but Germany's in: still waiting, nothing picked.
      val germany = "de"
      otherCountries.filterNot(_ == germany).foreach { code => releasePane(page, code); waitForPane(page, code) }
      page.evalBool("__panes.picked === undefined") shouldBe true
      page.evalBool("!document.querySelector('#picker-locate-status .picker-spinner').hidden") shouldBe true

      releasePane(page, germany)
      page.waitFor("__panes.picked !== undefined")
      page.evalString("__panes.picked.slug") shouldBe "berlin"
      page.evalString("__panes.picked.country") shouldBe germany
      shown(page, "picker-locate-status") shouldBe false
    }
  }

  /** The visitor located in Munich while every country's pane loads but Germany's, the locate status then offering to try again. */
  private def locateInMunichWithGermanyFailing(page: CdpPage): Unit = {
    holdingPanes(page, failing = Set("de"))
    page.waitFor(s"__panes.requests.length === ${otherCountries.size}")
    // Munich: no Polish place within reach, so only Germany's failed pane can answer.
    page.eval("__panes.locateAt(48.137, 11.575)")
    otherCountries.filterNot(_ == "de").foreach { code => releasePane(page, code); waitForPane(page, code) }
    page.waitFor("document.getElementById('picker-locate-status').textContent.indexOf('spróbować ponownie') >= 0")
  }

  it should "ask for a failed pane again when the locate status's load error is tapped" in {
    onLanding { page =>
      locateInMunichWithGermanyFailing(page)
      page.evalBool("__panes.picked === undefined") shouldBe true
      val asked = paneRequests(page, "de")

      // "tap to try again" means it: the tap asks for Germany's pane once more, and the pick lands.
      page.eval("__panes.fail('de', false)")
      page.eval("document.querySelector('#picker-locate-status .locate-status-retry').click()")
      page.waitFor(s"__panes.requestsFor('de') === ${asked + 1}")
      releasePane(page, "de")
      page.waitFor("__panes.picked !== undefined")
      page.evalString("__panes.picked.country") shouldBe "de"
    }
  }

  it should "retry a failed pane from the keyboard too, its \"try again\" a focusable control Enter presses" in {
    onLanding { page =>
      locateInMunichWithGermanyFailing(page)
      val asked = paneRequests(page, "de")
      page.eval("__panes.fail('de', false)")

      // Focus whatever in the status a keyboard can reach: a tappable div is not such a thing.
      page.evalBool("""(function () {
        const reachable = document.querySelector('#picker-locate-status button:not([hidden]), #picker-locate-status [tabindex]');
        if (reachable) reachable.focus();
        return document.activeElement !== null && document.activeElement.closest('#picker-locate-status') !== null;
      })()""") shouldBe true
      pressKey(page, "Enter", 13, text = "\r")
      page.waitFor(s"__panes.requestsFor('de') === ${asked + 1}")
      releasePane(page, "de")
      page.waitFor("__panes.picked !== undefined")
      page.evalString("__panes.picked.country") shouldBe "de"
    }
  }

  it should "say so when a pane fails, keep its own country working, and ask again on the next pick" in {
    onLanding { page =>
      holdingPanes(page, failing = Set("de"))
      page.waitFor("__panes.requestsFor('de') === 1")
      // The load-time fetch failed; the pick asks again, and fails too.
      clickCountryPill(page, "Niemcy")
      page.waitFor("__panes.shown('picker-error')")
      paneRequests(page, "de") shouldBe 2
      shown(page, "picker-loading") shouldBe false
      page.evalString("document.getElementById('picker-error').textContent") shouldBe
        "Nie udało się wczytać miast — dotknij, aby spróbować ponownie."

      // Poland is in the page, so it never depended on the fetch.
      clickCountryPill(page, "Polska")
      shown(page, "picker-error") shouldBe false
      pickerRowLabels(page) should include ("Wielkopolskie")

      // The next pick asks again — and this time it lands.
      page.eval("__panes.fail('de', false)")
      clickCountryPill(page, "Niemcy")
      page.waitFor("__panes.requestsFor('de') === 3")
      releasePane(page, "de")
      waitForPane(page, "de")
      awaitSpinnerGone(page)
      shown(page, "picker-error") shouldBe false
      pickerRowLabels(page) should include ("Bayern")
    }
  }

  it should "speak the visitor's language around a pane that arrives after they switched" in {
    onLanding { page =>
      holdingPanes(page, failing = Set("uk"))
      page.eval("onLanguageChange('en')")
      try {
        page.waitFor("__panes.requestsFor('de') === 1")
        clickCountryPill(page, "Germany")
        page.evalString("document.querySelector('#picker-loading .visually-hidden').textContent") shouldBe "Loading…"
        releasePane(page, "de")
        waitForPane(page, "de")
        awaitSpinnerGone(page)
        pickerSearchPlaceholder(page) shouldBe "Search for a state or city…"
        pickerRowLabels(page) should include ("Bayern")

        clickCountryPill(page, "United Kingdom")
        page.waitFor("__panes.shown('picker-error')")
        page.evalString("document.getElementById('picker-error').textContent") shouldBe
          "Couldn't load the cities — tap to try again."
      } finally page.eval("localStorage.removeItem('kinowo_lang')")
    }
  }

  // ── shared.js globals ────────────────────────────────────────────────────

  // The inline <script> block in repertoire.scala.html calls functions
  // exported by shared.js (undoTruncation, truncateAllShowings,
  // schedulePosterRetry, applyFilters, applyFiltersDebounced). If shared.js
  // fails to load — stale cache, broken fingerprinting, wrong load order —
  // every page interaction breaks with a ReferenceError.
  // The harness contract every reload-driven test rests on. `reload()` used to
  // wait for `document.readyState === 'complete'`, which the OUTGOING document
  // already satisfies, so it could return before the swap and leave the caller
  // waiting for the page load inside its own budget — CI, 2026-09-05, the
  // server-state reconcile timed out after 2000ms while passing locally every run.
  // A stamp set on the old document is the observable proof the swap happened.
  "reload" should "return only once the NEW document is live" in {
    onPath("/") { page =>
      page.eval("window.__reloadProbe = 1")
      page.evalBool("window.__reloadProbe === 1") shouldBe true
      page.reload()
      page.evalBool("typeof window.__reloadProbe === 'undefined'") shouldBe true
    }
  }

  "shared.js globals" should "be defined on / before any user interaction" in {
    onPath("/") { page =>
      page.evalBool("typeof undoTruncation === 'function'") shouldBe true
      page.evalBool("typeof truncateAllShowings === 'function'") shouldBe true
      page.evalBool("typeof schedulePosterRetry === 'function'") shouldBe true
      page.evalBool("typeof applyFilters === 'function'") shouldBe true
      page.evalBool("typeof applyFiltersDebounced === 'function'") shouldBe true
    }
  }

  // The navbar / login-modal partials wire their auth controls through inline
  // `onclick="toggleAuthMenu(event)"` / `openLoginModal()` handlers, which
  // resolve against `window`. shared.js runs inside an IIFE, so these functions
  // are only reachable if explicitly hung off `window`. Regression for the
  // Sentry `ReferenceError: toggleAuthMenu is not defined` fired on every
  // auth-menu tap (the IIFE-local definitions weren't exported).
  // THE CITY COOKIE IS THE CLIENT'S JOB NOW. The listing must reach Cloudflare
  // with no `Set-Cookie` or the edge bypasses the cache for it — measured, the
  // page went DYNAMIC -> BYPASS with that header the only thing left on it. So
  // the server stopped sending it and `shared.js` writes it on load instead;
  // without this the bare `/` landing would stop remembering anyone who arrived
  // straight from search, which is the common case.
  it should "write the city cookie on load, now that the server does not" in {
    onPath("/") { page =>
      // The VALUE matters, not just the presence: the bare `/` landing bounces to
      // whatever this says, and a US page has to remember the page.
      page.evalString("document.cookie.match(/(?:^|; )city=([^;]*)/)[1]") shouldBe
        page.evalString("CURRENT_CITY")
    }
  }

  it should "expose the auth-menu / login-modal handlers as globals" in {
    onPath("/") { page =>
      page.evalBool("typeof toggleAuthMenu === 'function'") shouldBe true
      page.evalBool("typeof closeAuthMenu === 'function'") shouldBe true
      page.evalBool("typeof openLoginModal === 'function'") shouldBe true
      page.evalBool("typeof closeLoginModal === 'function'") shouldBe true
    }
  }

  // ── The shared scripts' contract with the pages ──────────────────────────
  //
  // Every function the templates' inline `on…=` handlers and inline `<script>`
  // blocks (and `i18n.js`) call into the shared scripts, by name. A module that
  // fails to load, or loads without one of these, leaves a control that throws
  // `ReferenceError` on its first tap — so the list is what the templates call
  // today (grep for `name(` outside comments), not what the scripts happen to
  // define.
  private val FunctionsThePagesCall = Seq(
    "badgeFormatMatch", "closeAnonymousNag", "closeDialogOnBackdrop", "closeHiddenModal", "closeLoginModal",
    "closeOtherCitiesModal", "compareCards", "copyFilterLinkToClipboard", "dateBounds", "filterHiddenModal",
    "foldShowings", "getCastFilter", "getCountryFilter", "getDirectorFilter", "getDisabledCinemas",
    "getFormatFilter", "getFromMinutes", "getHidden", "getSortBy", "getSubmenuFilter", "goToCityPicker",
    "isSubsequence", "lockSearchZoom", "onDateSelect", "onFormatChange", "onSearchInput", "onSortChange",
    "openHiddenModal", "openLoginModal", "openOtherCitiesModal", "pickDay", "refreshDateLabels",
    "resetFormatFilter", "schedulePosterRetry", "scheduleServerSync", "searchOriginDay", "showAllFilms",
    "syncDateToURL", "toggleAllCinemas", "toggleAuthMenu", "toggleFormatPanel", "toggleSubmenu",
    "truncateAllShowings", "undoTruncation", "unlockSearchZoom", "updateEmptyState")

  // Every page kind that loads the shared scripts: the listing (deferred), the film
  // page and the facet listing (both in-order, not deferred), and a signed-in listing.
  private def pagesLoadingTheSharedScripts: Seq[String] =
    Seq("/", s"/movie/${tools.Slugify(firstFixtureTitle)}", "/filmy?country=Polska", "/li")

  "the shared scripts" should "define every function the pages' inline handlers and scripts call, on every page" in {
    for path <- pagesLoadingTheSharedScripts do onPath(path) { page =>
      withClue(path) {
        page.evalString(s"JSON.stringify(__sharedScripts.missingFunctions(${Json.toJson(FunctionsThePagesCall)}))") shouldBe "[]"
      }
    }
  }

  // Every script under `assets/js/` is either one every city page loads — `i18n.js` and `language-store.js`
  // or one the bundle lists — or one only its own page does; so a script added there
  // and never listed, or a listed script that is gone, shows up here.
  private val PageSpecificScripts = Set("adminText.js", "debugTable.js", "filmRef.js", "pickerModel.js", "viewportInfo.js")
  private def scriptsEveryCityPageLoads: Seq[String] = {
    val scripts = testsupport.SourceTrees("web/src/main/assets/js")
    scripts.files(".js").map(scripts.path.relativize(_).toString)
  }.filterNot(PageSpecificScripts).map("js/" + _).sorted

  // The bundle's order: `web/src/main/js-bundles/shared.txt`, which `project/JsBundle.scala`
  // concatenates (one path a line, `#` comments).
  private lazy val bundleOrder: Seq[String] = {
    val order = testsupport.SourceTrees("web/src/main/js-bundles").file("shared.txt")
    java.nio.file.Files.readString(order).linesIterator.toSeq.map(_.trim).filterNot(line => line.isEmpty || line.startsWith("#"))
  }

  /** Every name a listed script says it offers in its `/* exported … */` lines. */
  private lazy val exportedNames: Seq[String] = {
    val assets = testsupport.SourceTrees("web/src/main/assets")
    val Exported = """(?s)/\*\s*exported\b(.*?)\*/""".r
    for
      script <- bundleOrder
      block  <- Exported.findAllMatchIn(java.nio.file.Files.readString(assets.file(script))).map(_.group(1)).toSeq
      name   <- block.split("[\\s,]+").toSeq if name.nonEmpty
    yield name
  }

  it should "be listed, every one of them, in the bundle every page loads" in {
    scriptsEveryCityPageLoads should contain allOf ("js/i18n.js", "js/language-store.js")
    ("js/language-store.js" +: "js/i18n.js" +: bundleOrder).sorted shouldBe scriptsEveryCityPageLoads
  }

  it should "reach every page as `language-store.js`, `i18n.js` and the one bundle, its scripts in the order it lists" in {
    for path <- pagesLoadingTheSharedScripts do onPath(path) { page =>
      withClue(path) {
        Json.parse(page.evalString(
          "JSON.stringify([...document.scripts].map(s => s.src && new URL(s.src).pathname).filter(p => p && p.includes('/assets/js/')).map(p => p.slice(p.indexOf('/assets/js/') + '/assets/js/'.length)))"
        )).as[Seq[String]] shouldBe Seq("language-store.js", "i18n.js", "shared.bundle.js")
        // The bundle as served: each script opens with its own `// <path>` line.
        Json.parse(page.evalString(
          "var request = new XMLHttpRequest(); request.open('GET', document.querySelector('script[src*=\"shared.bundle.js\"]').src, false); request.send();" +
            " JSON.stringify(request.responseText.split('\\n').filter(l => /^\\/\\/ js\\/[^ ]+\\.js$/.test(l)).map(l => l.slice(3)))"
        )).as[Seq[String]] shouldBe bundleOrder
      }
    }
  }

  // A module dropped from the bundle, or one that stopped short of defining what it
  // offers, leaves a name the next one reads undefined. Top-level `const`s are global
  // but not `window`'s, so each is looked up by a global-scope (indirect) `eval`.
  it should "define every name each bundled script exports, on every page" in {
    exportedNames.size should be > 100
    val names = Json.toJson(exportedNames)
    for path <- pagesLoadingTheSharedScripts do onPath(path) { page =>
      withClue(path) {
        page.evalString(s"JSON.stringify($names.filter(name => (0, eval)('typeof ' + name) === 'undefined'))") shouldBe "[]"
      }
    }
  }

  // A module that fails to load, or that runs before one it reads at load time,
  // raises an error the page's own handlers never see. The recorder is installed
  // ahead of every script, then the page is loaded again under it.
  it should "load and boot on every page without a script error" in {
    for path <- pagesLoadingTheSharedScripts :+ "/many-showtimes" do onPath(path) { page =>
      page.reload()
      withClue(path) {
        page.evalString("JSON.stringify(__sharedScripts.errors())") shouldBe "[]"
        // Booted: the listing's cloak is gone once `bootView` has run its first pass.
        page.evalBool("document.documentElement.classList.contains('grid-cloak')") shouldBe false
      }
    }
  }

  // Two capture-phase `click` listeners both swallow a tap: the floating search's
  // tap-away dismiss and an open dropdown's click-outside close. The one registered
  // first wins, and today that is the search's — so with both armed, the tap only
  // drops the keyboard and the panel stays open for the next one. Loading the
  // dropdown code ahead of the search code would flip that.
  it should "let a phone's tap away from the search field act before an open panel's click-outside close" in {
    onPath("/") { page =>
      page.setViewport(380, 800)
      page.evalString("JSON.stringify(__sharedScripts.tapCardWithSearchFocusedAndPanelOpen())") shouldBe
        """{"searchFocused":false,"panelOpen":true,"clickPrevented":true}"""
    }
  }

  "the Filtry city row" should "go to this deployment's own picker, asking for a city" in {
    onPath("/") { page =>
      page.navigateBy("goToCityPicker()")
      page.evalString("location.pathname + location.search") shouldBe "/?pick=city"
    }
  }

  "a submenu's Wszystkie row" should "uncheck and re-check every entry, the count badge following" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      val before = visibleCardCount(page)
      val entries = page.evalInt("document.querySelectorAll('#country-list input:not(.submenu-all)').length")
      entries should be > 1
      def setAll(checked: Boolean): Unit =
        page.eval(s"var all = document.querySelector('#country-list .submenu-all'); all.checked = $checked; all.onchange()")
      def checkedEntries = page.evalInt("document.querySelectorAll('#country-list input:not(.submenu-all):checked').length")
      def badge = page.evalString("var b = document.getElementById('country-row-count'); b.style.display + '|' + b.textContent")

      setAll(false)
      checkedEntries shouldBe 0
      badge shouldBe s"|0/$entries"
      visibleCardCount(page) should be < before

      setAll(true)
      checkedEntries shouldBe entries
      badge should startWith ("none|")
      visibleCardCount(page) shouldBe before
    }
  }

  "the Sale submenu's Wszystkie row" should "flip every room, and every cinema's count badge with them" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      def setAll(checked: Boolean): Unit =
        page.eval(s"var all = document.querySelector('#room-list .submenu-all'); all.checked = $checked; all.onchange()")
      def checkedRooms = page.evalInt("document.querySelectorAll('#room-list .room-cinema-list input:checked').length")
      def shownBadges = page.evalString(
        "JSON.stringify([...document.querySelectorAll('#room-list .room-cinema-count')].map(c => c.style.display === 'none' ? '' : c.textContent))")
      val rooms = page.evalInt("document.querySelectorAll('#room-list .room-cinema-list input').length")
      rooms should be > 1

      setAll(false)
      checkedRooms shouldBe 0
      Json.parse(shownBadges).as[Seq[String]].foreach(_ should startWith ("0/"))

      setAll(true)
      checkedRooms shouldBe rooms
      Json.parse(shownBadges).as[Seq[String]].foreach(_ shouldBe "")
    }
  }

  // Before localStorage, both lists lived in cookies — which silently dropped
  // writes past ~4 KB. A browser still carrying one gets it lifted across once.
  "the legacy cookie lists" should "move into localStorage on load, the cookies cleared" in {
    onPath("/") { page =>
      page.eval("localStorage.clear()")
      page.eval("""document.cookie = 'hiddenFilms=' + encodeURIComponent(JSON.stringify(['Cookie Film'])) + '; path=/'""")
      page.eval("""document.cookie = 'disabledCinemas=' + encodeURIComponent(JSON.stringify(['Cookie Cinema'])) + '; path=/'""")
      try {
        page.reload()
        page.evalString("JSON.stringify(getHidden())") shouldBe """["Cookie Film"]"""
        page.evalString("JSON.stringify(getDisabledCinemas())") shouldBe """["Cookie Cinema"]"""
        page.evalBool("/(^|; )(hiddenFilms|disabledCinemas)=/.test(document.cookie)") shouldBe false
      } finally {
        page.eval("document.cookie = 'hiddenFilms=; max-age=0; path=/'; document.cookie = 'disabledCinemas=; max-age=0; path=/'")
        page.eval("localStorage.clear()")
      }
    }
  }

  "the login modal" should "open, and close on its ✕ and on a tap on its backdrop" in {
    onLoggedInIndex { page =>
      def open = page.evalBool("document.getElementById('login-dialog').open")
      page.eval("openLoginModal()")
      open shouldBe true
      page.eval("document.querySelector('#login-dialog .login-modal-close').click()")
      open shouldBe false
      page.eval("openLoginModal()")
      // A tap outside the card lands on the dialog element itself.
      page.eval("document.getElementById('login-dialog').click()")
      open shouldBe false
    }
  }

  it should "stay open on a tap inside its card" in {
    onLoggedInIndex { page =>
      page.eval("openLoginModal(); document.querySelector('#login-dialog .login-modal-title').click()")
      page.evalBool("document.getElementById('login-dialog').open") shouldBe true
      page.eval("closeLoginModal()")
    }
  }

  // The sign-out mark is a one-shot: a page that lands signed out, as it should,
  // clears it and stays — only a page still showing the avatar is fetched again.
  "a sign-out mark on a page that renders signed out" should "be cleared, without a reload" in {
    onPath("/") { page =>
      page.eval("sessionStorage.setItem('signedOut', '1')")
      page.reload()
      page.eval("window.__stillTheSameDocument = true")
      page.awaitRenderedFrame()
      page.evalString("String(sessionStorage.getItem('signedOut'))") shouldBe "null"
      page.evalBool("window.__stillTheSameDocument === true") shouldBe true
    }
  }

  "re-checking a cinema" should "drop it from disabledCinemas and bring its showings back" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      // A cinema with showings in the fixture, so switching it off visibly narrows the grid.
      val cinema = page.evalString("document.querySelector('#film-grid .cinema-group[data-cinema]').dataset.cinema")
      def shownGroups = page.evalInt(
        s"[...document.querySelectorAll('#film-grid .cinema-group')].filter(g => g.dataset.cinema === ${jsString(cinema)} && g.style.display !== 'none').length")
      val before = shownGroups
      before should be > 0
      page.eval(s"__filtry.setCinema(${jsString(cinema)}, false)")
      page.evalString("JSON.stringify(getDisabledCinemas())") shouldBe Json.stringify(Json.arr(cinema))
      shownGroups shouldBe 0
      page.eval(s"__filtry.setCinema(${jsString(cinema)}, true)")
      page.evalString("JSON.stringify(getDisabledCinemas())") shouldBe "[]"
      shownGroups shouldBe before
    }
  }

  "the room tooltip" should "name a showtime's room while the pointer is over it, and hide once it leaves" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val badge = "#film-grid .badge-time[data-room]"
      page.eval(s"document.querySelector('$badge').dispatchEvent(new MouseEvent('mouseover', { bubbles: true }))")
      page.evalString("document.getElementById('room-tooltip').style.display") shouldBe "block"
      page.evalString("document.getElementById('room-tooltip').textContent") shouldBe
        page.evalString(s"document.querySelector('$badge').dataset.room")
      page.eval("document.body.dispatchEvent(new MouseEvent('mouseover', { bubbles: true }))")
      page.evalString("document.getElementById('room-tooltip').style.display") shouldBe "none"
    }
  }

  it should "show on a long press, and not on a tap released before it" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val touch = (kind: String) =>
        s"document.querySelector('#film-grid .badge-time[data-room]').dispatchEvent(new TouchEvent('$kind', { bubbles: true }))"
      val displayAfter = (ms: Int) =>
        page.evalString(s"new Promise(done => setTimeout(() => done(document.getElementById('room-tooltip').style.display), $ms))")
      page.eval(touch("touchstart") + "; " + touch("touchend"))
      displayAfter(700) should not be "block"
      page.eval(touch("touchstart"))
      page.waitFor("document.getElementById('room-tooltip').style.display === 'block'")
      page.waitFor("document.getElementById('room-tooltip').style.display === 'none'")
    }
  }

  "the IMDb pill on Android Chrome" should "open the IMDb app through its intent:// link instead of the web page" in {
    onPath("/") { page =>
      val imdb = "#film-grid a.rating-imdb[href*=\"/title/tt\"]"
      page.evalBool(s"__sharedScripts.clickPrevented('$imdb')") shouldBe false
      page.send("Emulation.setUserAgentOverride", Json.obj("userAgent" ->
        "Mozilla/5.0 (Linux; Android 14; Pixel 7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0.0.0 Mobile Safari/537.36"))
      page.reload()
      page.evalBool(s"__sharedScripts.clickPrevented('$imdb')") shouldBe true
    }
  }

  "the Copy-link button" should "say it copied, then go back to its own label" in {
    onPath("/") { page =>
      val button = "document.querySelector('[onclick^=\"copyFilterLinkToClipboard\"]')"
      val label = page.evalString(s"$button.textContent")
      page.eval(s"$button.click()")
      page.waitFor(s"$button.textContent === t('nav.copied')")
      page.waitFor(s"$button.textContent === ${jsString(label)}")
    }
  }

  it should "copy through the old execCommand path where there is no clipboard API" in {
    onPath("/") { page =>
      val button = "document.querySelector('[onclick^=\"copyFilterLinkToClipboard\"]')"
      page.eval("Object.defineProperty(navigator, 'clipboard', { value: undefined, configurable: true })")
      page.eval(s"$button.click()")
      page.evalBool(s"$button.textContent === t('nav.copied')") shouldBe true
      page.evalBool("document.querySelectorAll('textarea').length === 0") shouldBe true
    }
  }

  // A tab coming back to the foreground retries every poster that gave up, from
  // its primary URL and the start of the backoff — as the iOS app does on
  // returning to the foreground.
  "returning to the tab" should "restart a failed poster's chain from its primary, the backoff reset" in {
    onPath("/") { page =>
      page.eval("var img = document.querySelector('img[data-original-src]'); img.dataset.retryAttempt = '3'; img.dataset.retryGen = '2'; img.dataset.fallbackIndex = '1'")
      page.eval("document.dispatchEvent(new Event('visibilitychange'))")
      page.evalString("var img = document.querySelector('img[data-original-src]'); [img.dataset.retryAttempt, img.dataset.retryGen, String(img.dataset.fallbackIndex)].join('|')") shouldBe
        "0|3|undefined"
      page.evalBool("var img = document.querySelector('img[data-original-src]'); img.getAttribute('src') === img.dataset.originalSrc + (img.dataset.originalSrc.includes('?') ? '&' : '?') + '_kinowo_t=3'") shouldBe true
    }
  }

  // IMDb rating badges deep-link into the IMDb app on Android Chrome via an
  // `intent://` URL with a `browser_fallback_url`; every other surface (iOS,
  // desktop, Firefox Android) keeps the plain https anchor. The decision lives
  // in two pure helpers exported from shared.js — assert their exact output so
  // the tt-id extraction, the encoded fallback, and the UA gating can't drift.
  "imdbIntentUrl" should "build the intent:// deep link with an encoded web fallback" in {
    onPath("/") { page =>
      page.evalString("imdbIntentUrl('https://www.imdb.com/title/tt1234567/')") shouldBe
        "intent://title/tt1234567#Intent;scheme=imdb;package=com.imdb.mobile;" +
        "S.browser_fallback_url=https%3A%2F%2Fwww.imdb.com%2Ftitle%2Ftt1234567%2F;end"
    }
  }

  it should "return null for a URL without an IMDb title id" in {
    onPath("/") { page =>
      page.evalBool("imdbIntentUrl('https://www.filmweb.pl/film/Foo-2026-123') === null") shouldBe true
      page.evalBool("imdbIntentUrl('') === null") shouldBe true
    }
  }

  // A source we hold a link for but no rating yet (a new release) renders a rating-less pill: the same
  // anchor and classes as a rated one, the source's short name for the score, the source page as its link and an
  // accessible "no rating yet" label. The fixture corpus carries both kinds.
  "A rating-less rating pill" should "link the source page, carry the label and its short name, beside unchanged rated pills" in {
    onPath("/") { page =>
      def count(selector: String) = page.evalInt(s"document.querySelectorAll('$selector').length")
      count("""a.rating-fw[aria-label="Filmweb – brak oceny"][title="Filmweb – brak oceny"]""") should be > 0
      count("""a.rating-imdb[aria-label="IMDb – brak oceny"][title="IMDb – brak oceny"]""") should be > 0
      // every rating-less pill links its own page (never Filmweb's search page), shows only its coloured label tab (no score tab) and is a tap target
      page.evalBool(
        """[...document.querySelectorAll('a.rating-fw[aria-label], a.rating-imdb[aria-label]')].every(a =>
          |  /^https:\/\/www\.(filmweb\.pl\/film\/|imdb\.com\/title\/tt)/.test(a.getAttribute('href')) &&
          |  a.target === '_blank' && a.getAttribute('rel') === 'nofollow noopener' &&
          |  a.querySelector('[class$="-value"]') === null && a.textContent.trim() === (a.classList.contains('rating-fw') ? 'FW' : 'IMDb'))""".stripMargin
      ) shouldBe true
      // the label follows the page language, with the visible text unchanged
      for ((lang, imdb, filmweb) <- Seq(
             ("de", "IMDb – noch keine Bewertung", "Filmweb – noch keine Bewertung"),
             ("en", "IMDb, no rating yet", "Filmweb, no rating yet"),
             ("es", "IMDb – sin valoración todavía", "Filmweb – sin valoración todavía"))) {
        page.eval(s"applyLanguage('$lang')")
        count(s"""a.rating-imdb[aria-label="$imdb"][title="$imdb"]""") should be > 0
        count(s"""a.rating-fw[aria-label="$filmweb"][title="$filmweb"]""") should be > 0
        page.evalBool("""[...document.querySelectorAll('a.rating-fw[aria-label]')].every(a => a.textContent.trim() === 'FW')""") shouldBe true
      }
      // rated pills are unchanged: a score, no label
      count("a.rating-imdb:not([aria-label])") should be > 0
      page.evalBool(
        """[...document.querySelectorAll('a.rating-imdb:not([aria-label]), a.rating-fw:not([aria-label])')].every(a =>
          |  /\d\.\d/.test(a.textContent))""".stripMargin
      ) shouldBe true
    }
  }

  "isAndroidChrome" should "match Android Chrome but not iOS, desktop, or Firefox Android" in {
    onPath("/") { page =>
      val androidChrome = "Mozilla/5.0 (Linux; Android 14; Pixel 9a) AppleWebKit/537.36 " +
        "(KHTML, like Gecko) Chrome/126.0.0.0 Mobile Safari/537.36"
      val firefoxAndroid = "Mozilla/5.0 (Android 14; Mobile; rv:127.0) Gecko/127.0 Firefox/127.0"
      val iphone = "Mozilla/5.0 (iPhone; CPU iPhone OS 18_0 like Mac OS X) AppleWebKit/605.1.15 " +
        "(KHTML, like Gecko) Version/18.0 Mobile/15E148 Safari/604.1"
      val desktop = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 " +
        "(KHTML, like Gecko) Chrome/126.0.0.0 Safari/537.36"
      def call(ua: String) = s"isAndroidChrome(${Json.stringify(JsString(ua))})"
      page.evalBool(call(androidChrome)) shouldBe true
      page.evalBool(call(firefoxAndroid)) shouldBe false
      page.evalBool(call(iphone)) shouldBe false
      page.evalBool(call(desktop)) shouldBe false
    }
  }

  // Drives the real inline-handler path the navbar uses: a `.auth-menu` div
  // whose `onclick` attribute is exactly `toggleAuthMenu(event)`. A genuine
  // click must toggle `.open` without throwing — before the fix this raised an
  // uncaught ReferenceError and the menu never opened.
  it should "toggle the auth menu open on a real click through the inline onclick" in {
    onPath("/") { page =>
      val opened = page.evalBool("__navbar.clickInlineAuthMenu()")
      opened shouldBe true
    }
  }

  // ── Delegated event handlers tolerate non-Element targets ──────────────
  //
  // Regression for the Sentry-reported `e.target.closest is not a function`
  // crash on Chrome Mobile. Browsers can dispatch click / mouseover /
  // touchstart with `e.target` being something other than an Element
  // (Text node, Document, etc.) — the handlers must `instanceof Element`-
  // gate before calling `.closest()` or the whole page chain throws.
  //
  // Hard to reproduce the exact mobile path in CDP, so the test drives the
  // failure mode directly: it dispatches a real Event whose target ends up
  // as `document` (no `.closest`) and asserts the handlers neither throw
  // nor leave the tooltip half-shown.

  "delegated handlers" should "tolerate a click event whose target isn't an Element" in {
    onPath("/") { page =>
      val ok = page.evalBool("__dom.dispatchesOnDocument(new MouseEvent('click', { bubbles: false }))")
      ok shouldBe true
    }
  }

  it should "tolerate a mouseover event whose target isn't an Element" in {
    onPath("/") { page =>
      val ok = page.evalBool("__dom.dispatchesOnDocument(new MouseEvent('mouseover', { bubbles: false }))")
      ok shouldBe true
    }
  }

  it should "tolerate a touchstart event whose target isn't an Element" in {
    onPath("/") { page =>
      val ok = page.evalBool("__dom.dispatchesOnDocument(new Event('touchstart', { bubbles: false }))")
      ok shouldBe true
    }
  }

  // ── / page filters ───────────────────────────────────────────────────────

  "the / page" should "carry the city's whole repertoire at first paint" in {
    onPath("/") { page =>
      // THE DOCUMENT IS THE REPERTOIRE. Every film the city will show is a card
      // in the HTML the server sent, so every day the pills offer is answerable
      // from what is already here — no second request, no day that cannot be
      // shown yet, no pill that has to say it is still loading.
      //
      // A listing that shipped today alone and swapped the rest in after first
      // paint fails here as a card count short of the corpus.
      page.evalInt("document.querySelectorAll('.col[data-title]').length") shouldBe corpusFilmCount
    }
  }

  "the / page search input" should "filter visible film cards by title substring" in {
    onPath("/") { page =>
      // Pin the date filter to 'anytime' so the assertion below depends
      // ONLY on the search input. The page's default `<select>` value
      // is "Dzisiaj" (today, the first <option>), which makes
      // visibility a function of the browser's wall-clock — a card
      // whose last showing falls before the live wall-clock date drops
      // out of the visible set. The fixture's screenings are anchored
      // to a fixed `now = 2026-06-08`, but `dateBounds()` reads the
      // live `new Date()`, so without this pin the test silently
      // regresses each day past a fixture-card's last showtime.
      pinDateFilterAnytime(page)

      val totalCards = page.evalInt("document.querySelectorAll('.col[data-title]').length")
      totalCards should be > 5

      // "Straszny film" matches exactly two distinct cards in the 08-06-2026
      // Poznań corpus: the regular Polish row ("Straszny film") and its
      // Ukrainian-dub sibling ("Straszny film ukraiński dubbing"), which
      // TitleNormalizer keeps as its own card. Asserting exactly 2 catches a
      // regression where the search over-matches (folds an unrelated title in)
      // or under-matches (drops one of the two rows). (Was "Diabeł"/3 against
      // the old Prada corpus; Prada left cinemas and now has a single card.)
      page.eval("document.getElementById('search-input').value = 'Straszny film'; applyFilters()")
      val matchingCards = visibleCardCount(page)
      matchingCards shouldBe 2
      page.evalBool("__grid.titlesContain('straszny film')") shouldBe true
    }
  }

  it should "show every previously-visible card again after clearing the search input" in {
    onPath("/") { page =>
      // Same wall-clock-stability reasoning as the previous test: pin
      // the date filter so the baseline + post-clear counts depend
      // only on the search input.
      pinDateFilterAnytime(page)

      val baselineVisible = visibleCardCount(page)
      page.eval("document.getElementById('search-input').value = 'Straszny film'; applyFilters()")
      page.eval("document.getElementById('search-input').value = '';             applyFilters()")
      visibleCardCount(page) shouldBe baselineVisible
    }
  }

  // The search matches a film's original title and its romanisation too (`data-search-titles`,
  // server-side `SearchTitles`), and looks through EVERY day: "Milczenie owiec" (The Silence of
  // the Lambs) has no showing on the fixture's today, 2026-06-08.
  it should "find a film by its original title, or its romanisation, on any day" in {
    onPath("/") { page =>
      page.eval("pickDay('today')")
      page.eval("__grid.search('silence of the lambs')")
      page.evalString("__grid.titleOrder()") shouldBe "Milczenie owiec"
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "anytime"

      // 大红灯笼高高挂, Zhang Yimou's original title, typed as itself and as ICU's pinyin.
      for query <- Seq("大红灯笼", "gao gao gua") do {
        page.eval(s"__grid.search('$query')")
        withClue(s"searching '$query': ") {
          page.evalString("__grid.titleOrder()").split('|') should contain ("Zawieście czerwone latarnie")
        }
      }
    }
  }

  it should "draw the days the search brought in lighter than the day it began on" in {
    onPath("/") { page =>
      page.eval("pickDay('today')")
      val today = page.evalString("dateBounds().today")
      page.eval("__grid.search('straszny film')")
      withClue(s"today is $today; plain rows ${page.evalString("__grid.shownDayRows(false).join()")}: ") {
        page.evalBool("__grid.shownDayRows(false).length > 0 && __grid.shownDayRows(false).every(d => d === dateBounds().today)") shouldBe true
        page.evalBool("__grid.shownDayRows(true).length > 0 && __grid.shownDayRows(true).every(d => d !== dateBounds().today)") shouldBe true
      }
      // Lighter means lighter: the pill on an added day is not the listing's own colour.
      page.evalString("getComputedStyle(document.querySelector('.date-group.outside-day .badge-time')).backgroundColor") shouldBe "rgb(77, 77, 130)"
    }
  }

  it should "go back to the day it began on when cleared" in {
    onPath("/") { page =>
      page.eval("pickDay('tomorrow')")
      page.waitFor("new URL(location.href).searchParams.get('date') === 'tomorrow'")
      page.eval("__grid.search('straszny')")
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
      page.eval("__grid.search('')")
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "tomorrow"
      page.evalInt("document.querySelectorAll('.date-group.outside-day').length") shouldBe 0
    }
  }

  it should "filter by a day picked while it runs, by each day picked after, and keep the last when cleared" in {
    onPath("/") { page =>
      page.eval("pickDay('today')")
      page.eval("__grid.search('straszny')")
      // A pill slides the grid there; the committed `?date=` is the settle signal.
      page.eval("pickDay('tomorrow')")
      page.waitFor("new URL(location.href).searchParams.get('date') === 'tomorrow'")
      page.evalBool("__grid.shownDates().length > 0 && __grid.shownDates().every(d => d === dateBounds().tomorrow)") shouldBe true
      // A picked day shows only itself: nothing is drawn lighter any more.
      page.evalInt("document.querySelectorAll('.date-group.outside-day').length") shouldBe 0
      page.eval("pickDay('week')")
      page.waitFor("new URL(location.href).searchParams.get('date') === 'week'")
      page.eval("__grid.search('')")
      page.evalString("document.getElementById('date-filter').value") shouldBe "week"
    }
  }

  it should "search every day from the link's day when the page opens on a shared query" in {
    onPath("/?q=straszny&date=tomorrow") { page =>
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
      page.eval("__grid.search('')")
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
    }
  }

  // A reload starts with an empty search, so the URL must not strand it on the search's "All".
  it should "keep the searched-from day in the URL while the search shows every day" in {
    onPath("/") { page =>
      page.eval("pickDay('tomorrow')")
      page.waitFor("new URL(location.href).searchParams.get('date') === 'tomorrow'")
      page.eval("__grid.search('straszny')")
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
      page.evalString("new URL(location.href).searchParams.get('date')") shouldBe "tomorrow"
      // A picked day is the listing's own: that one the URL carries.
      page.eval("pickDay('week')")
      page.waitFor("new URL(location.href).searchParams.get('date') === 'week'")
    }
  }

  /**
   * iOS Safari auto-zooms when focus lands on an input whose font-size is
   * below 16px — and the navbar search is intentionally ~12.5px (see
   * `--navbar-fs` in `_sharedStyles`). The robust fix is PREVENTION, not
   * correction: while the field is focused we pin `maximum-scale=1` on the
   * viewport meta so iOS never zooms in the first place; on blur we drop it so
   * pinch-zoom works everywhere else.
   *
   * Why prevention over the earlier on-blur "undo the zoom" approach: undoing
   * an already-applied zoom proved unreliable on real MobileSafari, and the
   * behaviour can't be reproduced in any local automation (Playwright WebKit
   * doesn't model iOS focus-zoom; the Simulator can't be tap-driven into it).
   * The meta-pinning MECHANISM, by contrast, is pure DOM and fully testable.
   */
  it should "pin maximum-scale=1 on the viewport while the search input is focused" in {
    onPath("/") { page =>
      val base = page.evalString("document.querySelector('meta[name=viewport]').getAttribute('content')")
      withClue("baseline meta should be zoomable (no maximum-scale): ") {
        base should not include "maximum-scale"
      }

      page.eval("document.getElementById('search-input').dispatchEvent(new Event('focus'))")
      val focused = page.evalString("document.querySelector('meta[name=viewport]').getAttribute('content')")
      withClue(s"viewport while focused was [$focused]: ") {
        focused should include("maximum-scale=1")
      }
    }
  }

  it should "restore the zoomable viewport when the search input blurs" in {
    onPath("/") { page =>
      val base = page.evalString("document.querySelector('meta[name=viewport]').getAttribute('content')")
      page.eval("document.getElementById('search-input').dispatchEvent(new Event('focus'))")
      page.eval("document.getElementById('search-input').dispatchEvent(new Event('blur'))")
      val restored = page.evalString("document.querySelector('meta[name=viewport]').getAttribute('content')")
      withClue(s"viewport after blur was [$restored]: ") {
        restored shouldBe base
        restored should not include "maximum-scale"
      }
    }
  }

  /**
   * On mobile portrait the search field is a floating pill pinned to the
   * viewport bottom (`position: fixed; bottom: …`). iOS Safari's on-screen
   * keyboard shrinks only the VISUAL viewport, not the LAYOUT viewport the pill
   * is pinned to — so without help the pill (and the text you're typing) hides
   * BEHIND the keyboard once results filter and the page settles. The fix feeds
   * the keyboard's height (measured off `window.visualViewport`) into the
   * `--keyboard-inset` custom property that the pill's `bottom` adds, lifting it
   * above the keyboard.
   *
   * Headless Chrome has no on-screen keyboard, so — as with the focus-zoom test
   * above — we exercise the DOM MECHANISM, not the real keyboard: stub a shrunk
   * `visualViewport`, drive the tracker, and assert the pill's resolved `bottom`
   * grows by exactly the stubbed inset. Fails before the fix (the `bottom` calc
   * ignores `--keyboard-inset`, so the pill never moves).
   */
  it should "lift the floating search pill above the on-screen keyboard by the visual-viewport inset" in {
    onPath("/") { page =>
      // 500 × 896 portrait → the ≤575px floating-pill CSS is active.
      page.send("Emulation.setDeviceMetricsOverride", play.api.libs.json.Json.obj(
        "width" -> 500, "height" -> 896, "deviceScaleFactor" -> 1.0, "mobile" -> false
      ))

      def pillBottomPx: Double =
        page.evalString(
          "String(parseFloat(getComputedStyle(document.querySelector('.navbar-search')).bottom))"
        ).toDouble

      val base = pillBottomPx   // keyboard closed → inset 0 → just the 8px offset

      // Simulate the keyboard stealing 300px off the bottom of the visual
      // viewport, focus the field, and run the tracker.
      page.eval("__navbar.openKeyboard(300)")

      val insetVar = page.evalString(
        "getComputedStyle(document.documentElement).getPropertyValue('--keyboard-inset').trim()"
      )
      val lifted = pillBottomPx

      withClue(s"--keyboard-inset=[$insetVar] base=$base lifted=$lifted ") {
        insetVar shouldBe "300px"
        (lifted - base) shouldBe 300.0 +- 1.0
      }

      // Restore the real visual viewport, clear the inset, blur, reset metrics.
      page.eval("__navbar.closeKeyboard()")
      page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())
    }
  }

  /** Switch the date filter to "Kiedykolwiek" (anytime) and re-run
   *  `applyFilters()` so the visible-card set no longer depends on the
   *  browser's wall-clock relative to the fixture's recorded dates. */
  private def pinDateFilterAnytime(page: CdpPage): Unit =
    page.eval("document.getElementById('date-filter').value = 'anytime'; applyFilters()")

  // The Filtry submenu panels (country/genre/director/cast/room) are now built
  // lazily on first Filtry-open, not at boot. Tests that read those lists
  // directly must open Filtry first to trigger the build.
  private def openFiltry(page: CdpPage): Unit =
    page.eval("document.getElementById('format-filter-btn').click()")

  // ── Hidden-films modal search ────────────────────────────────────────────

  "the hidden-films modal search input" should "filter listed titles by substring as the user types" in {
    onPath("/") { page =>
      // Seed a handful of hidden films directly via localStorage so the
      // modal has something to filter. Reload picks up the new state.
      val seeded = """["Diabeł ubiera się u Prady 2","Avatar","Cars"]"""
      page.eval(s"localStorage.setItem('hiddenFilms:pl', ${jsString(seeded)})")
      page.reload()
      page.eval("openHiddenModal()")
      page.evalInt("document.querySelectorAll('#hidden-modal-list .panel-item').length") shouldBe 3

      page.eval("document.getElementById('hidden-modal-search').value = 'avat'; filterHiddenModal()")
      page.evalInt(
        "[...document.querySelectorAll('#hidden-modal-list .panel-item')].filter(i => i.style.display !== 'none').length"
      ) shouldBe 1
      page.evalString(
        "document.querySelector('#hidden-modal-list .panel-item:not([style*=\"none\"])').textContent"
      ) shouldBe "Avatar"
    }
  }

  it should "reset the search box so reopening shows the full list" in {
    onPath("/") { page =>
      val seeded = """["Avatar","Cars"]"""
      page.eval(s"localStorage.setItem('hiddenFilms:pl', ${jsString(seeded)})")
      page.reload()
      page.eval("openHiddenModal()")
      page.eval("document.getElementById('hidden-modal-search').value = 'avat'; filterHiddenModal()")
      page.eval("closeHiddenModal()")

      page.eval("openHiddenModal()")
      page.evalString("document.getElementById('hidden-modal-search').value") shouldBe ""
      page.evalInt(
        "[...document.querySelectorAll('#hidden-modal-list .panel-item')].filter(i => i.style.display !== 'none').length"
      ) shouldBe 2
    }
  }

  // ── Mobile navbar layout ─────────────────────────────────────────────────
  //
  // CSS-driven layout regression for the mobile (≤ 575 px) two-row
  // navbar. Resizes the tab to an iPhone-ish width via CDP's
  // `Emulation.setDeviceMetricsOverride`, then reads
  // `getBoundingClientRect()` on each navbar item to assert the
  // physical layout matches the spec:
  //
  //   one row: [logo+tabs] … [day pills] [filtry] [auth]
  //
  // Search is NOT on this row on portrait phones — it floats as a pill pinned
  // to the bottom of the viewport (see the portrait floating-pill CSS), so the
  // test asserts it sits BELOW the navbar instead of between day pills and
  // Filtry.
  //
  // Why this test exists: the orders + `margin-left: auto` + the
  // `flex-wrap: nowrap` single-row layout are subtle — easy to break with
  // an unrelated edit. Asserting on rendered geometry catches a regression
  // that snapshot diffs alone wouldn't (the markup can look fine but
  // the visual layout flips).

  "the mobile navbar (≤ 575 px)" should "keep day pills, filtry and auth on one row, with search floating below" in {
    onPath("/") { page =>
      // 500 × 896 — widest mobile viewport (below the 576 px breakpoint
      // where the mobile media-query stops applying). Picked because
      // headless Chrome on the CI image renders Linux-fallback fonts
      // ~3 % wider than macOS Chrome locally — at 414 the navbar
      // cluster [logo+tabs] [search] [auth] just barely overflows
      // there, wrapping auth to its own row and tripping the
      // assertion. 500 gives ~80 px headroom over the cluster's
      // natural width on either platform.
      // `mobile: true` switches CDP's emulation to mobile mode, which
      // on Linux headless Chrome ignores the width override; staying
      // desktop-shaped (`mobile: false`, dpr 1.0) applies cleanly.
      page.send("Emulation.setDeviceMetricsOverride", play.api.libs.json.Json.obj(
        "width" -> 500, "height" -> 896, "deviceScaleFactor" -> 1.0, "mobile" -> false
      ))
      // The override triggers a re-layout but doesn't always re-fire
      // applyFilters etc.; wait for the resize listeners to settle.
      page.awaitRenderedFrame()
      // beforeAll renders the corpus with `oauthProviders = Set.empty`,
      // which leaves `<div class="navbar-auth">` empty. An empty flex item
      // has zero size and its `getBoundingClientRect` reports a degenerate
      // position that doesn't reflect production. On mobile the only auth
      // control the navbar shows is the LOGGED-IN avatar pill — the
      // signed-out "Zaloguj" button is hidden below 576 px (it lives in the
      // navbar on desktop only). So inject the avatar pill (mirroring what
      // `buildAuthMenu` hydrates in) to exercise the realistic
      // logged-in mobile navbar; `.auth-name` hides at this width but the
      // `.auth-menu` pill itself stays visible.
      page.eval("__navbar.addAvatarPill()")

      def rect(sel: String): (Double, Double) =
        page.eval(s"__dom.topLeft(${jsString(sel)})").as[Seq[Double]] match {
          case Seq(t, l) => (t, l)
        }
      val (searchTop, _         ) = rect(".navbar-search")
      val (authTop,   authLeft  ) = rect(".navbar-auth")
      val (dateTop,   dateLeft  ) = rect(".navbar-date")
      val (filtryTop, filtryLeft) = rect(".navbar-filtry")
      val navBottom = page.evalString(
        "String(document.querySelector('.navbar').getBoundingClientRect().bottom)"
      ).toDouble

      val viewportWidth = page.evalInt("window.innerWidth")
      // The in-row controls — day pills, Filtry and auth — share one row
      // (4 px tolerance for sub-pixel + line-height variance), laid out
      // left-to-right: day pills → Filtry → auth. Search is NOT in this row:
      // on portrait it floats as a pill pinned to the bottom of the viewport,
      // below the navbar.
      withClue(s"viewport=$viewportWidth searchTop=$searchTop navBottom=$navBottom auth=($authTop,$authLeft) date=($dateTop,$dateLeft) filtry=($filtryTop,$filtryLeft) ") {
        viewportWidth shouldBe 500
        math.abs(dateTop   - authTop) should be < 4.0
        math.abs(filtryTop - authTop) should be < 4.0
        dateLeft   should be < filtryLeft
        filtryLeft should be < authLeft
        searchTop  should be > navBottom
      }

      // Filtry icon is fixed-width — piling on every active filter the
      // navbar can carry must NOT change its footprint (it's an icon, not
      // a growing text label), so it stays next to date on its row instead
      // of being pushed onto a row of its own.
      page.eval("__navbar.setEveryFilter()")
      page.awaitRenderedFrame()
      val (dateTop2,   _) = rect(".navbar-date")
      val (filtryTop2, _) = rect(".navbar-filtry")
      withClue(s"after filters: dateTop=$dateTop2 filtryTop=$filtryTop2") {
        math.abs(dateTop2 - filtryTop2) should be < 4.0
      }
      // …and the funnel lights (accent active state) once axes are set.
      page.evalBool("document.getElementById('format-filter-btn').classList.contains('filters-active')") shouldBe true

      // Reset emulation so the next test starts at the default viewport.
      page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())
    }
  }

  // ── Mobile-scale invariants across common phone widths ───────────────────
  //
  // Sweeps the navbar-bearing listing page (`/`) through seven
  // phone-class viewports and asserts two structural invariants:
  //
  //   1. The navbar stays on ONE row. Visible flex children of
  //      `.navbar` are bucketed by their `getBoundingClientRect().top`;
  //      the distinct bucket count = the row count. Exactly 1 means
  //      `flex-wrap: nowrap` held and nothing wrapped or overflowed.
  //
  //   2. No child extends past the navbar's right edge. Catches the
  //      case where a long label (e.g. a Filtry button decorated with
  //      every active filter) would push the row's last item past the
  //      viewport.
  //
  // This exists because the layout was previously assembled out of
  // ~15 per-property `clamp(min, vw-formula, max)` rules — each with
  // its own cap viewport. The refactor collapsed every per-mobile size
  // to `calc(BASE * var(--mobile-scale))` against one shared scale
  // variable; this test pins the resulting layout against regressions
  // on the listing page.

  // Common phone viewports (CSS px). 360 = Samsung Galaxy S10/S20/S22
  // + the narrowest Android in current circulation; 375 = iPhone SE
  // 2/3 + iPhone 12 mini; 390 = iPhone 12/13/14/15; 412 = Pixel 6/7/8;
  // 430 = iPhone 14/15/16/17 Pro Max; 540 = a wider phone landscape /
  // small tablet portrait; 575 = the @@media breakpoint top, where the
  // mobile rules hand back to the desktop defaults.
  //
  // 320 px (iPhone SE 1st gen) is included: the single-row navbar fits
  // even there because search floats out of the row into the bottom pill
  // (portrait), leaving the logo, day pills + arrows, Filtry and auth to
  // share the one row.
  private val MobileViewports = Seq(320, 360, 375, 390, 412, 430, 540, 575)

  for path <- Seq("/") do {
    s"the mobile navbar on $path" should "stay on one row with zero horizontal overflow at every common phone width" in {
      onPath(path) { page =>
        pinDeterministicFont(page)
        // No auth pill is injected here on purpose: an anonymous visitor on
        // a mobile viewport has an EMPTY `.navbar-auth` slot — the "Zaloguj"
        // button is hidden below 576 px (it lives in the navbar on desktop
        // only), so the realistic mobile-anonymous navbar carries no auth
        // control. The empty zero-width slot is skipped in the row count
        // below, exactly as in production. (The logged-in mobile case — an
        // avatar pill in the slot — is covered by the "one row in that
        // order" test above; the desktop sweep injects the Zaloguj button,
        // which stays visible there.)

        // Snapshot the layout invariants once per viewport and assert
        // afterwards so a failure prints the full table of (width, rows,
        // overflowPx) for every viewport, not just the first one to fail.
        case class Row(width: Int, rows: Int, overflow: Int, scale: Double)
        val measured: Seq[Row] = MobileViewports.map { w =>
          page.setViewport(w, 800)
          // CDP's setDeviceMetricsOverride triggers a relayout, but
          // resize-listeners and font-driven flex-shrink can settle on a
          // second tick — past a rendered frame they have.
          page.awaitRenderedFrame()

          // Skip zero-size slots (empty anonymous auth) AND the floating
          // search pill: on portrait it's `position:fixed`, lifted out of the
          // navbar flow as a bottom overlay, so it's not a row member and its
          // top sits well below the row — counting it would always read as a
          // second row.
          val rowCount = page.evalInt("__navbar.rows(true)")
          val overflowPx = page.evalInt("__navbar.overflow()")
          // Sanity: --mobile-scale is monotone-nondecreasing in viewport
          // and lands exactly on 1.0 at the breakpoint top.
          // `getComputedStyle.getPropertyValue` returns the *declared* CSS
          // expression (the literal `clamp(...calc(...)...)`) for unregistered
          // custom properties — not the resolved number — so reading the
          // var via a `<div style="width: calc(1000px * var(--mobile-scale))">`
          // probe and dividing the rendered width by 1000 is the way to
          // get the browser's evaluated scale as a Double.
          //
          // Falls back to a content-block + display: block on Chrome 108–128
          // where the fixed-position visibility-hidden probe resolves the
          // calc'd width to 0. The fallback probe lives inside a real
          // grid cell so layout has the parent context required to
          // resolve `100vw`-relative clamps; reading by `clientWidth`
          // (which the var-style probe uses) succeeds across every
          // matrix Chrome version.
          val scale = page.eval("__navbar.mobileScale()").as[Double]
          Row(w, rowCount, overflowPx, scale)
        }

        // Reset emulation so a later test doesn't inherit the last
        // viewport from this loop.
        page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())

        // Print the table for the test log — matches the project rule
        // that investigation scripts print what they touched.
        val table = measured.map(r =>
          f"  ${r.width}%3d px → rows=${r.rows}  overflow=${r.overflow}%3d px  scale=${r.scale}%.3f"
        ).mkString("\n")
        info(s"$path layout sweep:\n$table")

        withClue(s"$path layout sweep:\n$table\n") {
          all (measured.map(_.rows))     shouldBe 1
          all (measured.map(_.overflow)) shouldBe 0
          // Scale boundary: 1.0 at the 575 px breakpoint top. At the
          // narrow end the analytic floor is 0.85 at viewport ≤ 320,
          // but the sweep starts at 360 so the head value here is the
          // formula's evaluation at 360, not the floor. The durable
          // invariant is "monotone non-decreasing across the sweep and
          // lands on 1.0 at 575" — not byte-exact equality with the
          // analytical value at any specific width.
          //
          // The scale probe is unreliable on Chrome 108–128 (the
          // browsers in the matrix below 'stable'): those builds
          // resolve `calc(1000px * var(--mobile-scale))` to invalid,
          // and the probe div falls back to `width: auto` (= viewport
          // width). Detect that fallback (scale ≈ viewport / 1000) and
          // skip the scale-specific assertions on those browsers —
          // the rows / overflow checks above already cover the
          // user-visible layout invariant. Production CSS on those
          // Chrome versions still works; only the test-time probe
          // can't read the resolved scale back out.
          val probeOk = measured.forall { r =>
            r.scale > 0 && r.scale <= 1.01 && math.abs(r.scale - r.width / 1000.0) > 0.05
          }
          if probeOk then {
            measured.last.scale shouldBe (1.0 +- 0.001)
            measured.map(_.scale) shouldBe sorted
          } else {
            info(s"--mobile-scale probe unreliable on this Chrome — skipping scale assertion. " +
                 s"Saw scales=${measured.map(_.scale)}")
          }
        }
      }
    }
  }

  // ── /movie cinema fold ────────────────────────────────────────────────────
  //
  // ── /movie cinema fold + showings filter ──────────────────────────────────
  //
  // A big-city film plays 60+ venues a day, and /movie listed every one of them
  // TWICE — once as a link pill under the title, once per date in the showings
  // tree. The PILL ROW folds at ten behind an unfold button. The SHOWINGS TREE
  // does not fold: it renders every cinema, and what narrows it is the
  // visitor's own Filtry selection, applied by `applyFilters` in
  // `film.scala.html` off shared.js's `disabledCinemas`.
  //
  // `/movie-many` serves a 12-cinema render so both behaviours have something
  // to bite on (the Poznań fixture corpus never reaches ten).

  private def visibleCinemaGroups(page: CdpPage): Int =
    page.evalInt("[...document.querySelectorAll('.cinema-group')].filter(g => g.offsetParent !== null).length")

  private def visibleCinemaLinks(page: CdpPage): Int =
    page.evalInt("[...document.querySelectorAll('.cinema-link')].filter(a => a.offsetParent !== null).length")

  /** `/movie-many` with a clean filter selection. localStorage is per-ORIGIN,
   *  not per-tab, so without this a test that switches cinemas off hands its
   *  selection to whichever test opens the page next — and the failure lands
   *  over there, on an assertion that looks unrelated. */
  private def onFilmMany(body: CdpPage => Any): Unit =
    onPath("/movie-many") { page => clearLocalStorage(page); body(page) }

  private def onFilmOtherCities(body: CdpPage => Any): Unit =
    onPath("/movie-other-cities")(body)

  /** Switch off `count` of the film's cinemas the way the Filtry sheet does —
   *  by display name into `disabledCinemas` — and re-run the page's filter.
   *  Returns the names switched off. */
  private def disableCinemas(page: CdpPage, count: Int): Seq[String] =
    page.eval(s"__film.disableCinemas($count)").as[Seq[String]]

  "the /movie showings tree" should "render every cinema of a date, unfolded and with no button" in {
    onFilmMany { page =>
      page.evalInt("document.querySelectorAll('.cinema-group').length") shouldBe 12
      visibleCinemaGroups(page)                                         shouldBe 12
      // The only button on the page belongs to the pill row above.
      page.evalInt("document.querySelectorAll('.date-group .cinemas-more').length") shouldBe 0
    }
  }

  it should "hide exactly the cinemas switched off in Filtry" in {
    onFilmMany { page =>
      val off = disableCinemas(page, 4)

      visibleCinemaGroups(page) shouldBe 8
      // Hidden are the ones named, not merely four of them.
      page.eval("__film.hiddenGroups()").as[Seq[String]] should contain theSameElementsAs off
    }
  }

  it should "come back when the cinema is switched on again" in {
    onFilmMany { page =>
      disableCinemas(page, 4)
      visibleCinemaGroups(page) shouldBe 8

      page.eval("localStorage.setItem('disabledCinemas', '[]'); applyFilters()")
      visibleCinemaGroups(page) shouldBe 12
    }
  }

  it should "take the date header down with the last of its cinemas" in {
    onFilmMany { page =>
      // `/movie-many` seats all 12 on ONE date, so switching every one off
      // must leave no bare date label behind.
      disableCinemas(page, 12)

      visibleCinemaGroups(page) shouldBe 0
      page.evalInt("[...document.querySelectorAll('.date-group')].filter(g => g.offsetParent !== null).length") shouldBe 0
      // …and the visitor is told why the section is empty.
      page.evalBool("document.getElementById('showings-empty').offsetParent !== null") shouldBe true
    }
  }

  it should "keep the empty state hidden while any cinema survives the filter" in {
    onFilmMany { page =>
      page.evalBool("document.getElementById('showings-empty').offsetParent === null") shouldBe true
      disableCinemas(page, 11)
      page.evalBool("document.getElementById('showings-empty').offsetParent === null") shouldBe true
    }
  }

  "the /movie cinema fold" should "show the first ten cinema-link pills under the title and hide the rest" in {
    onFilmMany { page =>
      page.evalInt("document.querySelectorAll('.cinema-link').length")        shouldBe 12
      page.evalInt("document.querySelectorAll('.cinema-link.folded').length") shouldBe 2
      visibleCinemaLinks(page)                                                shouldBe 10
    }
  }

  it should "unfold the cinema-link pills without disturbing the showings tree" in {
    onFilmMany { page =>
      page.eval("document.querySelector('.cinemas-more').click()")
      page.waitFor("document.querySelectorAll('.cinema-link.folded').length === 0")

      visibleCinemaLinks(page)  shouldBe 12
      visibleCinemaGroups(page) shouldBe 12
      page.evalBool("document.querySelector('.cinemas-more').offsetParent === null") shouldBe true
    }
  }

  it should "hide the pills of cinemas switched off in Filtry" in {
    onFilmMany { page =>
      val off = disableCinemas(page, 4)

      page.eval("__film.filteredLinks()").as[Seq[String]] should contain theSameElementsAs off
    }
  }

  it should "count the fold off the cinemas that SURVIVE the filter, not the raw first ten" in {
    onFilmMany { page =>
      // 12 cinemas, one switched off — the eleven left still overflow the row
      // of ten, so exactly one folds and the button offers exactly that one.
      disableCinemas(page, 1)
      visibleCinemaLinks(page)                                                shouldBe 10
      page.evalInt("document.querySelectorAll('.cinema-link.folded').length") shouldBe 1
      page.evalString("document.querySelector('.cinemas-more').textContent")  should include ("1")

      // Switch off four and only eight are left — under the cap, so the row
      // shows all eight and retires the button rather than offering to
      // unfold rows that are no longer there.
      disableCinemas(page, 4)
      visibleCinemaLinks(page)                                                shouldBe 8
      page.evalInt("document.querySelectorAll('.cinema-link.folded').length") shouldBe 0
      page.evalBool("document.querySelector('.cinemas-more').offsetParent === null") shouldBe true
    }
  }

  it should "keep the row open once unfolded, even when the filter runs again" in {
    onFilmMany { page =>
      page.eval("document.querySelector('.cinemas-more').click()")
      visibleCinemaLinks(page) shouldBe 12

      // `bootMergeFromServer` re-runs `applyFilters` once a logged-in
      // visitor's server-side selection lands. Without the `unfolded` marker
      // that pass would silently re-fold a row the visitor had just opened.
      page.eval("applyFilters()")
      visibleCinemaLinks(page) shouldBe 12
    }
  }

  it should "not let a pill unfold reveal a cinema the filter switched off" in {
    onFilmMany { page =>
      // The fold writes `.folded`; the filter writes inline display, which
      // beats it. Separate channels, so unfolding cannot undo the filter.
      val off = disableCinemas(page, 4)
      page.eval("document.querySelector('.cinemas-more').click()")

      visibleCinemaLinks(page)  shouldBe 8
      visibleCinemaGroups(page) shouldBe 8
      page.eval("__film.shownLinks()").as[Seq[String]] should contain noElementsOf off
    }
  }

  // ── /movie og:image: the worker's share card, or the city's ────────────────
  // What a link-preview scraper reads off the parsed page. The fixture corpus has no cards, so
  // a plain film page names the city's card; the purpose-built render names the film's own.
  private def ogImage(page: CdpPage): String =
    page.eval("document.querySelector('meta[property=\"og:image\"]').content").as[String]

  "the /movie og:image" should "name the city's card while the film has no share card" in {
    onPath(s"/movie/${tools.Slugify(firstFixtureTitle)}") { page =>
      ogImage(page) shouldBe "https://kinowo.net/share-cards/pl/city-poznan.jpg"
      page.evalInt("document.querySelectorAll('meta[property=\"og:image:width\"][content=\"1200\"]').length") shouldBe 1
    }
  }

  it should "name the film's share card on the country's host once the worker has drawn it" in {
    onPath("/movie-share-card") { page =>
      ogImage(page) shouldBe s"https://kinowo.net/share-cards/pl/${PageJsBehaviourSpec.ShareCardFile}"
    }
  }

  // ── /movie "W innych miastach" (sibling-city links) popup ─────────────────
  //
  // The links themselves are server-rendered and already in the DOM — a
  // crawler needs no click to see them. Only their VISIBILITY is JS-driven,
  // which these tests exercise: hidden until the trigger is clicked, then
  // shown, then hidden again.

  "the /movie other-cities popup" should "keep its sibling links in the DOM but hidden before any click" in {
    onFilmOtherCities { page =>
      page.evalInt("document.querySelectorAll('.other-cities-link').length") shouldBe 2
      page.evalBool("document.querySelector('.other-cities-modal').checkVisibility()") shouldBe false
      // Hidden via the closed dialog's own display:none, not absent — offsetParent
      // is null for a display:none ancestor.
      page.evalBool("document.querySelector('.other-cities-link').offsetParent === null") shouldBe true
    }
  }

  it should "reveal the sibling links when the trigger is clicked" in {
    onFilmOtherCities { page =>
      page.eval("document.querySelector('.other-cities-trigger').click()")
      page.evalBool("document.querySelector('.other-cities-modal').checkVisibility()") shouldBe true
      page.evalBool("document.querySelector('.other-cities-link').offsetParent !== null") shouldBe true
      page.eval(
        "[...document.querySelectorAll('.other-cities-link')].map(a => a.getAttribute('href'))"
      ).as[Seq[String]] should contain theSameElementsAs Seq(
        "/wroclaw/movie/example-slug", "/warszawa/movie/example-slug")
    }
  }

  it should "close again on the close button, and on a click outside the card" in {
    onFilmOtherCities { page =>
      page.eval("document.querySelector('.other-cities-trigger').click()")
      page.eval("document.querySelector('.other-cities-modal .login-modal-close').click()")
      page.evalBool("document.querySelector('.other-cities-modal').checkVisibility()") shouldBe false

      page.eval("document.querySelector('.other-cities-trigger').click()")
      page.eval("document.querySelector('.other-cities-modal .login-modal-title').click()")
      page.evalBool("document.querySelector('.other-cities-modal').checkVisibility()") shouldBe true
      page.eval("document.elementFromPoint(5, 5).click()")
      page.evalBool("document.querySelector('.other-cities-modal').checkVisibility()") shouldBe false
    }
  }

  it should "be modal: focus moves in, the page behind is inert, Escape closes it and focus returns to the trigger" in {
    onFilmOtherCities { page =>
      val focusInside = "!!document.activeElement.closest('.other-cities-modal')"
      page.eval("document.querySelector('.other-cities-trigger').focus(); document.querySelector('.other-cities-trigger').click()")
      page.evalBool("document.querySelector('.other-cities-modal').checkVisibility()") shouldBe true
      page.evalBool(focusInside) shouldBe true
      page.eval("document.querySelector('a.back-link').focus()")
      page.evalBool(focusInside) shouldBe true

      pressEscape(page)
      page.waitFor("!document.querySelector('.other-cities-modal').checkVisibility()")
      page.evalBool("document.activeElement === document.querySelector('.other-cities-trigger')") shouldBe true
    }
  }

  // ── /movie page element visibility ────────────────────────────────────────
  //
  // Every key element on the /movie detail page — poster, title, ratings,
  // metadata, showtimes — must be visible (non-zero bounding rect) at
  // both desktop and mobile widths. Catches CSS leaks like _sharedStyles'
  // aspect-ratio box rules collapsing the poster to zero height.

  private val filmTarget = "/movie/" + tools.Slugify("Diabeł ubiera się u Prady 2")

  // Elements that must be visible on the /movie page. Each pair is
  // (label for diagnostics, CSS selector). The selector must match at
  // least one element and that element must have a non-zero bounding
  // rect (width > 0 AND height > 0).
  private val filmVisibleElements = Seq(
    "poster"    -> ".poster-img",
    "title"     -> ".film-title",
    "showtimes" -> ".badge-time",
  )

  /** Every element of the page has a box at the width set, `at` naming it; the width is then reset. */
  private def everyFilmElementShouldShow(page: CdpPage, at: String): Unit = {
    val failures = filmVisibleElements.collect { case (label, sel) if !page.evalBool(s"__dom.hasBox('$sel')") => label }
    page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())
    withClue(s"Not visible at $at: ${failures.mkString(", ")}\n") {
      failures shouldBe empty
    }
    ()
  }

  "the /movie page elements" should "all be visible at desktop width" in {
    onPath(filmTarget) { page =>
      page.setDesktopViewport(1280, 900)
      everyFilmElementShouldShow(page, "1280px desktop")
    }
  }

  it should "all be visible at mobile width (375px)" in {
    onPath(filmTarget) { page =>
      page.setViewport(375, 800)
      everyFilmElementShouldShow(page, "375px mobile")
    }
  }

  // The back arrow names the city whose repertoire it returns to ("‹ Poznań"),
  // not a generic "Filmy". Opened directly (no referrer), so this is the SSR
  // label the inline rewrite leaves alone.
  // A click on the detail poster shows it full-screen; the ✕, a click
  // anywhere on the overlay, and Escape each close it again.
  // Zawodowcy's highest-priority cinema poster is Kino Malta's listing copy, WordPress's 200x288 thumbnail: upscaled
  // into the 480x720 slot it was a blur (the owner, 2026-11-20). The browser loads Helios's full-size poster instead.
  "the /movie poster" should "load a full-size poster before a cinema's small thumbnail copy" in {
    onPath("/movie/" + tools.Slugify("Zawodowcy")) { page =>
      val loaded = "(src => _imgDirectUrl(src) || src)(document.querySelector('.poster-img').getAttribute('src'))"
      page.evalString(loaded) should endWith("movies.helios.pl/images/Zawodowcyplakat.png")
      page.evalString("document.querySelector('.poster-img').getAttribute('src')") should not include "-200x288."
    }
  }

  "the /movie poster" should "open full-screen on click and close on ✕, backdrop click, or Escape" in {
    onPath(filmTarget) { page =>
      val open = "document.getElementById('poster-lightbox').checkVisibility()"
      def openIt(): Unit = {
        page.eval("document.querySelector('.poster-img').click()")
        page.evalBool(open) shouldBe true
      }
      page.evalBool(open) shouldBe false

      openIt()
      page.evalBool("__film.lightboxFillsScreen()") shouldBe true
      page.evalString("document.querySelector('#poster-lightbox img').src") shouldBe
        page.evalString("document.querySelector('.poster-img').currentSrc")
      page.evalString("getComputedStyle(document.documentElement).overflow") shouldBe "hidden"
      page.evalBool("!!document.activeElement.closest('#poster-lightbox')") shouldBe true

      page.eval("document.querySelector('.poster-lightbox-close').click()")
      page.evalBool(open) shouldBe false
      page.evalString("getComputedStyle(document.documentElement).overflow") should not be "hidden"

      openIt()
      page.eval("document.getElementById('poster-lightbox').click()")
      page.evalBool(open) shouldBe false

      openIt()
      pressEscape(page)
      page.waitFor(s"!($open)")
    }
  }

  "the /movie back link" should "read the city's own name" in {
    onPath(filmTarget) { page =>
      page.evalString("document.getElementById('back-link-label').textContent") shouldBe
        city.labels.nominative
    }
  }

  // ── /movie page mobile sweep ──────────────────────────────────────────────
  //
  // /movie has its own stylesheet block (no `_sharedStyles`) — the
  // `--mobile-scale` variable is declared in `_pillStyles` so it
  // reaches /movie, and the per-mobile @@media block in film.scala.html
  // scales the title / meta / cinema-link chrome.
  //
  // The page doesn't have the 2-row navbar (just a back-link), so the
  // assertion here is the simpler "nothing in the page body is wider
  // than the viewport": the title, the meta cluster, the cinema-link
  // pills, the trailer-link buttons all stay within their container.
  // Catches a regression where a long Polish title or a wide cinema-
  // link row would push the layout horizontally past the viewport
  // edge, producing a horizontal scrollbar on mobile.

  "the /movie page" should "fit horizontally within every common phone width" in {
    // Pick a film known to exist in the fixture corpus and to have a
    // long-ish title (so the assertion exercises real text rendering,
    // not the empty-fixture trivial case).
    val target = "/movie/" + tools.Slugify("Diabeł ubiera się u Prady 2")
    onPath(target) { page =>
      pinDeterministicFont(page)
      val overflows: Seq[(Int, Int)] = MobileViewports.map { w =>
        page.setViewport(w, 1000)
        page.awaitRenderedFrame()
        // Document scroll-width vs viewport width — the simplest
        // "anything overflowing horizontally" check. Body content
        // wider than the viewport produces a horizontal scrollbar
        // (Safari) or just visual clipping (Chrome with overflow-x:
        // hidden on the body). Either way the document.documentElement
        // .scrollWidth reflects the underlying content width.
        val overflowPx = page.evalInt(
          "Math.max(0, document.documentElement.scrollWidth - window.innerWidth)"
        )
        w -> overflowPx
      }
      page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())

      val table = overflows.map { case (w, ov) =>
        f"  $w%3d px → overflow=$ov%3d px"
      }.mkString("\n")
      info(s"/movie layout sweep:\n$table")
      withClue(s"/movie layout sweep:\n$table\n") {
        all (overflows.map(_._2)) shouldBe 0
      }
    }
  }

  // ── /movie poster/details stacking ────────────────────────────────────────
  //
  // The detail layout is a Bootstrap flex row: poster (`.col-auto`,
  // capped at 300 px) beside the details column (`.col`). On a phone
  // (≤ 575 px) that 300 px poster + the gutter leave the details column
  // so narrow the title wraps one word per line and a dead gap opens
  // below the (shorter) poster column. Below the breakpoint the two must
  // stack — the title begins *below* the poster — while desktop keeps
  // them side by side. Geometry assertion, since the markup looks fine
  // either way; only the rendered layout flips.

  /** (posterTop, posterRight, posterBottom, posterLeft, titleTop, titleLeft)
   *  for the /movie hero — the poster box and the title that heads the
   *  details column. */
  private def filmHeroGeometry(page: CdpPage): (Double, Double, Double, Double, Double, Double) =
    page.eval("__film.heroGeometry()").as[Seq[Double]] match {
      case Seq(pt, pr, pb, pl, tt, tl) => (pt, pr, pb, pl, tt, tl)
    }

  // Widths in the "cramped band": wide enough that the 300 px poster +
  // a sliver of details column *just* fit side by side (so without the
  // stack fix the row does NOT wrap on its own), but narrow enough that
  // the sliver is unusable — the title breaks one word per line and a
  // dead gap opens below the poster. iPhone 16/17 Pro (~402), the Pro
  // Max class (430), and the top of the breakpoint (540, 575) all land
  // here. Below ~395 px the row wraps on its own regardless, so those
  // widths can't tell the fix from the default.
  private val FilmCrampedWidths = Seq(402, 430, 540, 575)

  "the /movie poster and details" should "stack vertically across the cramped phone band" in {
    onPath(filmTarget) { page =>
      val rows = FilmCrampedWidths.map { w =>
        page.setViewport(w, 1100)
        page.awaitRenderedFrame()
        val (_, _, posterBottom, _, titleTop, _) = filmHeroGeometry(page)
        (w, posterBottom, titleTop)
      }
      page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())
      val table = rows.map { case (w, pb, tt) =>
        f"  $w%3d px → posterBottom=$pb%.0f titleTop=$tt%.0f"
      }.mkString("\n")
      info(s"/movie stacking sweep:\n$table")
      withClue(s"/movie stacking sweep (title must start below the poster):\n$table\n") {
        // titleTop ≥ posterBottom means the details column starts below
        // the poster — stacked, not crammed beside it.
        all (rows.map { case (_, pb, tt) => tt - pb }) should be >= -4.0
      }
    }
  }

  it should "sit side by side at desktop width (1280px)" in {
    onPath(filmTarget) { page =>
      page.setDesktopViewport(1280, 900)
      page.awaitRenderedFrame()
      val (_, posterRight, posterBottom, _, titleTop, titleLeft) = filmHeroGeometry(page)
      page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())
      withClue(s"posterRight=$posterRight posterBottom=$posterBottom titleTop=$titleTop titleLeft=$titleLeft ") {
        // Title shares the poster's row (above its bottom edge) and sits
        // to the right of the poster — the side-by-side desktop layout.
        titleTop  should be < posterBottom
        titleLeft should be > posterRight
      }
    }
  }

  // ── Desktop layout invariants ────────────────────────────────────────────
  //
  // The mobile sweep above pins the < 576 px branch; this one pins the
  // desktop branch. Three common widths bracket the realistic desktop
  // range:
  //   1280 = 13" laptop / small external monitor at default scaling
  //   1440 = MacBook 14" + many midrange external displays
  //   1920 = Full-HD desktop (the most common single-monitor width)
  //
  // Asserts:
  //   1. The navbar fits in ONE row. `flex-wrap: nowrap` keeps all the
  //      navbar children in line; if a wide label or new entry overflows
  //      past the row, that's a regression.
  //   2. Zero horizontal overflow on the document. `scrollWidth >
  //      innerWidth` produces a horizontal scrollbar, which is always
  //      a desktop bug.
  //
  // Uses `setDesktopViewport` (mobile = false) so the page sees the
  // same `pointer: fine` / `@media (hover: hover)` truthiness a real
  // desktop browser does, and the `--mobile-scale` clamps stay at 1.0.
  private val DesktopViewports = Seq(1280, 1440, 1920)

  for path <- Seq("/") do {
    s"the desktop navbar on $path" should "fit in one row with zero horizontal overflow at every common desktop width" in {
      onPath(path) { page =>
        pinDeterministicFont(page)
        // Same anonymous-user pill injection the mobile sweep uses, so
        // the navbar width measurement covers the realistic prod
        // layout (logged-out visitor with a Zaloguj-się button).
        page.eval("__navbar.addLoginButton()")

        case class Row(width: Int, rows: Int, documentOverflow: Int)
        val measured: Seq[Row] = DesktopViewports.map { w =>
          page.setDesktopViewport(w, 900)
          page.awaitRenderedFrame()

          val rowCount = page.evalInt("__navbar.rows(false)")
          val documentOverflow = page.evalInt(
            "Math.max(0, document.documentElement.scrollWidth - window.innerWidth)"
          )
          Row(w, rowCount, documentOverflow)
        }

        page.send("Emulation.clearDeviceMetricsOverride", play.api.libs.json.Json.obj())

        val table = measured.map { r =>
          f"  ${r.width}%4d px → rows=${r.rows} overflow=${r.documentOverflow}%3d px"
        }.mkString("\n")
        info(s"desktop layout sweep on $path:\n$table")
        withClue(s"desktop layout sweep on $path:\n$table\n") {
          all (measured.map(_.rows))        shouldBe 1
          all (measured.map(_.documentOverflow)) shouldBe 0
        }
      }
    }
  }

  // ── Single-tap card navigation ───────────────────────────────────────────
  //
  // Every tap on a poster or title link navigates directly to /movie.
  // Icons (★, ✕) are always visible — no two-tap preview system.

  "the card poster link" should
    "navigate to the film's slug path on the first click" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val slug = page.evalString("__grid.firstPosterLink().closest('[data-title]').dataset.slug")
      slug should not be empty
      page.eval("__grid.firstPosterLink().click()")
      page.waitFor(s"location.pathname === '$cityPrefix/movie/$slug'")
      // The whole point of the slug: the address carries no query string at all.
      page.evalString("location.search") shouldBe ""
    }
  }

  // The speculation rules (`_resourceHints`) let Chromium fetch a film page while the pointer
  // rests on its link (`moderate`: ~200 ms hover, or pointerdown on touch), so the tap that
  // follows lands on a page already in memory.
  "the speculation rules" should "prefetch a film page while its card's title link is hovered" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      page.evalBool("HTMLScriptElement.supports('speculationrules')") shouldBe true
      val slug = page.evalString("__grid.firstPosterLink().closest('[data-title]').dataset.slug")
      slug should not be empty
      val titleLink = "__grid.firstPosterLink().closest('.card').querySelector('.card-title a')"
      page.eval(s"$titleLink.scrollIntoView({block: 'center'})")
      val x = page.evalInt(s"(r => Math.round(r.left + r.width / 2))($titleLink.getBoundingClientRect())")
      val y = page.evalInt(s"(r => Math.round(r.top + r.height / 2))($titleLink.getBoundingClientRect())")
      page.send("Input.dispatchMouseEvent", Json.obj("type" -> "mouseMoved", "x" -> x, "y" -> y))
      val film = s"$cityPrefix/movie/$slug"
      val prefetched = tools.Eventually.poll()(prefetchedPaths.contains(film))
      withClue(s"prefetched: ${prefetchedPaths.toArray.mkString(", ")}") { prefetched shouldBe true }
      // Still on the listing: a prefetch fetches, it does not navigate.
      page.evalString("location.pathname") shouldBe s"$cityPrefix/"
    }
  }

  // ── Poster retry with exponential backoff ─────────────────────────────
  //
  // The inline onerror on each poster <img> walks fallback URLs, then
  // calls schedulePosterRetry to kick off an exponential-backoff retry
  // loop (2s, 6s, 18s, 54s, 162s — same sequence as iOS). These tests
  // verify the JS backoff math and the DOM wiring without waiting for
  // real timers.

  "poster retry backoff" should "produce the 2·3^n sequence capped at 162" in {
    onPath("/") { page =>
      val delays = (0 to 6).map(i => page.evalInt(s"_posterDelay($i)"))
      delays shouldBe Seq(2, 6, 18, 54, 162, 162, 162)
    }
  }

  it should "render data-original-src on every poster img" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val withPoster = page.evalInt(
        "[...document.querySelectorAll('.poster-wrap img[src]')].length"
      )
      val withOriginal = page.evalInt(
        "[...document.querySelectorAll('.poster-wrap img[data-original-src]')].length"
      )
      withPoster should be > 0
      withOriginal shouldBe withPoster
    }
  }

  it should "schedule a retry when the fallback chain is exhausted" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      // Grab the first poster img and simulate exhaustion of all fallbacks.
      // Reset any state from a natural onerror cycle that may have already
      // completed (Chrome 113 processes the fallback chain before the test runs).
      page.eval("__posters.exhaustFirst()")
      val attempt = page.evalString(
        "document.querySelector('.poster-wrap img[data-retry-attempt]').dataset.retryAttempt"
      )
      attempt shouldBe "1"
      // Clean up the timer so it doesn't fire during teardown.
      page.eval("__posters.cancelScheduledRetry()")
    }
  }

  it should "append a cache-buster on retry generation > 0" in {
    onPath("/") { page =>
      page.evalString("_posterCacheBust('https://example.com/poster.jpg', 0)") shouldBe
        "https://example.com/poster.jpg"
      page.evalString("_posterCacheBust('https://example.com/poster.jpg', 3)") shouldBe
        "https://example.com/poster.jpg?_kinowo_t=3"
      page.evalString("_posterCacheBust('https://example.com/poster.jpg?w=480', 2)") shouldBe
        "https://example.com/poster.jpg?w=480&_kinowo_t=2"
    }
  }

  // The fallback chain is ~1.3 KB per poster, and the page used to carry it
  // TWICE on every img — `data-fallbacks` (consumed as the onerror walked
  // it) plus `data-original-fallbacks` (the pristine copy the backoff retry
  // rewound from). Together that was 17–27% of a city page. The chain is
  // now emitted once and never mutated; the walk keeps its place in a
  // `data-fallback-index` cursor the retry resets.

  private val fallbackChainAttributes =
    "document.querySelectorAll('.poster-wrap img[data-original-fallbacks]').length"

  it should "emit the fallback chain once per poster on the repertoire page" in {
    onPath("/") { page =>
      page.evalInt("document.querySelectorAll('.poster-wrap img[data-fallbacks]').length") should be > 0
      page.evalInt(fallbackChainAttributes) shouldBe 0
    }
  }

  it should "emit the fallback chain once on the detail-page poster" in {
    onPath(filmTarget) { page =>
      page.evalInt("document.querySelectorAll('.poster-img[data-fallbacks]').length") shouldBe 1
      page.evalInt(fallbackChainAttributes) shouldBe 0
    }
  }

  // Drives the inline onerror by hand on a detached clone of a real poster
  // — the clone keeps the compiled handler and the `.no-poster` sibling the
  // handler toggles — so no real network failure walks the chain underneath
  // the assertions. The chain must survive the walk intact: it is the only
  // copy, and the backoff retry rewinds by resetting the cursor.
  it should "walk the chain on error, keep it intact, and rewind it on retry" in {
    onPath("/") { page =>
      val steps = page.evalString("__posters.walkChain()")
      steps shouldBe Seq(
        "https://a.example/1.jpg",
        "https://b.example/2.jpg",
        "none/flex/1",
        "https://p.example/primary.jpg?_kinowo_t=1/shown",
        "https://a.example/1.jpg?_kinowo_t=1",
        "https://a.example/1.jpg|https://b.example/2.jpg",
      ).mkString(" ")
    }
  }

  // ── Image uptime tracker: origin host + primary/fallback ──────────────────
  //
  // The tracker used to post `new URL(src).host`, which is `images.weserv.nl`
  // for every proxied poster — so TMDB, Amazon and AlloCiné all landed in one
  // row and a total Amazon outage hid behind TMDB's healthy traffic. It now
  // unwraps the proxy's `?url=` to report the real origin, and flags attempts
  // at a non-primary URL so a dead spare is distinguishable from a poster the
  // visitor actually watched break.

  "the img uptime tracker" should "report the origin CDN, not the weserv proxy fronting it" in {
    onPath("/") { page =>
      page.evalString(
        "_imgOriginHost('https://images.weserv.nl/?url=m.media-amazon.com%2Fimages%2FM%2Fx.jpg&w=480')"
      ) shouldBe "m.media-amazon.com"
      page.evalString(
        "_imgOriginHost('https://images.weserv.nl/?url=de.web.img3.acsta.net%2Fimg%2Fa.jpg&w=480')"
      ) shouldBe "de.web.img3.acsta.net"
    }
  }

  it should "report a directly-served origin unchanged" in {
    onPath("/") { page =>
      // PosterProxy skips the proxy for hosts that block weserv (multikino,
      // m.media-amazon.com), so these arrive at the browser unwrapped.
      page.evalString("_imgOriginHost('https://m.media-amazon.com/images/M/x.jpg')") shouldBe
        "m.media-amazon.com"
      page.evalString("_imgOriginHost('https://www.multikino.pl/media/x.jpg?rev=1')") shouldBe
        "www.multikino.pl"
    }
  }

  it should "fall back to the proxy host when a weserv URL carries no url= param" in {
    onPath("/") { page =>
      // Degrade to the proxy's own host rather than 'unknown' — a weserv URL
      // with no inner target is still a weserv request worth counting.
      page.evalString("_imgOriginHost('https://images.weserv.nl/?w=480')") shouldBe "images.weserv.nl"
    }
  }

  it should "queue nothing at all for an img with an empty src" in {
    onPath("/") { page =>
      // `record` guards on a falsy src before classifying, so an empty src is
      // never bucketed (not even as 'unknown') — asserting the guard rather
      // than what originHost would have returned for input it never sees.
      page.evalInt("__posters.queuedFor('error').length") shouldBe 0
    }
  }

  it should "treat the primary src as primary and a swapped-in fallback as fallback" in {
    onPath("/") { page =>
      def isFallback(src: String) = page.evalBool(s"__posters.isFallback('$src', 'https://a.example/p.jpg')")
      isFallback("https://a.example/p.jpg") shouldBe false
      isFallback("https://b.example/f.jpg") shouldBe true
      // A retry re-requests the SAME primary with a cache-buster appended —
      // that is still the primary, not a fallback.
      isFallback("https://a.example/p.jpg?_kinowo_t=3") shouldBe false
    }
  }

  it should "not flag a non-poster image, which has no primary to compare against" in {
    onPath("/") { page =>
      page.evalBool("__posters.isFallback('https://cdn.example/logo.png')") shouldBe false
    }
  }

  // End-to-end through the real capture-phase error listener, rather than just
  // the two helpers: proves what actually lands in the batch the server reads.
  it should "queue the origin host and fallback flag for a failed fallback poster" in {
    onPath("/") { page =>
      val (fallback, primary) = ("https://images.weserv.nl/?url=m.media-amazon.com%2Fimages%2FM%2Fx.jpg",
        "https://images.weserv.nl/?url=image.tmdb.org%2Fp%2Fa.jpg")
      val queued = page.evalString(s"JSON.stringify(__posters.queuedFor('error', '$fallback', '$primary'))")
      queued should include (""""host":"m.media-amazon.com"""")   // origin, not images.weserv.nl
      queued should include (""""fallback":true""")
      queued should include (""""success":false""")
    }
  }

  it should "queue a successful primary with no fallback flag" in {
    onPath("/") { page =>
      val src = "'https://images.weserv.nl/?url=image.tmdb.org%2Fp%2Fa.jpg'"
      val queued = page.evalString(s"JSON.stringify(__posters.queuedFor('load', $src, $src))")
      queued should include (""""host":"image.tmdb.org"""")
      queued should include (""""success":true""")
      queued should not include """"fallback":true"""
    }
  }

  // ── The proxy's own row: `proxied` + the direct-origin probe ───────────────
  //
  // Unwrapping the proxy left weserv itself with no row, so its own failures
  // (edge policy block, an origin 403ing its IP, an outage) were charged to the
  // origin. `proxied` marks the traffic weserv served; the probe is what lets
  // that row take a FAILURE, since an <img> error carries no status and only a
  // direct re-request can say whose fault the break was.

  it should "mark a proxied poster as proxied, and a directly-served one as not" in {
    onPath("/") { page =>
      val queued = page.evalString("JSON.stringify(__posters.queuedForProxiedAndDirect())")
      queued should include ("""{"host":"image.tmdb.org","success":true,"proxied":true}""")
      queued should include ("""{"host":"www.multikino.pl","success":true}""")
    }
  }

  it should "still count a weserv URL with no inner target against the proxy" in {
    onPath("/") { page =>
      page.evalBool("_imgDirectUrl('https://images.weserv.nl/?w=480') === ''") shouldBe true
    }
  }

  it should "unwrap the direct origin URL a probe would re-request" in {
    onPath("/") { page =>
      // PosterProxy hands weserv a scheme-less target so the proxy picks the
      // scheme; the browser can't, so https:// goes back on.
      page.evalString("_imgDirectUrl('https://images.weserv.nl/?url=image.tmdb.org%2Fp%2Fa.jpg&w=480')") shouldBe
        "https://image.tmdb.org/p/a.jpg"
      page.evalString("_imgDirectUrl('https://images.weserv.nl/?url=http%3A%2F%2Fkino.pl%2Fa.jpg')") shouldBe
        "http://kino.pl/a.jpg"
      page.evalString("_imgDirectUrl('https://m.media-amazon.com/images/M/x.jpg')") shouldBe ""
    }
  }

  // The page under test carries real posters, whose own breakages now start
  // probes of their own — so these assert on the event this test PROVOKED
  // (matched by the local URL in its error), never on the batch's size. A
  // count assertion here is a race with the page's ambient image traffic.
  private val ProbeVerdicts = "__posters.proxyVerdicts('favicon.png')"

  it should "blame the proxy when the origin serves what weserv could not" in {
    onPath("/") { page =>
      // The probe fetches the unwrapped target for real, so point it at an
      // image this test server holds: a 200 stands in for the origin that
      // answers a request weserv failed.
      page.eval("__posters.probe('/assets/img/favicon.png', '&w=480')")
      page.waitFor(s"$ProbeVerdicts.length === 1")
      val verdict = page.evalString(s"JSON.stringify($ProbeVerdicts[0])")
      verdict should include (""""host":"images.weserv.nl"""")
      verdict should include (""""success":false""")
      verdict should include ("proxy failed, origin served it")
    }
  }

  // The two above drive the probe directly; this one goes through the real
  // capture-phase error listener, so it proves a broken poster actually starts
  // a probe rather than the probe merely working when called.
  it should "probe the origin when a proxied poster breaks, and queue both verdicts" in {
    onPath("/") { page =>
      page.eval("__posters.breakProxied()")
      // The break the visitor saw is queued synchronously against the origin
      // (host carries the test server's port, as `URL.host` does) …
      val queued = page.evalString("JSON.stringify(__posters.queuedForHost('127.0.0.1'))")
      queued should include (""""proxied":true""")
      queued should include (""""success":false""")
      // … and the probe it started adds the proxy's own failure beside it.
      page.waitFor(s"$ProbeVerdicts.length === 1")
      page.evalString(s"$ProbeVerdicts[0].host") shouldBe "images.weserv.nl"
    }
  }

  it should "cap the probes one page can fire, so an outage can't double its image traffic" in {
    onPath("/") { page =>
      // Asserted on the budget, not on 20 arriving verdicts: the counter moves
      // synchronously as each probe fires, so this can't race the network (20
      // loads timed out on a contended CI runner).
      val leftAfterOverspending = page.evalInt("__posters.overspendProbes()")
      // Exactly spent, never overdrawn — the 5 probes past the cap returned
      // before fetching anything.
      leftAfterOverspending shouldBe 0
    }
  }

  it should "stay silent when the origin is down too — that failure is the origin's" in {
    onPath("/") { page =>
      page.eval("__posters.probe('/assets/img/no-such-poster.png')")
      // Wait for the 404 itself to land, then assert the probe drew no verdict
      // from it — there is no event to wait for, only one to rule out.
      page.waitFor("performance.getEntriesByName(location.origin + '/assets/img/no-such-poster.png').length > 0")
      page.evalInt("_peekImgEvents().filter(e => (e.error || '').includes('no-such-poster')).length") shouldBe 0
    }
  }

  // ── Filtry dropdown ───────────────────────────────────────────────────────

  "the Filtry dropdown" should "narrow badges to 3D-only when Wymiar = 3D" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val before = visibleBadgeCount(page)
      before should be > 0

      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').click()")
      val after = visibleBadgeCount(page)
      after should be > 0
      after should be < before
      page.evalBool("__grid.badgesAllCarry(['3D'])") shouldBe true
    }
  }

  it should "narrow badges to NAP-only when Wersja = NAP" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val before = visibleBadgeCount(page)

      page.eval("document.querySelector('input[name=\"format-lang\"][value=\"NAP\"]').click()")
      val after = visibleBadgeCount(page)
      after should be > 0
      after should be < before
      page.evalBool("__grid.badgesAllRead(['NAP'])") shouldBe true
    }
  }

  // A showtime naming no version is NAP in Poland, one naming no dimension 2D (the owner, 2026-12-22: "no tag means
  // 2d and nap"): Multikino tags only its dubbed slots. The fixture has both shapes: `2D` alone, and `NAP` alone.
  it should "keep a slot naming no version under Wersja = NAP, and one naming no dimension under Wymiar = 2D" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.eval("document.querySelector('input[name=\"format-lang\"][value=\"NAP\"]').click()")
      page.evalInt("__grid.badgesShowing('2D')") should be > 0
      page.eval("document.querySelector('input[name=\"format-lang\"][value=\"DUB\"]').click()")
      page.evalInt("__grid.badgesShowing('2D')") shouldBe 0
      page.eval("document.querySelector('input[name=\"format-lang\"][value=\"\"]').click()")
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"2D\"]').click()")
      page.evalInt("__grid.badgesShowing('NAP')") should be > 0
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').click()")
      page.evalInt("__grid.badgesShowing('NAP')") shouldBe 0
    }
  }

  it should "narrow badges to IMAX-only when IMAX is checked" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val before = visibleBadgeCount(page)

      page.eval("document.getElementById('format-imax').click()")
      val after = visibleBadgeCount(page)
      after should be > 0
      after should be < before
      page.evalBool("__grid.badgesAllCarry(['IMAX'])") shouldBe true
    }
  }

  it should "hide earlier showings when Od godziny = 18:00" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val before = visibleBadgeCount(page)

      page.eval("document.getElementById('from-hour').value = '18'; onFormatChange()")
      val after = visibleBadgeCount(page)
      after should be > 0
      after should be < before
      page.evalBool("__grid.badgesFrom(18 * 60)") shouldBe true
    }
  }

  it should "AND-narrow the set when multiple filters are active" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.eval("__dom.click('input[name=\"format-dim\"][value=\"2D\"]', 'input[name=\"format-lang\"][value=\"NAP\"]')")
      val after = visibleBadgeCount(page)
      after should be > 0
      page.evalBool("__grid.badgesAllRead(['2D', 'NAP'])") shouldBe true
    }
  }

  // The Filtry trigger is an icon-only funnel; an active axis is signalled by
  // the accent `.filters-active` class (the web counterpart of iOS's `.fill`
  // swap and Android's Brand tint), not by text appended to a label.
  it should "light the Filtry funnel (filters-active) when an axis is active" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.evalBool("document.getElementById('format-filter-btn').classList.contains('filters-active')") shouldBe false
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"2D\"]').click()")
      page.evalBool("document.getElementById('format-filter-btn').classList.contains('filters-active')") shouldBe true
    }
  }

  // Every narrowing lights the funnel, a hidden film included (the rule iOS's
  // `ListingFilters.isActive` and Android's `FilterFacets.filtersActive` share),
  // and Wyczyść clears exactly what lights it — so it un-hides, and the funnel
  // goes back to neutral.
  it should "light the Filtry funnel for a hidden film, and un-hide it on Wyczyść" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val lit = "document.getElementById('format-filter-btn').classList.contains('filters-active')"
      page.evalBool(lit) shouldBe false
      page.eval("document.querySelector('.hide-btn').click()")
      page.evalInt("getHidden().length") shouldBe 1
      page.evalBool(lit) shouldBe true
      page.eval("resetFormatFilter()")
      page.evalInt("getHidden().length") shouldBe 0
      page.evalBool(lit) shouldBe false
    }
  }

  // Clicking outside the open panel must do exactly ONE thing — dismiss it.
  // Regression: the same outside-click also bubbled to the card-tap handler
  // (or followed the link under the cursor) and navigated to /movie, so closing
  // the filter accidentally opened a page.
  it should "only dismiss on an outside click — never trigger a link or navigation" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.eval("document.getElementById('format-filter-btn').click()")
      page.evalString("document.getElementById('format-panel').style.display") shouldBe "block"

      // Dispatch a real, cancelable click on a card's poster <a> (outside the
      // panel). The fix runs in the capture phase and preventDefault()s it.
      page.evalBool("__grid.clickFirstPosterPrevented()") shouldBe true
      page.evalString("location.pathname") shouldBe (cityPrefix + "/")
      page.evalString("document.getElementById('format-panel').style.display") shouldBe "none"
    }
  }

  // The flip side: with no panel open the same click is left completely alone,
  // so ordinary card navigation still works.
  it should "leave clicks untouched when no panel is open" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.evalBool("__grid.clickFirstPosterPrevented()") shouldBe false
    }
  }

  // ── Sortuj (sort axis) ─────────────────────────────────────────────────────
  //
  // The Filtry panel's "Sortuj" select reorders the visible grid: earliest
  // screening (default) or weighted rating (biggest-first). The whole grid
  // is one sorted list. The sort key rides on each card's `data-rating`
  // (server-computed), parsed once into INDEX.

  "the Sortuj control" should "default to 'earliest'" in {
    onPath("/") { page =>
      page.evalString("document.getElementById('sort-by').value") shouldBe "earliest"
    }
  }

  it should "order the visible grid by descending weighted rating on /" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      page.eval("document.getElementById('sort-by').value = 'rating'; onSortChange()")
      // Read the visible cards in DOM order and assert the rating sequence is
      // non-increasing. `length > 1` guards against a trivially-true pass on
      // an empty/one-card grid.
      val nonIncreasing = page.evalBool("__grid.ratingsNonIncreasing()")
      nonIncreasing shouldBe true
    }
  }

  it should "re-sort back to earliest-screening order when switched away from rating" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val earliestOrder = visibleTitleOrder(page)
      page.eval("document.getElementById('sort-by').value = 'rating'; onSortChange()")
      page.eval("document.getElementById('sort-by').value = 'earliest'; onSortChange()")
      visibleTitleOrder(page) shouldBe earliestOrder
    }
  }

  "the sort axis ↔ URL sync" should "round-trip through ?sort= when the Copy button is used" in {
    onPath("/") { page =>
      page.eval("document.getElementById('sort-by').value = 'rating'; copyFilterLinkToClipboard()")
      page.evalString("new URL(location.href).searchParams.get('sort')") shouldBe "rating"
    }
    onPath("/?sort=rating") { page =>
      page.evalString("document.getElementById('sort-by').value") shouldBe "rating"
    }
  }

  it should "keep the default 'earliest' out of the URL" in {
    onPath("/") { page =>
      page.eval("document.getElementById('sort-by').value = 'earliest'; copyFilterLinkToClipboard()")
      page.evalBool("new URL(location.href).searchParams.has('sort')") shouldBe false
    }
  }

  // ── Date filter narrowing ──────────────────────────────────────────────────

  "the date filter" should "produce a today ≤ week ≤ anytime ordering" in {
    onPath("/") { page =>
      page.eval("document.getElementById('date-filter').value = 'anytime'; applyFilters()")
      val anytime = visibleCardCount(page)
      page.eval("document.getElementById('date-filter').value = 'week'; applyFilters()")
      val week = visibleCardCount(page)
      page.eval("document.getElementById('date-filter').value = 'today'; applyFilters()")
      val today = visibleCardCount(page)

      anytime should be > 0
      today should be <= week
      week should be <= anytime
    }
  }

  /**
   * Every other clock the page keeps is the CITY's: each slot's expiry stamp
   * and `#view-root[data-next-day]` are resolved server-side in `city.zoneId`.
   * The day filter used to measure its own today/tomorrow in a hardcoded
   * Europe/Warsaw, so for a London city the two disagreed for the hour before
   * local midnight — "Today" listed tomorrow while the expiry prune and the
   * midnight reload still had the page on today.
   *
   * Both tests move the page's clock (`showtimeNow`, the same anchor expiry
   * counts from) to 22:30 UTC on the fixture's day: 23:30 in London, but
   * already 00:30 the NEXT day in Warsaw.
   */
  "the day filter's today/tomorrow" should "be measured on the city's clock, not Warsaw's" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      // The fixture render pins "today"; drop it so the bounds are measured.
      page.eval("__grid.clockAt(Date.UTC(2026, 5, 8, 22, 30))")

      page.eval("window.CITY_TIMEZONE = 'Europe/London'")
      page.evalString("dateBounds().today")    shouldBe "2026-06-08"
      page.evalString("dateBounds().tomorrow") shouldBe "2026-06-09"

      // Same instant, a zone an hour ahead: the day has already turned over.
      page.eval("window.CITY_TIMEZONE = 'Europe/Warsaw'")
      page.evalString("dateBounds().today")    shouldBe "2026-06-09"
    }
  }

  it should "leave a London visitor on today's listings at 23:30 local" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      page.eval("__grid.clockAt(Date.UTC(2026, 5, 8, 22, 30)); window.CITY_TIMEZONE = 'Europe/London'")
      page.eval("document.getElementById('date-filter').value = 'today'; applyFilters()")

      visibleCardCount(page) should be > 0
      withClue("every day-row on screen under 'today' is the city's today: ") {
        page.evalBool("__grid.shownDates().every(d => d === '2026-06-08')") shouldBe true
      }
    }
  }

  // ── Client-side language switch re-derives the date headers ─────────────────
  //
  // Regression for the date-group headers (`.date-label`, `CardFormat.date`)
  // staying in the deployment's default language (Polish, on this fixture)
  // after a visitor picks a different one client-side — they used to be baked
  // once at server-render time and never touched by `applyLanguage` (i18n.js),
  // unlike every other translated string on the page.

  "applyLanguage" should "re-render the date-group headers' weekday/month names in the picked language" in {
    onPath("/") { page =>
      val isoDate = page.evalString("document.querySelector('.date-group[data-date]').dataset.date")
      val before  = page.evalString("document.querySelector('.date-group[data-date] .date-label').textContent")
      before shouldBe controllers.DateFormatter.format(LocalDate.parse(isoDate), LocalDate.parse(isoDate), Locale.forLanguageTag("pl"))

      page.eval("applyLanguage('en')")

      val after = page.evalString("document.querySelector('.date-group[data-date] .date-label').textContent")
      after shouldBe controllers.DateFormatter.format(LocalDate.parse(isoDate), LocalDate.parse(isoDate), Locale.ENGLISH)
      after should not be before
    }
  }

  // Regression: the re-rendered header decided "is this year's date?" by the
  // DEVICE clock (`new Date().getFullYear()`), not the page's own day
  // (`pageToday()`, the city clock the server labelled from) — a device clock
  // or zone across New Year from the city's drops or adds the year, and every
  // label spec here would start failing on 2027-01-01 against 2026 fixtures.
  it should "spell out the year by the page's day, not the device clock's" in {
    onPath("/") { page =>
      val isoDate = page.evalString("document.querySelector('.date-group[data-date]').dataset.date")
      val pageDay = LocalDate.parse(isoDate).plusYears(1)
      page.eval(s"__grid.clockAt(Date.UTC(${pageDay.getYear}, ${pageDay.getMonthValue - 1}, ${pageDay.getDayOfMonth}, 12))")
      page.eval("applyLanguage('en')")

      page.evalString("document.querySelector('.date-group[data-date] .date-label').textContent") shouldBe
        controllers.DateFormatter.format(LocalDate.parse(isoDate), pageDay, Locale.ENGLISH)
    }
  }

  // Regression: a visitor with an EXISTING stored pick reloading the page
  // (not switching language interactively) must see the date headers in
  // their picked language on the FRESH boot pass, not just after a manual
  // `applyLanguage` call. `i18n.js`'s boot-time `applyLanguage` call runs
  // BEFORE `shared.js` has defined `window.refreshDateLabels` (this file
  // loads first, on every page — see `i18n.js`'s `bootLanguage` comment), so
  // its date-label refresh used to be a silent no-op on every load. Fixed by
  // having `bootLanguage` call `applyLanguage` a SECOND time, on
  // `DOMContentLoaded` — by then `shared.js` is guaranteed to have run.
  // A stored pick that IS the deployment's own language (a Polish visitor who
  // once switched back to Polish) has nothing to change: the server already
  // rendered it. Re-applying it rewrote every `[data-i18n]` string on the
  // page, twice per load, for nothing. Counted from the first byte of the
  // document by an observer installed before the page's own scripts run.
  it should "leave the page alone when the stored pick is the language it was rendered in" in {
    onPath("/") { page =>
      page.eval("localStorage.setItem('kinowo_lang', 'pl')")
      page.installScript("i18n/count-rewrites.js")
      try {
        page.reload()
        page.waitFor("document.readyState === 'complete'")
        page.evalInt("window.__i18nRewrites") shouldBe 0
        page.evalString("document.documentElement.lang") shouldBe "pl"
      } finally {
        page.eval("localStorage.removeItem('kinowo_lang')")
      }
    }
  }

  it should "apply a stored language pick to the date headers on a fresh page load, not just an interactive switch" in {
    onPath("/") { page =>
      page.eval("localStorage.setItem('kinowo_lang', 'en')")
      page.reload()
      page.waitFor("document.documentElement.lang === 'en'")

      val isoDate = page.evalString("document.querySelector('.date-group[data-date]').dataset.date")
      val label   = page.evalString("document.querySelector('.date-group[data-date] .date-label').textContent")
      try {
        label shouldBe controllers.DateFormatter.format(LocalDate.parse(isoDate), LocalDate.parse(isoDate), Locale.ENGLISH)
      } finally {
        page.eval("localStorage.removeItem('kinowo_lang')")
      }
    }
  }

  // Regression, same root cause as the date-header one above but broader:
  // `film.scala.html`/`browse.scala.html` load `i18n.js` un-deferred, early
  // in `<body>` (so an inline script further down can call `t()`
  // synchronously — see `film.scala.html`'s back-link rewrite), and
  // `landing.scala.html` loads it from `<head>`, before any `<body>` markup
  // exists at all. `bootLanguage`'s first `applyLanguage` call therefore ran
  // its whole `[data-i18n]` sweep against a near-EMPTY DOM on those pages —
  // not just the date headers, EVERY static translated string below the
  // script tag (nav, film metadata labels, …) stayed in the deployment
  // default for a visitor with a stored pick, on every load. `.meta-label`
  // (`detail.synopsis`) lives well below the film page's script tags, in
  // `_filmDetailContent.scala.html`.
  it should "apply a stored language pick to data-i18n markup that only exists AFTER the boot-time script tag runs too" in {
    onPath(filmTarget) { page =>
      val before = page.evalString("document.querySelector('.meta-label[data-i18n=\"detail.synopsis\"]').textContent")

      page.eval("localStorage.setItem('kinowo_lang', 'en')")
      page.reload()
      page.waitFor("document.documentElement.lang === 'en'")

      val after = page.evalString("document.querySelector('.meta-label[data-i18n=\"detail.synopsis\"]').textContent")
      try {
        after should not be before
        after shouldBe page.evalString("t('detail.synopsis')")
      } finally {
        page.eval("localStorage.removeItem('kinowo_lang')")
      }
    }
  }

  // Regression: the "… +N seansów"/"… +N showings" truncation link
  // (`_showtimeNoun`, shared.js) reads `KINOWO_LOCALE.showtime` fresh on
  // every call, so it always renders correctly on the NEXT filter pass — but
  // nothing re-triggered a pass on a language switch by itself, so an
  // ALREADY-rendered link kept its old-language noun until an unrelated
  // filter change came along.
  it should "re-render an already-visible truncated-showings link's plural noun on a language switch" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      page.waitFor("(document.querySelector('.showings-more')?.textContent.trim() || '').length > 0")
      val before = page.evalString("document.querySelector('.showings-more').textContent")
      before should include("seans")

      page.eval("applyLanguage('en')")

      val after = page.evalString("document.querySelector('.showings-more').textContent")
      after should not be before
      after should include regex "showing"
    }
  }

  it should "re-derive the custom-date `#date-filter` option's short label too" in {
    // A bookmarked/shared `?date=` link naming a day not among the four
    // presets adds a one-off option on the fly (`applyFiltersFromURL`, run at
    // boot) — it must follow a later language switch exactly like the main
    // headers. `2026-06-10` is a known corpus date (see "order the visible
    // cards by their earliest showtime" above), inside the `now = 2026-06-08`
    // fixture's "week" window but not one of the four fixed preset values.
    val isoDate = "2026-06-10"
    onPath(s"/?date=$isoDate") { page =>
      page.waitFor("document.querySelector('#date-filter option[data-date]') !== null")

      page.eval("applyLanguage('en')")

      val d            = LocalDate.parse(isoDate)
      val shortDayName = d.getDayOfWeek.getDisplayName(java.time.format.TextStyle.SHORT, Locale.ENGLISH)
      val monthName    = d.getMonth.getDisplayName(java.time.format.TextStyle.FULL, Locale.ENGLISH)
      val expected     = s"$shortDayName ${d.getDayOfMonth} $monthName"
      page.evalString("document.querySelector('#date-filter option[data-date]').textContent") shouldBe expected
    }
  }

  // ── Truncation and filtering are separate channels ──────────────────────────
  //
  // A card caps its showings at ~10 lines and puts the rest behind "… +N
  // seansów". That folding owns the `.truncated` class; the filters own inline
  // `style.display` (`setVisible`). They interleave constantly — every
  // `applyFilters` unfolds, re-decides, then re-folds — so they must not share a
  // channel: one writer per property is what keeps either from silently undoing
  // the other's decision.

  // The fold used to re-query every cinema group's pills after each filter
  // pass — the pass that had just decided all of it into the INDEX. On a
  // 54k-pill city that was ~19 ms of a ~65 ms pass.
  "a filter pass" should "fold the cards from its index rather than re-querying their pills" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      page.evalInt("document.querySelectorAll('.showings-more').length") should be > 0
      page.evalInt("__grid.pillQueriesPerPass()") shouldBe 0
    }
  }

  // Every DOM query one filter pass makes, counted over the fixture listing and over the same listing with
  // 10,500 more pills on one film. A query per pill or per cinema group (the re-query the fold above made:
  // ~19 ms of a ~65 ms pass on a 54k-pill city) shows as a count that grows with the grid; the pass reads
  // its INDEX instead, so the count must not grow at all.
  "a filter pass" should "make a fixed number of DOM queries, whatever the size of the grid" in {
    def queries(path: String): Long = {
      var counted = 0L
      onPath(path) { page =>
        pinDateFilterAnytime(page)
        counted = page.evalInt("__grid.domQueriesPerPass()").toLong
      }
      counted
    }
    val (fixture, inflated) = (queries("/"), queries("/many-showtimes"))
    info(tools.costs.PerformanceBudgets.FilterPassDomQueries.render(inflated) + s" ($fixture on the fixture listing)")
    withClue("a filter pass's DOM queries grew with the grid: ")(inflated shouldBe fixture)
    tools.costs.PerformanceBudgets.FilterPassDomQueries.check(inflated)
  }

  "a row folded away to keep a card short" should "still carry the filter's own verdict" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)

      withClue("no card in the corpus overflows its line budget: ") {
        page.evalInt("document.querySelectorAll('.truncated').length") should be > 0
      }
      withClue("a folded row is hidden by the class alone, never through the filter's channel: ") {
        page.evalBool(
          "[...document.querySelectorAll('.truncated')].every(g => g.style.display !== 'none')"
        ) shouldBe true
      }

      // So unfolding alone puts them back on screen — no filter pass needed.
      page.eval("undoTruncation()")
      page.evalInt("document.querySelectorAll('.truncated').length") shouldBe 0
      page.evalBool("__grid.everyDayRowShown()") shouldBe true
    }
  }

  it should "not follow the clone into a day-carousel preview, which shows one day" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      page.eval("document.getElementById('date-filter').value = 'anytime'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")
      page.evalInt("document.querySelectorAll('.truncated').length") should be > 0

      enableSlideAnimation(page)
      pickFromDropdown(page, "today")._1 shouldBe true
      withClue("a preview carried the live grid's folded rows: ") {
        page.evalInt("document.querySelectorAll('#day-track > .day-col .truncated').length") shouldBe 0
      }
    }
  }

  // ── Anti-FOUC grid cloak ────────────────────────────────────────────────────
  //
  // The server renders every film for every date (no server-side day filter);
  // `bootView` prunes to the selected day + the viewer's locally-hidden films
  // only on DOMContentLoaded — after first paint. To stop the full unfiltered
  // grid flashing then visibly collapsing, a blocking head script cloaks <html>
  // with `grid-cloak` (a CSS rule hides #film-grid), and bootView drops it once
  // the first applyFilters() pass has set final visibility. These guard both
  // ends of that mechanism.

  "the anti-FOUC grid cloak" should "hide #film-grid whenever html.grid-cloak is set" in {
    onPath("/") { page =>
      // At rest (bootView already ran) the cloak is gone and the grid shows.
      page.evalBool("document.documentElement.classList.contains('grid-cloak')") shouldBe false
      page.evalString("getComputedStyle(document.getElementById('film-grid')).visibility") shouldBe "visible"

      // Re-adding the class hides the whole grid — this is the rule that
      // suppresses the unfiltered pre-filter paint on load.
      page.eval("document.documentElement.classList.add('grid-cloak')")
      page.evalString("getComputedStyle(document.getElementById('film-grid')).visibility") shouldBe "hidden"
    }
  }

  it should "be dropped by bootView once the first filter pass has run" in {
    onPath("/") { page =>
      // Restore the load-time cloak, then re-run boot: bootView must reveal the
      // grid (drop the class) after it has applied the filters.
      page.eval("document.documentElement.classList.add('grid-cloak'); bootView()")
      page.evalBool("document.documentElement.classList.contains('grid-cloak')") shouldBe false
      page.evalString("getComputedStyle(document.getElementById('film-grid')).visibility") shouldBe "visible"
    }
  }

  // ── Day-stepping wrap (horizontal swipe) ────────────────────────────────────
  //
  // A horizontal swipe steps the selected day via `window.stepDateWrap(directory)`
  // (directory = +1 next, -1 previous), wrapping the `#date-filter` option list with
  // modulo arithmetic — last → first on +1, first → last on -1 — then
  // re-rendering through `onDateChange()` → `applyFilters()`. The clamping
  // `stepDate` (arrow buttons / keys) is exercised separately; this asserts the
  // wrap-around the swipe relies on.

  "the day-stepping wrap" should "advance the date selector and wrap last → first on stepDateWrap(+1)" in {
    onPath("/") { page =>
      val optionCount = page.evalInt("document.getElementById('date-filter').options.length")
      optionCount should be > 1

      // From index 0, stepping forward through every option lands back on 0
      // (the modulo wrap), and each intermediate step advances by one.
      page.eval("document.getElementById('date-filter').selectedIndex = 0; window.stepDateWrap(1)")
      page.evalInt("document.getElementById('date-filter').selectedIndex") shouldBe 1

      // Drive to the last option, then one more step wraps to index 0.
      page.eval(
        s"document.getElementById('date-filter').selectedIndex = ${optionCount - 1}; window.stepDateWrap(1)"
      )
      page.evalInt("document.getElementById('date-filter').selectedIndex") shouldBe 0

      // The wrap re-rendered the grid via onDateChange → applyFilters: the
      // current day ('today', index 0 after the wrap) shows at least one card.
      visibleCardCount(page) should be > 0
    }
  }

  it should "wrap first → last on stepDateWrap(-1)" in {
    onPath("/") { page =>
      val optionCount = page.evalInt("document.getElementById('date-filter').options.length")
      page.eval("document.getElementById('date-filter').selectedIndex = 0; window.stepDateWrap(-1)")
      page.evalInt("document.getElementById('date-filter').selectedIndex") shouldBe (optionCount - 1)
    }
  }

  // ── Day carousel (three-column slide) ───────────────────────────────────────
  //
  // The films grid is the centre column of a previous|current|next carousel inside
  // `#day-track`. A swipe (and the arrow buttons / Left-Right keys / the
  // `#date-filter` dropdown) slides the track to reveal a neighbour day's grid —
  // a clone of `#film-grid` filtered to that day — then commits the day change
  // and scrolls to top. These assert the structural contract the gesture relies
  // on: the neighbour is mounted + visible mid-drag at the SAME scroll offset as
  // the centre, a committed change resets scroll, and all four entry points run
  // the SAME animated slide (the track gets `.day-track--armed` and lands on the
  // right day with `?date=` updated).

  "the day carousel" should "mount the neighbour column at the same scroll offset mid-drag" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'anytime'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      // Scroll down so a naive (non-shared-scroll) neighbour would sit at a
      // different vertical offset than the centre.
      page.eval("window.scrollTo(0, 400)")

      // Begin a synthetic finger drag: down, then a horizontal move past the
      // deadzone so the handler locks the axis and arms the carousel.
      page.eval(synthDrag("pointerdown", 300, 500))
      page.eval(synthDrag("pointermove", 240, 505))   // dx = -60 → lock + arm
      page.eval(synthDrag("pointermove", 180, 505))   // keep dragging left

      // A neighbour `.day-col` is mounted in the track and actually painted.
      page.evalInt("document.querySelectorAll('#day-track > .day-col').length") should be >= 1
      page.evalBool(
        "[...document.querySelectorAll('#day-track > .day-col')].some(c => c.offsetParent !== null && c.querySelector('.col[data-title]'))"
      ) shouldBe true

      // Synced vertical scroll: the revealed neighbour's top equals the centre
      // grid's top — both are top-aligned in the same flex row sharing the
      // page's single scroll, so the offset matches even after scrolling.
      val sameTop = page.evalBool("__carousel.neighbourTopAligned()")
      sameTop shouldBe true

      // Release below the commit threshold → snap back, leaving scroll untouched.
      page.eval(synthDrag("pointerup", 180, 505))
    }
  }

  it should "scroll to top on a committed day change but leave scroll alone on snap-back" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'anytime'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      // Sub-threshold drag → snap-back: scroll position is preserved.
      page.eval("window.scrollTo(0, 300)")
      page.eval(synthDrag("pointerdown", 300, 500))
      page.eval(synthDrag("pointermove", 285, 505))   // tiny dx → no commit
      page.eval(synthDrag("pointerup",   285, 505))
      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalInt("Math.round(window.scrollY)") shouldBe 300

      // A committed day change (via the unified animateToDay) scrolls to top.
      page.eval("window.scrollTo(0, 300)")
      page.eval("window.animateToDay('tomorrow')")
      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalInt("Math.round(window.scrollY)") shouldBe 0
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
    }
  }

  it should "run the animated slide from a keyboard day-step" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")

      // Step to the next day (the Left/Right key path); while the slide is in
      // flight the track is armed (neighbour mounted, parked transform set).
      // Observed in the SAME evaluate as the step: the slide commits on its own
      // ~610 ms timer, so a renderer frozen between two evaluates could resume
      // with that timer overdue and run it before a separate armed-check.
      val inFlight = page.eval("__carousel.stepAndObserve()")
      inFlight(0).as[Boolean] shouldBe true
      inFlight(1).as[Int] should be >= 1

      // It settles on the next day with `?date=` reflecting it.
      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
      page.evalBool("new URL(location.href).searchParams.get('date') === 'tomorrow'") shouldBe true
    }
  }

  it should "run the animated slide from a dropdown change" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")

      // Multi-step jump today → anytime: the dropdown moves first, then a SINGLE
      // slide carries the target day's column into view (the track is armed).
      pickFromDropdown(page, "anytime")._1 shouldBe true

      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
      page.evalBool("new URL(location.href).searchParams.get('date') === 'anytime'") shouldBe true
    }
  }

  // A throttled / background tab or a stalled renderer can deliver the frame
  // that STARTS the slide long after the slide's own duration. The commit
  // fallback must not be armed before that frame: if it fires first it commits
  // and tears the track down, and the late frame then translates the bare
  // `#view-root` two widths off-screen — a blank grid. Holding every
  // `requestAnimationFrame` callback until well past the fallback forces that
  // ordering deterministically.
  it should "leave the grid on-screen when the slide's first frame lands after the slide's duration" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      page.eval("__carousel.stepHoldingFrames()")
      // Well past the slide (550 ms) plus its fallback margin, frames still held.
      page.waitFor("__carousel.msSinceStep() > 1200")

      page.eval("__carousel.releaseFrames()")

      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0 && document.getElementById('date-filter').value === 'tomorrow'")
      // Let any straggling frame / transition run before judging the layout.
      page.waitFor("__carousel.msSinceStep() > 2400")

      page.evalString("document.getElementById('day-track').style.transform") shouldBe ""
      page.evalInt("Math.round(document.getElementById('view-root').getBoundingClientRect().left)") shouldBe 0
      page.evalBool("__carousel.gridOnScreen()") shouldBe true
    }
  }

  // ── Desktop slides 1.5× slower than touch ────────────────────────────────────
  //
  // The day-change slide keeps its snappy 220 ms base on touch/mobile (a
  // finger-flick wants an immediate response) but takes a longer 2.5× glide
  // (550 ms) on a fine pointer, where a mouse-driven arrow / keyboard / dropdown
  // step reads better slower. Both paths run the SAME `animateToDay` slide —
  // only the duration differs, gated on `matchMedia('(pointer: coarse)')`.

  it should "slide 2.5x slower on desktop (fine pointer) than on touch" in {
    onPath("/") { page =>
      enableSlideAnimation(page)

      // A fresh tab has no touch emulation → the default fine (mouse) pointer,
      // which takes the longer desktop glide.
      page.evalBool("matchMedia('(pointer: coarse)').matches") shouldBe false
      val desktopMs = slideDurationMs(page)

      // Touch emulation flips the pointer to coarse → the snappy mobile base.
      coarsePointer(page)
      val touchMs = slideDurationMs(page)

      touchMs shouldBe 220
      desktopMs shouldBe 550
      desktopMs shouldBe (touchMs * 2.5).round.toInt
    }
  }

  // `transitionend` BUBBLES. The slide's commit listens for it on the track, and
  // the track holds every card — whose own `transform` transition (the `.card`
  // hover lift) ends whenever the grid sliding under a resting mouse moves the
  // hover from one card to the next. That card's event used to commit the day
  // ~200 ms into a 550 ms desktop slide: the grid snapped into place mid-glide.
  // The card's event fires in the frame that starts the slide: three round trips apart, a loaded runner let the
  // slide's own end commit first (run 3458, "false was not equal to true" on the armed check).
  it should "not commit the slide on a card's own transitionend" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.eval("__carousel.slideWithCardTransitionEnd('tomorrow')") shouldBe
        Json.arr(true, true, "today") // [slide started, still armed, day not committed]
      // …and the slide's own end still commits it.
      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
    }
  }

  // ── Dropdown slide direction follows the option-list order, not wrap ─────────
  //
  // A dropdown pick is a LINEAR list choice: the target's position in the option
  // list (today, tomorrow, week, anytime, …, with 'anytime' LAST) decides the
  // slide direction — AFTER the current option → enter from the right (next),
  // BEFORE it → enter from the left (previous). This differs from the wrap-shortest
  // direction the arrows/keyboard/swipe use, and the two disagree at the ends:
  // today → anytime is the longest forward jump but wrap-shortest would slide it
  // LEFT (the short way back round the ring). The dropdown must still go right.

  it should "enter from the right when the dropdown target is after the current option" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      // today → anytime (last option). Linear: AFTER → right/next. Wrap-shortest
      // would have gone left, so this side assertion FAILS before the fix.
      pickFromDropdown(page, "anytime") shouldBe (true, "next")

      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
    }
  }

  it should "enter from the left when the dropdown target is before the current option" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'anytime'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      // anytime (last) → today (first). Linear: BEFORE → left/previous. Wrap-shortest
      // would have gone right, so this side assertion FAILS before the fix.
      pickFromDropdown(page, "today") shouldBe (true, "previous")

      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.getElementById('date-filter').value") shouldBe "today"
    }
  }

  // ── The day-scoped grid is in earliest-showtime order, absolutely ──────────
  //
  // Every other ordering test here is COMPARATIVE — it asserts the swipe preview
  // matches the commit, or that an axis reorders and restores. Both sides run
  // the same `compareCards`, so a regression in the shared comparator (or in the
  // key fed to it) satisfies them all while the grid is visibly wrong. That is
  // not hypothetical: the iOS client shipped for months with its earliest-sort a
  // no-op, ordering every day page by the server's GLOBAL earliest showtime,
  // and no comparative test could see it.
  //
  // These two assert the property itself: on a given day, each visible card's
  // soonest showtime THAT DAY is >= the one before it.

  "the grid on a specific day" should "order the visible cards by their earliest showtime on that day" in {
    onPath("/") { page =>
      val day = "2026-06-10"
      selectSpecificDay(page, day)

      val keys = visibleEarliestTimes(page, day)
      // Non-vacuity: several cards, and genuinely different times to order by —
      // a one-card or all-tied day would pass no matter what the sort did.
      keys.size should be > 1
      keys.distinct.size should be > 1
      keys shouldBe keys.sorted
    }
  }

  /** The order a held drag previews the neighbouring day in is the order that day commits in. */
  private def previewOrderShouldSurviveTheCommit(page: CdpPage): Unit = {
    dragLeftAndHold(page)
    val neighbourOrder = neighbourColumnTitles(page)
    val neighbourDay   = neighbourDayValue(page)
    releaseBelowThreshold(page)

    // The committed order for that SAME day: select it and read `#film-grid`.
    page.eval(
      s"document.getElementById('date-filter').value = ${jsString(neighbourDay)}; applyFilters()"
    )
    val committedOrder = visibleTitleOrder(page)

    // Both must be non-empty and identical — the preview can't reorder on
    // release.
    committedOrder.nonEmpty shouldBe true
    neighbourOrder shouldBe committedOrder
    ()
  }

  // The same property on a COLD BOOT. `?date=` is applied by `applyFiltersFromURL`
  // inside `bootView` before the grid is uncloaked, so the first paint already
  // belongs to that day — including its order. Nothing asserted that: the
  // `?date=` specs check `#date-filter`'s value and stop there.
  it should "already be in that day's order on a ?date= cold boot, with no interaction" in {
    val day = "2026-06-10"
    onPath(s"/?date=$day") { page =>
      page.waitFor("document.querySelector('#film-grid > .col[data-title]') !== null")
      page.evalString("document.getElementById('date-filter').value") shouldBe day

      val keys = visibleEarliestTimes(page, day)
      keys.size should be > 1
      keys.distinct.size should be > 1
      keys shouldBe keys.sorted
    }
  }

  // ── Neighbour-column order matches the committed grid ───────────────────────
  //
  // Regression for "the cards I see while dragging reorder when I let go". The
  // neighbour preview column is a clone of `#film-grid` filtered to the target
  // day by `applyFiltersForDay`, but that helper only toggled `display` — it
  // left the cards in the CURRENT day's cloned DOM order. The committed render
  // (`applyFilters` → `sortByEarliestVisible`) re-sorts the target day by its
  // own earliest showtime, so the visible order jumped on release. The preview
  // must show the SAME order the commit lands on.

  "the day-carousel neighbour column" should "show films in the committed (earliest-showtime) order, not the current day's order" in {
    onPath("/") { page =>
      // Start on a broad day ('anytime') so the centre grid's DOM order is the
      // anytime earliest order — generally NOT the same as a single later day's,
      // which is exactly what makes the reorder-on-release visible.
      page.eval("document.getElementById('date-filter').value = 'anytime'; onDateChange()")
      page.waitFor("document.querySelector('#film-grid > .col[data-title]') !== null")

      // A left drag from 'anytime' reveals the NEXT day in the ring, which wraps
      // to 'today'. Capture which day the mounted neighbour is for so we commit
      // to the SAME day (otherwise the counts/order wouldn't be comparable).
      previewOrderShouldSurviveTheCommit(page)
    }
  }

  /**
   * The same must hold with the OTHER filters engaged — the preview and the
   * commit are two passes over the same rules (search, cinema, format, from-hour,
   * submenus), and a visitor mid-swipe is looking at the one to check the other
   * against. They read one set of predicates for exactly this reason; before
   * that they were two hand-kept copies, free to drift apart a filter at a time.
   */
  it should "match the committed grid with a search and a cinema filter engaged" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      page.eval("document.getElementById('date-filter').value = 'anytime'; onDateChange()")
      page.waitFor("document.querySelector('#film-grid > .col[data-title]') !== null")

      // Narrow on two axes at once: one cinema off, and a query broad enough to
      // leave several cards standing.
      page.eval("localStorage.setItem('disabledCinemas', JSON.stringify(ALL_CINEMAS.slice(0, 1)))")
      page.eval("document.getElementById('search-input').value = 'a'; applyFilters()")
      visibleCardCount(page) should be > 1

      previewOrderShouldSurviveTheCommit(page)
    }
  }

  // Regression: switching jutro→dziś swiped the cards in, then snapped them into
  // a different order "in a heartbeat". Root cause — the preview clone
  // (applyFiltersForDay) broke earliest-showtime TIES by the clone's current DOM
  // order (i.e. the previously-shown day's), while the commit (sortByEarliestVisible)
  // breaks the same ties by each card's ORIGINAL server position. When the grid was
  // already reordered by a prior day, tied films landed one way in the preview and
  // snapped to the commit order on release. Both must tiebreak on the stamped
  // server index.
  "the day-carousel preview" should "order equal-earliest films by server position even when the source grid was left reordered by a prior day" in {
    onPath("/") { page =>
      // A fixture date carrying several films that share an earliest showtime.
      // (The aged fixture only populates 'anytime' via the live clock, so the
      // ties live on specific dates, reached through the isSpecific branch.)
      val day = "2026-06-10"

      // Commit that day through the REAL path to capture the authoritative order.
      // The static #date-filter only carries today/tomorrow/week/anytime, so add
      // the specific-date option the URL-sync / stepDate path would otherwise add.
      selectSpecificDay(page, day)
      val committedOrder = visibleTitleOrder(page)
      committedOrder.nonEmpty shouldBe true

      // Guard against a silently vacuous test: the tiebreak only fires when two
      // visible films share an earliest showtime. If the fixture ever drifts and
      // loses its ties on `day`, fail loudly here rather than pass for free.
      val hasTie = page.evalBool(s"__carousel.hasEarliestTie(${jsString(day)})")
      hasTie shouldBe true

      // Simulate what a prior day (e.g. having viewed 'jutro' first) leaves behind:
      // the live #film-grid in a NON-server order. A full reverse guarantees every
      // tied pair now sits opposite to its server order.
      page.eval("__carousel.reverseGrid()")

      // The carousel preview clones that reordered grid and re-sorts it for `day`.
      // Its order must match the committed order — equal-earliest films tiebroken
      // by the stamped server index, not the clone's current (reversed) position.
      val previewOrder = page.evalString(s"__carousel.previewOrder(${jsString(day)})")

      previewOrder shouldBe committedOrder
    }
  }

  // ── Large city: instant day-swap, no clone/slide ─────────────────────────────
  //
  // Above `MovieControllerService.LargeCityShowtimeThreshold`, cloning the whole
  // `#film-grid` per neighbour (`buildDayColumn`) is expensive enough to stutter
  // a real swipe (measured on Salt Lake City: ~17.5k DOM nodes per clone, two
  // clones mounted at gesture start). `/many-showtimes` re-seats the fixture
  // corpus with 10,500 synthetic showtimes on one film so it crosses that
  // threshold; these assert the touch/pill/dropdown paths skip the clone and
  // slide entirely on a coarse pointer and just re-filter the live grid.

  "a large city" should "skip the clone/slide on a committed touch swipe and update instantly" in {
    onPath("/many-showtimes") { page =>
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")
      page.evalBool("document.getElementById('view-root').dataset.largeCity === 'true'") shouldBe true

      page.eval(synthDrag("pointerdown", 300, 500))
      page.eval(synthDrag("pointermove", 240, 505))   // past the deadzone → axis-locked
      page.eval(synthDrag("pointermove", 100, 505))   // past the commit threshold
      // No clone was ever mounted, and the track never armed/transformed —
      // unlike the small-city carousel test above, which asserts the opposite.
      page.evalInt("document.querySelectorAll('#day-track > .day-col').length") shouldBe 0
      page.evalBool("document.getElementById('day-track').classList.contains('day-track--armed')") shouldBe false

      page.eval(synthDrag("pointerup", 100, 505))
      // The release still commits the day change — just without ever cloning
      // or animating the track.
      page.waitFor("document.getElementById('date-filter').value === 'tomorrow'")
      page.evalInt("document.querySelectorAll('#day-track > .day-col').length") shouldBe 0
    }
  }

  it should "skip the clone/slide on a sub-threshold touch drag too" in {
    onPath("/many-showtimes") { page =>
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      page.eval(synthDrag("pointerdown", 300, 500))
      page.eval(synthDrag("pointermove", 285, 505))   // axis-locked, below commit threshold (and no flick)
      page.evalInt("document.querySelectorAll('#day-track > .day-col').length") shouldBe 0
      page.eval(synthDrag("pointerup", 285, 505))
      page.evalString("document.getElementById('date-filter').value") shouldBe "today"   // unchanged
    }
  }

  it should "skip the clone/slide on a day-pill tap and update instantly" in {
    onPath("/many-showtimes") { page =>
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      page.eval("pickDay('anytime')")
      // A normal-size city arms the track for this exact interaction (see "the
      // day pills" tests below) — a large city on a coarse pointer never does.
      page.evalBool("document.getElementById('day-track').classList.contains('day-track--armed')") shouldBe false
      page.evalInt("document.querySelectorAll('#day-track > .day-col').length") shouldBe 0
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
      page.evalBool("document.querySelector('#day-pills .day-pill[data-day=\"anytime\"]').classList.contains('active')") shouldBe true
    }
  }

  it should "still animate the slide on a FINE pointer (desktop) even above the threshold" in {
    onPath("/many-showtimes") { page =>
      // No touch emulation here — default fine (mouse) pointer.
      enableSlideAnimation(page)
      page.evalBool("matchMedia('(pointer: coarse)').matches") shouldBe false
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")

      page.eval("window.stepDate(1)")
      page.evalBool("document.getElementById('day-track').classList.contains('day-track--armed')") shouldBe true
      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
    }
  }

  // The OG-card generator (tools.OgCardGenerator) screenshots the page right
  // after pickDay('anytime') and relies on this: under reduced motion the day
  // commits in place, with no armed track or off-screen clone to check
  // posters against mid-slide.
  it should "skip the slide on a FINE pointer under prefers-reduced-motion" in {
    onPath("/") { page =>
      emulateReducedMotion(page, "reduce")
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.eval("pickDay('anytime')")
      page.evalBool("document.getElementById('day-track').classList.contains('day-track--armed')") shouldBe false
      page.evalInt("document.querySelectorAll('#day-track > .day-col').length") shouldBe 0
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
    }
  }

  // ── Day-filter pills (the visible day picker) ────────────────────────────────
  //
  // The four presets render as a `.day-pill` row driving a visually-hidden
  // `#date-filter` <select> — the state source every filter/carousel helper
  // reads. `pickDay(value)` moves the select (and slides the grid); `syncDayPills`
  // mirrors the committed day back onto the pills. These assert that round-trip.

  "the day pills" should "mark exactly the active day and move the select + URL when tapped" in {
    onPath("/") { page =>
      // The pill highlight moves eagerly, but the URL only updates once the
      // slide commits — wait on the committed `?date=` as the settle signal.
      page.eval("pickDay('anytime')")
      page.waitFor("new URL(location.href).searchParams.get('date') === 'anytime'")

      // The matching pill is the only `.active`, and carries aria-selected.
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "anytime"
      page.evalInt("document.querySelectorAll('.day-pill.active').length") shouldBe 1
      page.evalString(
        "document.querySelector('.day-pill[data-day=\"anytime\"]').getAttribute('aria-selected')") shouldBe "true"
      page.evalString(
        "document.querySelector('.day-pill[data-day=\"today\"]').getAttribute('aria-selected')") shouldBe "false"
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"

      // Back to 'today' strips ?date (today is the default) and moves the highlight.
      page.eval("pickDay('today')")
      page.waitFor("new URL(location.href).searchParams.get('date') === null")
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "today"
    }
  }

  it should "follow the active day when it changes via a keyboard day-step" in {
    onPath("/") { page =>
      page.eval("pickDay('today')")
      page.waitFor("document.getElementById('date-filter').value === 'today'")
      // A keyboard step moves to the next preset; the pill highlight tracks it.
      page.eval("stepDate(1)")
      page.waitFor("document.getElementById('date-filter').value === 'tomorrow'")
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "tomorrow"
    }
  }

  // Regression: a mouse click leaves the tapped pill focused. A following Left/
  // Right arrow key flips the browser's focus-visible heuristic on, so the OLD
  // pill paints its `:focus-visible` border (box-shadow ring) even though the
  // `.active` background has moved to the new day — the old pill looks "stuck"
  // with a border but no fill. The keyboard step must carry focus to the new
  // day's pill so the ring tracks the active day.
  it should "carry keyboard focus to the new day's pill, not leave a stray ring on the old one" in {
    onPath("/") { page =>
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      // Model a prior mouse click: the 'today' pill holds focus.
      page.eval("document.querySelector('.day-pill[data-day=\"today\"]').focus()")
      page.evalString("document.activeElement.dataset.day") shouldBe "today"

      // Press the Right arrow (the document keydown path → stepDate).
      page.eval("document.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowRight', bubbles: true }))")

      // Focus follows to the destination pill — no stale focus on the old 'today'
      // pill that the keyboard would paint a :focus-visible ring on.
      page.evalBool("document.activeElement.classList.contains('day-pill')") shouldBe true
      page.evalString("document.activeElement.dataset.day") shouldBe "tomorrow"
    }
  }

  // A keyboard step flips the day-pill highlight to the destination IMMEDIATELY,
  // before the slide settles — the pill leads and the grid animates to catch up,
  // rather than holding the old day lit until partway through the travel. (The
  // finger-drag path keeps its own boundary-crossing preview, asserted below.)
  it should "flip the day-pill highlight immediately on a keyboard step, before the slide settles" in {
    onPath("/") { page =>
      enableSlideAnimation(page)   // take the real slide, not the reduced-motion instant commit
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "today"

      page.eval("stepDate(1)")
      // The pill is ALREADY on the destination while the slide is still in flight
      // (the track is armed, the grid hasn't committed yet).
      page.evalBool("document.getElementById('day-track').classList.contains('day-track--armed')") shouldBe true
      page.evalString("document.querySelector('#day-pills .day-pill.active').dataset.day") shouldBe "tomorrow"
      page.evalInt("document.querySelectorAll('.day-pill.active').length") shouldBe 1

      // And it stays on the destination once the slide commits.
      page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "tomorrow"
    }
  }

  // Two arrow presses fired before the first slide can settle must BOTH register:
  // the day advances twice, not once. The second press used to be swallowed by
  // the in-flight `pageState.animating` guard ("keyboard presses seem to be lost"); it is
  // now queued and replayed as a follow-on slide on commit.
  it should "honour a second keyboard step pressed mid-slide (two presses → two days)" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")

      // The day two steps on, read from the option list so the assertion doesn't
      // hard-code preset labels.
      val twoStepsOn = page.evalString("__carousel.dayAhead(2)")

      // Both presses before the first slide commits.
      page.eval("stepDate(1); stepDate(1)")
      // The pill jumps straight to the two-steps-on day right away.
      page.evalString("document.querySelector('#day-pills .day-pill.active').dataset.day") shouldBe twoStepsOn

      // Both slides run; the committed day is two steps on, not one.
      page.waitFor(
        s"document.getElementById('date-filter').value === ${jsString(twoStepsOn)}"
      )
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe twoStepsOn
    }
  }

  it should "preview the destination day mid-drag — flip past the commit boundary, return when dragged back" in {
    onPath("/") { page =>
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "today"

      // Commit boundary is 40% of the pager width; viewport is 380px wide.
      val threshold = page.evalInt("Math.round(document.getElementById('view-pager').offsetWidth * 0.4)")

      page.eval(synthDrag("pointerdown", 300, 500))
      page.eval(synthDrag("pointermove", 240, 505))   // dx = -60 → lock + arm, still under the boundary
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "today"

      // Drag left well past the boundary → the highlight previews the next day.
      page.eval(synthDrag("pointermove", 300 - (threshold + 40), 505))
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "tomorrow"
      page.evalInt("document.querySelectorAll('.day-pill.active').length") shouldBe 1

      // Ease back under the boundary → the highlight returns to the current day.
      page.eval(synthDrag("pointermove", 290, 505))   // dx = -10
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "today"

      // Releasing under the boundary snaps back, leaving the current day highlighted.
      page.eval(synthDrag("pointerup", 290, 505))
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "today"
    }
  }

  it should "leave the previewed day highlighted after a committed swipe" in {
    onPath("/") { page =>
      enableSlideAnimation(page)
      coarsePointer(page)
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.waitFor("document.querySelector('.col[data-title]') !== null")

      val threshold = page.evalInt("Math.round(document.getElementById('view-pager').offsetWidth * 0.4)")
      page.eval(synthDrag("pointerdown", 300, 500))
      page.eval(synthDrag("pointermove", 240, 505))
      page.eval(synthDrag("pointermove", 300 - (threshold + 40), 505))   // past the boundary → previews tomorrow
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "tomorrow"
      page.eval(synthDrag("pointerup", 300 - (threshold + 40), 505))     // commit

      page.waitFor("document.getElementById('date-filter').value === 'tomorrow'")
      page.evalString("document.querySelector('.day-pill.active').dataset.day") shouldBe "tomorrow"
    }
  }

  "the day-filter select" should "be present but visually hidden — the pills are the visible control" in {
    onPath("/") { page =>
      page.evalBool("document.getElementById('date-filter') !== null") shouldBe true
      // visually-hidden collapses it to ~1px; it is not a visible dropdown.
      page.evalInt(
        "Math.round(document.getElementById('date-filter').getBoundingClientRect().width)") should be <= 2
      page.evalInt("document.querySelectorAll('.day-pill').length") shouldBe 4
    }
  }

  // ── Cinema label always shown ────────────────────────────────────────────────
  //
  // The per-card `.cinema-label` is shown on the listing regardless of how many
  // cinemas are enabled — even after the cinema filter is narrowed to a single
  // cinema. (The grouped-by-cinema section view, which names the cinema in its
  // own header, is the only place the label is suppressed.)

  "the cinema label" should "stay visible even when the filter narrows to a single cinema" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)

      // Baseline: multiple cinemas enabled — at least one `.cinema-label` visible.
      page.evalBool("ALL_CINEMAS.length > 1") shouldBe true
      page.evalBool(
        "[...document.querySelectorAll('.cinema-label')].some(element => element.offsetParent !== null)"
      ) shouldBe true

      // Disable every cinema except the first → one enabled cinema remains.
      page.eval(
        "localStorage.setItem('disabledCinemas', JSON.stringify(ALL_CINEMAS.slice(1))); applyFilters()"
      )

      // The label is STILL visible — no `single-cinema` suppression any more.
      page.evalBool("document.getElementById('film-grid').classList.contains('single-cinema')") shouldBe false
      page.evalBool(
        "[...document.querySelectorAll('.cinema-label')].some(l => l.offsetParent !== null && getComputedStyle(l).display !== 'none')"
      ) shouldBe true
    }
  }

  // ── Area-grouped cinema filter (split cities like London) ────────────────────
  //
  // When `window.CINEMA_AREAS` is non-empty, buildCinemaPanel renders one
  // collapsible group per area: a header (area (de)select checkbox + chevron)
  // over the area's cinema rows, collapsed by default. The fixture city is flat,
  // so we inject a two-area grouping over its real cinemas and drive the same JS
  // London ships — no London fixture corpus needed.
  // The area header held the area's checkbox INSIDE its `role="button"` fold
  // row — an interactive control nested in another, which a screen reader
  // flattens (the checkbox stops being announced as one). The fold control is
  // now the name + chevron beside the checkbox, not around it.
  "an area group's fold" should "sit beside its area checkbox, not around it" in {
    onPath("/") { page =>
      page.eval("__filtry.areas(1); buildCinemaPanel()")
      page.evalBool("document.querySelector('.cinema-area-toggle').closest('[role=\"button\"]') === null") shouldBe true
      val fold = "document.querySelector('.cinema-area-header [role=\"button\"]')"
      page.evalString(s"$fold.textContent") should include ("Group A")
      page.evalString(s"$fold.getAttribute('aria-expanded')") shouldBe "false"
      page.eval(s"$fold.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }))")
      page.evalString(s"$fold.getAttribute('aria-expanded')") shouldBe "true"
      page.evalBool("document.querySelector('.cinema-area-cinemas').style.display !== 'none'") shouldBe true
    }
  }

  "the area-grouped cinema filter" should "render collapsible groups; area (de)select drives disabledCinemas + indeterminate state" in {
    onPath("/") { page =>
      page.eval("__filtry.areas(2); localStorage.setItem('disabledCinemas', '[]'); buildCinemaPanel()")

      // One group per area; every cinema rendered as a row; bodies collapsed.
      page.evalInt("document.querySelectorAll('.cinema-area-group').length") shouldBe 2
      page.evalInt("document.querySelectorAll('#cinema-list input[data-cinema]').length") shouldBe
        page.evalInt("ALL_CINEMAS.length")
      page.evalBool("[...document.querySelectorAll('.cinema-area-cinemas')].every(b => b.style.display === 'none')") shouldBe true

      // Clicking a header expands that group (chevron opens, body shows).
      page.eval("document.querySelector('.cinema-area-group .cinema-area-header').click()")
      page.evalBool("document.querySelector('.cinema-area-group .cinema-area-cinemas').style.display !== 'none'") shouldBe true
      page.evalBool("document.querySelector('.cinema-area-group .submenu-chevron').classList.contains('open')") shouldBe true

      // Deselecting an area disables exactly that area's cinemas; the area
      // checkbox clears and the master (Wszystkie kina) goes indeterminate.
      page.eval("__filtry.setArea(false)")
      page.evalInt("JSON.parse(localStorage.getItem('disabledCinemas')).length") shouldBe
        page.evalInt("window.CINEMA_AREAS[0].cinemas.length")
      page.evalBool("document.querySelector('.cinema-area-toggle').checked") shouldBe false
      page.evalBool("document.getElementById('cinema-all').indeterminate") shouldBe true

      // Re-selecting the area re-enables all its cinemas; master returns to all-checked.
      page.eval("__filtry.setArea(true)")
      page.evalInt("JSON.parse(localStorage.getItem('disabledCinemas')).length") shouldBe 0
      page.evalBool("document.getElementById('cinema-all').checked") shouldBe true

      // Disabling ONE cinema inside an area makes that area checkbox indeterminate.
      page.eval("__filtry.setCinema(window.CINEMA_AREAS[0].cinemas[0], false)")
      page.evalBool("document.querySelector('.cinema-area-toggle').indeterminate") shouldBe true
      page.evalBool("document.getElementById('cinema-all').indeterminate") shouldBe true
    }
  }

  // ── Seasonal venues (open-air, drive-in) ─────────────────────────────────────
  //
  // `window.CINEMA_SEASONS` carries the server's verdict on which venues are out of
  // season. The fixture city has none, so the tests mark its real cinemas seasonal.
  private def withSeasons(body: CdpPage => Any): Unit =
    onPath("/") { page =>
      try body(page)
      finally page.eval("localStorage.removeItem('disabledCinemas'); 0")
    }

  "an out-of-season cinema in the filter panel" should "carry a muted 'back in season' line and sink to the bottom of its list" in {
    withSeasons { page =>
      page.eval("__filtry.seasons([ALL_CINEMAS[0]], [ALL_CINEMAS[1]]); localStorage.setItem('disabledCinemas', '[]'); buildCinemaPanel()")
      val (outOfSeason, inSeason) = (page.evalString("ALL_CINEMAS[0]"), page.evalString("ALL_CINEMAS[1]"))
      page.evalString("__filtry.rowOrder().slice(-1)[0]") shouldBe outOfSeason
      page.evalString("__filtry.rowOrder()[0]") shouldBe inSeason
      page.evalString("__filtry.seasonLine(ALL_CINEMAS[0])") shouldBe "wraca w sezonie · maj–wrz"
      page.evalString("__filtry.seasonLine(ALL_CINEMAS[1])") shouldBe ""            // in season: as any venue
      page.evalBool("getComputedStyle(document.querySelector('.cinema-season')).display === 'block'") shouldBe true

      // In a split city it sinks to the bottom of its own area, not of the whole panel.
      page.eval("__filtry.areas(2); buildCinemaPanel()")
      page.evalString("__filtry.rowOrder(document.querySelector('.cinema-area-cinemas')).slice(-1)[0]") shouldBe outOfSeason
    }
  }

  "the empty listing" should "say the cinemas left are out of season, not that nothing is on" in {
    withSeasons { page =>
      page.eval("__filtry.onlyOffSeason('Kino Letnie')")
      page.evalBool("document.getElementById('no-films').style.display !== 'none'") shouldBe true
      page.evalString("document.getElementById('no-films').textContent") shouldBe "Poza sezonem: Kino Letnie (maj–wrz)"

      // A year-round cinema with nothing on left beside it: the usual message.
      page.eval("ALL_CINEMAS.push('Kino Całoroczne'); localStorage.setItem('disabledCinemas', JSON.stringify(ALL_CINEMAS.filter(c => c !== 'Kino Letnie' && c !== 'Kino Całoroczne'))); applyFilters()")
      page.evalString("document.getElementById('no-films').textContent") shouldBe "Brak repertuaru."
    }
  }

  // ── City-entry area picker (split cities) ────────────────────────────────────
  //
  // First visit to a split city surfaces a modal to choose which areas to show —
  // all pre-checked. Unchecking an area disables its cinemas on confirm; the
  // choice is remembered so it shows once. Driven with an injected grouping over
  // the flat fixture city's cinemas.
  /** Open the area picker over two synthetic areas splitting the city's cinemas.
   *  Confirming it writes `disabledCinemas` and `areasChosen:<city>`, which
   *  outlive the page in this origin's localStorage, so they are forgotten after
   *  `body` — left behind, they disabled cinemas under every later test here. */
  private def onAreaPicker(body: CdpPage => Any): Unit =
    onPath("/") { page =>
      try {
        page.eval("__filtry.openAreaPicker()")
        body(page)
      } finally page.eval("localStorage.removeItem('disabledCinemas'); localStorage.removeItem('areasChosen:' + CURRENT_CITY); 0")
    }

  "the city-entry area picker" should "show once, pre-check all areas, and disable unchecked areas on confirm" in {
    onAreaPicker { page =>

      // Modal up, one checkbox per area, all pre-checked.
      page.evalBool("!!document.getElementById('area-picker-overlay')") shouldBe true
      page.evalInt("document.querySelectorAll('#area-picker-overlay input[data-area-slug]').length") shouldBe 2
      page.evalInt("__filtry.pickerAreasChecked()") shouldBe 2

      // Uncheck the second area and confirm.
      page.eval("__filtry.setPickerArea(1, false, false); document.querySelector('#area-picker-overlay button').click()")

      // Dismissed; that area's cinemas disabled; choice remembered.
      page.evalBool("!document.getElementById('area-picker-overlay')") shouldBe true
      page.evalInt("JSON.parse(localStorage.getItem('disabledCinemas')).length") shouldBe
        page.evalInt("window.CINEMA_AREAS[1].cinemas.length")
      page.evalString("localStorage.getItem('areasChosen:' + CURRENT_CITY)") shouldBe "1"

      // Re-invoking is a no-op now (already chosen).
      page.eval("maybeShowAreaPicker()")
      page.evalBool("!document.getElementById('area-picker-overlay')") shouldBe true
    }
  }

  it should "hold focus while up, and on Escape go away for this visit without remembering a choice" in {
    onAreaPicker { page =>
      page.evalBool("!!document.activeElement.closest('#area-picker-overlay')") shouldBe true
      page.eval("document.getElementById('format-filter-btn').focus()")
      page.evalBool("!!document.activeElement.closest('#area-picker-overlay')") shouldBe true

      pressEscape(page)
      // The press leaves the page in front (see `pressKey`): a hidden page renders
      // no frame, so its dialog's `close` -- and the picker's removal -- may never come.
      a[RuntimeException] should be thrownBy page.waitFor("document.visibilityState !== 'visible'", timeoutMs = tools.SpecTimeouts.quiet(scala.concurrent.duration.FiniteDuration(300, "ms")).toMillis.toInt)
      page.waitFor("!document.getElementById('area-picker-overlay')")
      page.evalBool("localStorage.getItem('areasChosen:' + CURRENT_CITY) === null") shouldBe true
      page.evalString("localStorage.getItem('disabledCinemas')") shouldBe "[]"
    }
  }

  // The master row above the areas — the picker's counterpart of the Filtry
  // panel's `#cinema-all`. Deselect-all is the one that earns it: a metro with
  // five or eighteen areas is faster cleared and re-ticked than unticked one
  // row at a time.
  it should "select and deselect every area from the master row" in {
    onAreaPicker { page =>
      def areasChecked = page.evalInt("__filtry.pickerAreasChecked()")
      def clickAll()   = page.eval("__filtry.togglePickerAll()")

      // Starts all-checked, mirroring the pre-selected areas.
      page.evalBool("document.getElementById('area-picker-all').checked") shouldBe true
      areasChecked shouldBe 2

      // Deselect all, then select all again.
      clickAll()
      areasChecked shouldBe 0
      clickAll()
      areasChecked shouldBe 2

      // Unticking one area drops the master to indeterminate; re-ticking it
      // restores the full check.
      page.eval("__filtry.setPickerArea(1, false, true)")
      page.evalBool("document.getElementById('area-picker-all').checked") shouldBe false
      page.evalBool("document.getElementById('area-picker-all').indeterminate") shouldBe true
      page.eval("__filtry.setPickerArea(1, true, true)")
      page.evalBool("document.getElementById('area-picker-all').checked") shouldBe true
      page.evalBool("document.getElementById('area-picker-all').indeterminate") shouldBe false

      // Deselect-all then confirm disables every cinema in the city.
      clickAll()
      page.eval("document.querySelector('#area-picker-overlay button').click()")
      page.evalInt("JSON.parse(localStorage.getItem('disabledCinemas')).length") shouldBe
        page.evalInt("ALL_CINEMAS.length")
    }
  }

  // ── Date filter ↔ URL round-trip ───────────────────────────────────────────
  //
  // `?date=` is the pasteable representation of the navbar's #date-filter:
  // selecting a day must rewrite the URL (so the link survives a copy/paste),
  // and opening a URL that already carries the parameter must seed the selector
  // before `applyFilters()` runs.

  "the date filter ↔ URL sync" should "add ?date= when a non-default day is selected" in {
    onPath("/") { page =>
      page.eval("document.getElementById('date-filter').value = 'tomorrow'; onDateChange()")
      page.evalString("new URL(location.href).searchParams.get('date')") shouldBe "tomorrow"
    }
  }

  it should "strip ?date= when the user returns to the 'today' default" in {
    onPath("/?date=tomorrow") { page =>
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
      page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
      page.evalBool("new URL(location.href).searchParams.has('date')") shouldBe false
    }
  }

  it should "apply ?date= on first paint so showtimes load pre-filtered" in {
    onPath("/?date=anytime") { page =>
      page.evalString("document.getElementById('date-filter').value") shouldBe "anytime"
    }
  }

  it should "ignore an unrecognised ?date= value and keep the 'today' default" in {
    onPath("/?date=bogus") { page =>
      page.evalString("document.getElementById('date-filter').value") shouldBe "today"
    }
  }

  // ── Generic filter ↔ URL sync ───────────────────────────────────────────────
  //
  // The date selector is the only filter that writes back to the URL on
  // every change (so day-stepping survives a copy/paste). The rest of the
  // panel — radio / checkbox / text / submenu — stays local until the user
  // explicitly hits the Filtry "Skopiuj link do schowka" button, which calls
  // `copyFilterLinkToClipboard()`. That helper folds the full filter state
  // into the URL and pushes it to the clipboard. Tests below trip it
  // directly (`copyFilterLinkToClipboard()`) to assert the URL shape per
  // filter; boot-from-URL is asserted with the same `?parameter=` shape on a
  // fresh page.

  "a non-date filter change" should "leave the URL alone until the Copy button is pressed" in {
    onPath("/") { page =>
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').click(); document.getElementById('format-imax').click()")
      // Neither click is reflected in the URL — only Copy commits state.
      page.evalBool("new URL(location.href).searchParams.has('dim')")  shouldBe false
      page.evalBool("new URL(location.href).searchParams.has('imax')") shouldBe false
    }
  }

  "format Wymiar = 3D" should "round-trip through ?dim=3D when the Copy button is used" in {
    onPath("/") { page =>
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').click(); copyFilterLinkToClipboard()")
      page.evalString("new URL(location.href).searchParams.get('dim')") shouldBe "3D"
    }
    onPath("/?dim=3D") { page =>
      page.evalBool("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').checked") shouldBe true
    }
  }

  "format Wersja = DUB" should "round-trip through ?lang=DUB when the Copy button is used" in {
    onPath("/?lang=DUB") { page =>
      page.evalBool("document.querySelector('input[name=\"format-lang\"][value=\"DUB\"]').checked") shouldBe true
      page.eval("document.querySelector('input[name=\"format-lang\"][value=\"\"]').click(); copyFilterLinkToClipboard()")
      page.evalBool("new URL(location.href).searchParams.has('lang')") shouldBe false
    }
  }

  "the IMAX checkbox" should "round-trip through ?imax=1 when the Copy button is used" in {
    onPath("/") { page =>
      page.eval("document.getElementById('format-imax').click(); copyFilterLinkToClipboard()")
      page.evalString("new URL(location.href).searchParams.get('imax')") shouldBe "1"
    }
    onPath("/?imax=1") { page =>
      page.evalBool("document.getElementById('format-imax').checked") shouldBe true
    }
  }

  it should "not render on a listing without an IMAX showtime, and the rest of the panel still works" in {
    onPath("/no-imax") { page =>
      page.evalBool("document.getElementById('format-imax') === null") shouldBe true
      // Wyczyść used to reach for the checkbox unconditionally; a throw here
      // would leave every other axis un-reset.
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').click(); resetFormatFilter()")
      page.evalBool("document.querySelector('input[name=\"format-dim\"][value=\"\"]').checked") shouldBe true
    }
  }

  it should "leave the listing unfiltered when ?imax=1 reaches a listing without one" in {
    var all = 0
    onPath("/no-imax") { page => all = visibleCardCount(page) }
    all should be > 0
    onPath("/no-imax?imax=1") { page => visibleCardCount(page) shouldBe all }
  }

  "the from-hour filter" should "round-trip through ?from=HH:MM when the Copy button is used" in {
    onPath("/") { page =>
      page.eval("document.getElementById('from-hour').value = '18'; document.getElementById('from-minute').value = '30'")
      page.eval("onFormatChange(); copyFilterLinkToClipboard()")
      page.evalString("new URL(location.href).searchParams.get('from')") shouldBe "18:30"
    }
    onPath("/?from=20:15") { page =>
      page.evalString("document.getElementById('from-hour').value")   shouldBe "20"
      page.evalString("document.getElementById('from-minute').value") shouldBe "15"
    }
  }

  "the search input" should "round-trip through ?q= when the Copy button is used" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      page.eval("document.getElementById('search-input').value = 'Diabeł'; applyFilters(); copyFilterLinkToClipboard()")
      page.evalString("new URL(location.href).searchParams.get('q')") shouldBe "Diabeł"
    }
    onPath("/?q=Diab%C5%82eb") { page =>
      // The character class is round-tripped, not interpreted — the parameter
      // lands in the input verbatim so the same `q=…` link reproduces the
      // same filter result.
      page.evalString("document.getElementById('search-input').value") shouldBe "Diabłeb"
    }
  }

  "the Filtry submenu panels" should "build lazily — empty at boot, populated on first Filtry open" in {
    onPath("/") { page =>
      // Perf: the grid-scanning lists (genre/room/…) are NOT built at boot — so
      // first paint doesn't pay for scanning ~190 cards into hidden dropdowns.
      page.evalInt("document.querySelectorAll('#genre-list input').length") shouldBe 0
      page.evalInt("document.querySelectorAll('#room-list input').length")  shouldBe 0
      openFiltry(page)
      // Opening Filtry builds them on demand.
      page.evalInt("document.querySelectorAll('#genre-list input').length") should be > 0
      page.evalInt("document.querySelectorAll('#room-list input').length")  should be > 0
    }
  }

  // A screen reader heard the funnel and every fold row as inert: nothing said
  // whether the panel or a list was open, and the fold rows — plain `<div>`s
  // with an onclick — could not be reached or opened from the keyboard at all.
  "the Filtry panel and its folds" should "say whether they are open, and open from the keyboard" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      val expanded = (selector: String) =>
        page.evalString(s"document.querySelector('$selector').getAttribute('aria-expanded')")
      expanded("#format-filter-btn") shouldBe "false"
      openFiltry(page)
      expanded("#format-filter-btn") shouldBe "true"

      page.evalString("document.getElementById('genre-row').getAttribute('role')") shouldBe "button"
      page.evalInt("document.getElementById('genre-row').tabIndex") shouldBe 0
      expanded("#genre-row") shouldBe "false"
      page.eval("document.getElementById('genre-row').focus()")
      page.eval("document.getElementById('genre-row').dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }))")
      page.evalString("document.getElementById('genre-list').style.display") shouldBe ""
      expanded("#genre-row") shouldBe "true"

      // A cinema fold built at runtime behaves the same.
      val header = "#room-list .room-cinema-header"
      expanded(header) shouldBe "false"
      page.eval(s"document.querySelector('$header').dispatchEvent(new KeyboardEvent('keydown', { key: ' ', bubbles: true }))")
      expanded(header) shouldBe "true"

      page.eval("document.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape' }))")
      expanded("#format-filter-btn") shouldBe "false"
    }
  }

  "unchecking a country" should "leave ?country= listing the still-checked countries (inclusion set, captured on Copy)" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      openFiltry(page)
      val firstCountry = page.evalString(
        "document.querySelector('#country-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      firstCountry should not be ""
      page.eval("document.querySelector('#country-list input[type=\"checkbox\"]:not(.submenu-all)').click(); copyFilterLinkToClipboard()")
      val included = page.evalString(
        "new URL(location.href).searchParams.getAll('country').join('|')"
      ).split('|').toSet
      included should not contain firstCountry
      included.size should be > 0
    }
  }

  "?country= on boot" should "check exactly the named countries (inclusion set)" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      openFiltry(page)
      // Pick one country known to be in the corpus, then drive a second tab
      // via the URL-derived state and assert ONLY that country is checked.
      val firstCountry = page.evalString(
        "document.querySelector('#country-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      onPath("/?country=" + java.net.URLEncoder.encode(firstCountry, "UTF-8")) { page2 =>
        page2.evalBool(s"__filtry.isChecked('#country-list', ${jsString(firstCountry)})") shouldBe true
        page2.evalBool(s"__filtry.othersChecked('#country-list', ${jsString(firstCountry)})") shouldBe false
      }
    }
  }

  "the Gatunek submenu" should "list genre entries pulled from the cards' data-genres on /" in {
    onPath("/") { page =>
      openFiltry(page)
      val rowCount = page.evalInt(
        "document.querySelectorAll('#genre-list input[type=\"checkbox\"]:not(.submenu-all)').length"
      )
      rowCount should be > 0
      page.evalString(
        "document.querySelector('#genre-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      ) should not be ""
    }
  }

  "?genre= on boot" should "check exactly the named genre (inclusion set)" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      openFiltry(page)
      val firstGenre = page.evalString(
        "document.querySelector('#genre-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      firstGenre should not be ""
      onPath("/?genre=" + java.net.URLEncoder.encode(firstGenre, "UTF-8")) { page2 =>
        page2.evalBool(s"__filtry.isChecked('#genre-list', ${jsString(firstGenre)})") shouldBe true
        page2.evalBool(s"__filtry.othersChecked('#genre-list', ${jsString(firstGenre)})") shouldBe false
      }
    }
  }

  "ticking one genre in Filtry" should "keep a film that lists no genre visible and hide one with only other genres" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      // The first card is made genre-less in the grid's own facts; the genre kept is the first of a card with a genre.
      val kept = page.evalString(
        """(function () {
          |  var cols = [...document.querySelectorAll('.col[data-genres]')];
          |  var chosen = cols[0].dataset.genres.split('|')[0];
          |  var bare = cols.find(function (c) { return c.dataset.genres.split('|').indexOf(chosen) < 0; }) || cols[cols.length - 1];
          |  bare.removeAttribute('data-genres');
          |  document.querySelectorAll('.col[data-title]').forEach(function (c) { c.removeAttribute('data-probe'); });
          |  bare.setAttribute('data-probe', 'bare');
          |  var other = cols.find(function (c) { return c !== bare && c.dataset.genres.split('|').indexOf(chosen) < 0; });
          |  if (other) other.setAttribute('data-probe', 'other');
          |  buildIndex();
          |  return chosen;
          |})()""".stripMargin)
      openFiltry(page)
      page.eval(
        s"""[...document.querySelectorAll('#genre-list input[type="checkbox"]:not(.submenu-all)')]
           |  .forEach(function (c) { if (c.value !== ${jsString(kept)}) c.click(); });
           |applyFilters()""".stripMargin)
      def shown(probe: String) = page.evalString(s"document.querySelector('.col[data-probe=$probe]').style.display") != "none"
      shown("bare") shouldBe true
      page.evalBool("!document.querySelector('.col[data-probe=other]')") shouldBe false
      shown("other") shouldBe false
    }
  }

  "a genre pill on a film card" should "link to the /{city}/movies?genre= browse page for that genre" in {
    onPath("/") { page =>
      val href = page.evalString("document.querySelector('.col[data-genres] a.pill.genre')?.getAttribute('href') || ''")
      href should startWith(cityPrefix + "/movies?genre=")
    }
  }

  "disabling a cinema in Filtry" should "leave ?cinema= listing the still-enabled cinemas (inclusion set, captured on Copy)" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      // The cinema-picker checkbox has no `value` attribute (the cinema name
      // is captured by closure in its `onchange` handler), so the cinema
      // identity is in the adjacent label text, not on `cb.value`.
      val cinema = page.evalString("__filtry.uncheckFirstCinema()")
      cinema should not be ""
      page.eval("copyFilterLinkToClipboard()")
      val enabled = page.evalString(
        "new URL(location.href).searchParams.getAll('cinema').join('|')"
      ).split('|').toSet
      // The URL carries the canonical cinema displayNames of every enabled
      // cinema (i.e. ALL_CINEMAS minus the one just disabled). Look up what
      // landed in disabledCinemas to find the canonical for the one we toggled.
      val disabled = page.evalString("__filtry.disabled()[0] || ''")
      enabled should not contain disabled
      enabled.size should be > 0
      // Reset the LS so neighbouring tests start with the default all-enabled
      // cinema set. localStorage persists across tabs inside the same Chrome
      // session — without this, "Empty state" et al. would silently filter
      // half the corpus out.
      page.eval("localStorage.removeItem('disabledCinemas')")
    }
  }

  // ── Cinema picker across a city switch ──────────────────────────────────────
  //
  // `disabledCinemas` is ONE global localStorage list shared by every city.
  // Switching city is a full navigation that leaves it untouched, so a cinema
  // deselected in another city stays in the list even though it isn't one of
  // this city's cinemas. The bug: the selected-count and the "Wszystkie kina"
  // checkbox were derived from the RAW list, so an other-city name made the
  // count read one short of this city's total and wrongly flipped the master
  // checkbox to indeterminate the moment you arrived. The fix scopes every
  // count/select-all derivation to the cinemas that actually belong to this
  // city; this spec pins that down (Poznań is the rendered city, so any
  // non-Poznań name stands in for "deselected elsewhere").

  // A cinema name guaranteed NOT to be in the rendered (Poznań) corpus —
  // a real Kraków cinema, so it reads like genuine cross-city state.
  private val foreignCinema = "Kino Pod Baranami"

  "a cinema deselected in another city" should "not pollute this city's count or Wszystkie-kina state" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      // Sanity: the stand-in really is foreign to this city, else the test
      // would assert nothing.
      page.evalBool(s"ALL_CINEMAS.includes(${jsString(foreignCinema)})") shouldBe false

      page.eval(s"localStorage.setItem('disabledCinemas', ${jsString(s"""["$foreignCinema"]""")})")
      page.reload()
      pinDateFilterAnytime(page)

      // Every one of THIS city's cinemas is actually selected …
      page.evalBool(
        "[...document.querySelectorAll('#cinema-list input[type=\"checkbox\"]')].every(cb => cb.checked)"
      ) shouldBe true
      // … so the master checkbox is fully checked, not indeterminate …
      page.evalBool("document.getElementById('cinema-all').checked")       shouldBe true
      page.evalBool("document.getElementById('cinema-all').indeterminate") shouldBe false
      // … and the funnel icon stays neutral — a foreign-city deselection is
      // no narrowing of THIS city, so nothing "Wyczyść" would clear is set.
      page.evalBool("document.getElementById('format-filter-btn').classList.contains('filters-active')") shouldBe false

      clearLocalStorage(page)
    }
  }

  /** The listing reloaded, at any date, with this city's first cinema deselected alongside the stale foreign entry. */
  private def reloadWithFirstAndForeignCinemaDeselected(page: CdpPage): Unit = {
    val here = page.evalString("ALL_CINEMAS[0]")
    page.eval(
      s"localStorage.setItem('disabledCinemas', JSON.stringify([${jsString(foreignCinema)}, ${jsString(here)}]))"
    )
    page.reload()
    pinDateFilterAnytime(page)
  }

  it should "still flip count + master state when a cinema of THIS city is the one deselected" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      reloadWithFirstAndForeignCinemaDeselected(page)

      // First checkbox (ALL_CINEMAS[0] order) off, the rest on.
      page.evalBool("__filtry.onlyFirstCinemaOff()") shouldBe true
      page.evalBool("document.getElementById('cinema-all').checked")       shouldBe false
      page.evalBool("document.getElementById('cinema-all').indeterminate") shouldBe true
      // An in-city deselection IS a filter "Wyczyść" clears, so the funnel
      // lights (unlike the foreign-only case above, which leaves it neutral).
      page.evalBool("document.getElementById('format-filter-btn').classList.contains('filters-active')") shouldBe true

      clearLocalStorage(page)
    }
  }

  "Wszystkie kina → select-all" should "drop only this city's cinemas, preserving deselections made elsewhere" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      reloadWithFirstAndForeignCinemaDeselected(page)

      // Boot state is indeterminate (one in-city cinema off); clicking flips
      // it to checked → toggleAllCinemas(true).
      page.eval("document.getElementById('cinema-all').click()")

      // The foreign deselection survives; this city's entry is gone.
      page.eval("__filtry.disabled()").as[Seq[String]] shouldBe Seq(foreignCinema)
      page.evalBool("document.getElementById('cinema-all').checked")       shouldBe true
      page.evalBool("document.getElementById('cinema-all').indeterminate") shouldBe false

      clearLocalStorage(page)
    }
  }

  "Wszystkie kina → deselect-all" should "add every cinema of this city on top of deselections made elsewhere" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      page.eval(s"localStorage.setItem('disabledCinemas', ${jsString(s"""["$foreignCinema"]""")})")
      page.reload()
      pinDateFilterAnytime(page)

      // Boot state is fully checked (no in-city cinema disabled); clicking
      // unchecks it → toggleAllCinemas(false).
      page.eval("document.getElementById('cinema-all').click()")

      // Disabled set is now the foreign entry PLUS every cinema of this city.
      val disabled  = page.eval("__filtry.disabled()").as[Seq[String]].toSet
      val inThisCity = page.eval("ALL_CINEMAS").as[Seq[String]]
      disabled should contain (foreignCinema)
      inThisCity.foreach(c => disabled should contain (c))
      disabled.size shouldBe inThisCity.size + 1
      page.evalBool("document.getElementById('cinema-all').checked")       shouldBe false
      // Every in-city cinema is disabled, so the master is unchecked, not
      // indeterminate.
      page.evalBool("document.getElementById('cinema-all').indeterminate") shouldBe false

      clearLocalStorage(page)
    }
  }

  // ── Cinema+room (Sale) filter ───────────────────────────────────────────────

  "the Sale (room) submenu" should "list one entry per (cinema, room) pair on /" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      val rowDisplay = page.evalString("document.getElementById('room-row').style.display")
      rowDisplay should not be "none"
      val rowCount = page.evalInt("document.querySelectorAll('#room-list input[type=\"checkbox\"]:not(.submenu-all)').length")
      rowCount should be > 0
      val firstValue = page.evalString(
        "document.querySelector('#room-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      firstValue should include ("|")
    }
  }

  it should "group rooms under a cinema header that's clickable to expand" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      val headerCount = page.evalInt("document.querySelectorAll('#room-list .room-cinema-header').length")
      headerCount should be > 1

      // Inner room list starts collapsed.
      page.evalString(
        "document.querySelector('#room-list .room-cinema-list').style.display"
      ) shouldBe "none"

      // Clicking the first cinema header expands it.
      page.eval("document.querySelector('#room-list .room-cinema-header').click()")
      page.evalString(
        "document.querySelector('#room-list .room-cinema-list').style.display"
      ) should not be "none"
    }
  }

  it should "sort rooms inside a cinema naturally — Sala 10 after Sala 9, not after Sala 1" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)

      // Pick a cinema known to have rooms numbered past 9 (Multikino Stary
      // Browar / Cinema City sites in the fixture corpus). Then assert the
      // DOM order matches natural-sort: the index of "Sala 9" is less than
      // the index of "Sala 10", not the other way around.
      val rooms = page.evalString("__filtry.roomsPastNine()")
      rooms should not be ""
      val list = rooms.split('|').toIndexedSeq
      val ix9  = list.indexOf("Sala 9")
      val ix10 = list.indexOf("Sala 10")
      ix9  should be >= 0
      ix10 should be >= 0
      ix9 should be < ix10
    }
  }

  it should "show a per-cinema count badge once a room is unchecked" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      // Pick a header whose inner list has ≥ 2 rooms so unchecking one
      // leaves a visible "1/N" state instead of a hidden "0/N".
      val total = page.evalInt("__filtry.uncheckARoom()")
      total should not be 0
      val expectedBadge = (total - 1) + "/" + total
      val badgeText = page.evalString("__filtry.firstRoomBadge()")
      badgeText shouldBe expectedBadge
    }
  }

  it should "narrow visible badges to only the picked room when a single Sala is checked" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      val baseline = visibleBadgeCount(page)
      baseline should be > 1

      val targetPair = page.evalString(
        "document.querySelector('#room-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      val pipeIndex = targetPair.indexOf('|')
      val cinema  = targetPair.substring(0, pipeIndex)
      val room    = targetPair.substring(pipeIndex + 1)

      page.eval(s"__filtry.onlyRoom(${jsString(targetPair)})")

      val narrowed = visibleBadgeCount(page)
      narrowed should be < baseline
      narrowed should be > 0

      // Every visible badge must be in the picked (cinema, room) — the
      // include-list filter excludes "no-room" badges entirely.
      val allMatch = page.evalBool(s"__filtry.badgesAllIn(${jsString(cinema)}, ${jsString(room)})")
      allMatch shouldBe true
    }
  }

  it should "leave the still-checked (cinema|room) pairs in ?room= (inclusion set, captured on Copy)" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      val targetPair = page.evalString(
        "document.querySelector('#room-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      page.eval("document.querySelector('#room-list input[type=\"checkbox\"]:not(.submenu-all)').click(); copyFilterLinkToClipboard()")
      val included = page.evalString(
        "new URL(location.href).searchParams.getAll('room').join('||')"
      ).split("\\|\\|").toSet
      included should not contain targetPair
      included.size should be > 0
    }
  }

  it should "apply ?room= to check ONLY the named (cinema|room) pair on boot (inclusion set)" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      openFiltry(page)
      val targetPair = page.evalString(
        "document.querySelector('#room-list input[type=\"checkbox\"]:not(.submenu-all)').value"
      )
      onPath("/?date=anytime&room=" + java.net.URLEncoder.encode(targetPair, "UTF-8")) { page2 =>
        page2.evalBool(s"__filtry.isChecked('#room-list', ${jsString(targetPair)})") shouldBe true
        page2.evalBool(s"__filtry.othersChecked('#room-list', ${jsString(targetPair)})") shouldBe false
      }
    }
  }

  // ── Empty state ────────────────────────────────────────────────────────────

  "the #no-films empty state" should "show when the search yields zero matches and hide when cleared" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      page.evalString("document.getElementById('no-films').style.display") shouldBe "none"

      page.eval("document.getElementById('search-input').value = 'zzzzz_no_match'; applyFilters()")
      visibleCardCount(page) shouldBe 0
      page.evalString("document.getElementById('no-films').style.display") should not be "none"
      page.evalBool("document.getElementById('no-films').textContent.includes('Brak repertuaru.')") shouldBe true

      page.eval("document.getElementById('search-input').value = ''; applyFilters()")
      visibleCardCount(page) should be > 0
      page.evalString("document.getElementById('no-films').style.display") shouldBe "none"
    }
  }
  /* ── Restored form state ────────────────────────────────────────────────
   *
   * Reported from prod: "/uk/manchester/?date=tomorrow occasionally renders
   * empty on iPhone Safari -- and only tomorrow."
   *
   * A history navigation (tap a film, press Back -- the site's commonest
   * gesture on a phone) has the engine replay saved form state onto the
   * re-parsed document. It matches controls POSITIONALLY, and by the time the
   * state was saved the page had grown the cinema/genre/room checkboxes the
   * Filtry panel builds at runtime; the fresh parse has none of them, so the
   * saved "checked" values land on the STATIC controls instead. Measured in
   * WebKit against prod: `#format-imax` came back checked -- no `checked`
   * attribute, no script touching it -- on a page nobody had filtered, and 636
   * of tomorrow's 647 showtime badges went `display:none`, leaving 2 cards.
   *
   * That it reads as "only tomorrow" is the badge loop: `applyFilters` visits
   * badges ONLY inside date-groups that pass the day predicate, so a phantom
   * badge filter empties the day being looked at and leaves every other day's
   * badges untouched -- which is exactly what makes the day pills look fine.
   *
   * These drive the engine's move directly: set the control WITHOUT firing
   * `change` (a restore does not), then boot.
   */

  "a filter control the engine restored" should "not survive boot as a phantom filter" in {
    onPath("/?date=tomorrow") { page =>
      val before = visibleCardCount(page)
      withClue("fixture has no films tomorrow, so this proves nothing: ") { before should be > 0 }

      page.eval("document.getElementById('format-imax').checked = true; bootView()")

      page.evalBool("document.getElementById('format-imax').checked") shouldBe false
      visibleCardCount(page) shouldBe before
      page.evalString("document.getElementById('no-films').style.display") shouldBe "none"
    }
  }

  // The reset is deliberately NARROW. Measured on a page shaped like this navbar:
  // an engine corrupts an unnamed checkbox while restoring a text input, a select
  // and a NAMED radio beside it perfectly — the (name, type) queues do not
  // interfere. So the search you typed survives Back, as it always did in Chrome
  // and, for this control, in Safari too. Clearing it bought nothing.
  it should "keep a restored search box, because that one was never corrupted" in {
    onPath("/?date=tomorrow") { page =>
      page.eval("document.getElementById('search-input').value = 'spider'; bootView()")
      page.evalString("document.getElementById('search-input').value") shouldBe "spider"
    }
  }

  it should "keep a restored sort axis and from-time for the same reason" in {
    onPath("/?date=tomorrow") { page =>
      page.eval("document.getElementById('sort-by').value = 'rating'; document.getElementById('from-hour').value = '18'; bootView()")
      page.evalString("document.getElementById('sort-by').value") shouldBe "rating"
      page.evalString("document.getElementById('from-hour').value") shouldBe "18"
    }
  }

  // The built checkboxes are what shifted the saved values onto the static ones,
  // so they opt out of being saved at all — the fix at source, ahead of the belt.
  it should "build its panel checkboxes opted out of form-state restore" in {
    onPath("/") { page =>
      val built = page.evalInt("document.querySelectorAll('#cinema-list input[type=\"checkbox\"]').length")
      withClue("no cinema checkboxes were built, so this asserts nothing: ") { built should be > 0 }
      page.evalInt(
        "[...document.querySelectorAll('#cinema-list input[type=checkbox]')].filter(c => c.getAttribute('autocomplete') !== 'off').length"
      ) shouldBe 0
    }
  }

  it should "not leave a restored day or format filter on the page, which are the two that can lie" in {
    onPath("/?date=tomorrow") { page =>
      val before = visibleCardCount(page)
      page.eval("document.getElementById('date-filter').value = 'anytime'")
      page.eval("document.querySelector('input[name=\"format-dim\"][value=\"3D\"]').checked = true; bootView()")

      page.evalBool("document.querySelector('input[name=\"format-dim\"][value=\"\"]').checked") shouldBe true
      // The URL still names the day, so that one is re-applied rather than lost.
      page.evalString("document.getElementById('date-filter').value") shouldBe "tomorrow"
      visibleCardCount(page) shouldBe before
    }
  }

  it should "still let the URL set a filter on top of the reset" in {
    onPath("/?date=tomorrow&imax=1") { page =>
      page.evalBool("document.getElementById('format-imax').checked") shouldBe true
    }
  }


  // ── Hide-film flow ─────────────────────────────────────────────────────────

  "the hide-film flow" should "write to hiddenFilms localStorage and hide the card" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val title = firstVisibleTitle(page)

      page.eval(s"__grid.hideCard(${jsString(title)})")
      page.evalBool(
        s"JSON.parse(localStorage.getItem('hiddenFilms:pl') || '[]').includes(${jsString(title)})"
      ) shouldBe true
      page.evalString(
        s"document.querySelector('.col[data-title=${jsString(title)}]').style.display"
      ) shouldBe "none"
    }
  }

  // The ✕ used to re-run the whole grid filter (applyFilters), which
  // un-truncates and re-truncates every card's showings — ~0.5s of wasted work
  // on a busy city, since hiding one card changes no other card. hideFilm now
  // takes a single-card fast path; assert it drops the card WITHOUT an
  // applyFilters() pass (this fails before the fast path: applyFilters ran once
  // per hide). A second card must stay put so we know we didn't just disable
  // the whole flow.
  it should "drop a single card without re-running the full grid filter" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val title  = firstVisibleTitle(page)
      val others = visibleCardCount(page)
      others should be > 1  // need at least one card that must survive the hide

      page.eval("__grid.countFilterPasses()")
      page.eval(s"__grid.hideCard(${jsString(title)})")

      page.evalString(
        s"document.querySelector('.col[data-title=${jsString(title)}]').style.display"
      ) shouldBe "none"
      // The fast path leaves every other visible card on screen…
      visibleCardCount(page) shouldBe (others - 1)
      // …and never falls back to the full grid filter.
      page.evalInt("__grid.filterPasses") shouldBe 0
    }
  }

  // Where the browser blocks site data (Safari "Block All Cookies", cookies
  // disabled for the site), merely READING `localStorage` throws. The hide is
  // still worth doing for the session — the list writes are guarded and fail
  // quietly — but the "only on this device" nag read `localStorage` bare, so an
  // anonymous visitor's ✕ threw before the card was dropped and nothing moved.
  // `/li` carries an OAuth provider (the nag only shows where one exists); the
  // avatar menu is removed so the page reads as the anonymous visitor's.
  it should "still drop the card where the browser blocks localStorage" in {
    onLoggedInIndex { page =>
      pinDateFilterAnytime(page)
      val title = firstVisibleTitle(page)
      page.eval(s"__grid.hideCardWithStorageBlocked(${jsString(title)})")
      page.evalString(
        s"document.querySelector('.col[data-title=${jsString(title)}]').style.display"
      ) shouldBe "none"
    }
  }

  // ── The facet listing (/{city}/filmy) ──────────────────────────────────────
  //
  // `browse.scala.html` is its own view with its own inline `applyFilters`: the
  // hidden-films set is the only axis it has (no day, cinema, format or
  // submenus), and it exposes no single-card hook, so `hideFilm` takes the
  // fall-back path through that pass. Until now nothing exercised the file at
  // all — which is how a second, unused copy of the repertoire's `setVisible`
  // sat in it referencing a field (`node.el`) the shape hasn't had in a while.

  "the facet listing's own filter pass" should "drop a hidden card and keep the rest" in {
    onPath("/filmy?country=Polska") { page =>
      clearLocalStorage(page)
      val before = page.evalInt("__grid.visibleGridCards()")
      before should be > 1

      val title = page.evalString("document.querySelector('#film-grid > .col[data-title]').dataset.title")
      page.eval(s"__grid.hideCard(${jsString(title)})")

      page.evalString(
        s"document.querySelector('.col[data-title=${jsString(title)}]').style.display"
      ) shouldBe "none"
      page.evalInt("__grid.visibleGridCards()") shouldBe (before - 1)
    }
  }

  it should "show the empty state once every film is hidden, and clear it again" in {
    onPath("/filmy?country=Polska") { page =>
      clearLocalStorage(page)
      page.eval("__grid.hideEveryCard()")
      page.evalBool("document.getElementById('no-films').style.display !== 'none'") shouldBe true
      page.evalInt("__grid.visibleGridCards()") shouldBe 0

      page.eval("localStorage.setItem('hiddenFilms:pl', '[]'); applyFilters()")
      page.evalBool("document.getElementById('no-films').style.display === 'none'") shouldBe true
      page.evalInt("__grid.visibleGridCards()") should be > 0
    }
  }

  it should "show hidden titles in the modal and restore on unhide" in {
    onPath("/") { page =>
      pinDateFilterAnytime(page)
      val title = firstVisibleTitle(page)
      page.eval(s"localStorage.setItem('hiddenFilms:pl', JSON.stringify([${jsString(title)}]))")
      page.reload()
      pinDateFilterAnytime(page)

      page.evalString(
        s"document.querySelector('.col[data-title=${jsString(title)}]').style.display"
      ) shouldBe "none"

      page.eval("openHiddenModal()")
      page.evalBool(s"__dom.texts('#hidden-modal-list .panel-item').includes(${jsString(title)})") shouldBe true

      page.eval(s"restoreFilm(${jsString(title)})")
      page.evalString(
        s"document.querySelector('.col[data-title=${jsString(title)}]').style.display"
      ) should not be "none"
      page.evalBool(
        s"JSON.parse(localStorage.getItem('hiddenFilms:pl') || '[]').includes(${jsString(title)})"
      ) shouldBe false
    }
  }

  // ── /debug/tune ± step buttons ───────────────────────────────────────────

  "the /debug/tune slider ± buttons" should "step the value and update the CSS var on the preview" in {
    onPath("/debug/tune") { page =>
      val rangeSel = "document.querySelector('.ctrl input[type=range]')"
      val varName  = page.evalString(s"$rangeSel.dataset.var")
      def sliderValue: Double = page.evalString(s"$rangeSel.value").toDouble
      // The var the production card CSS reads is set on `#scope` on load and
      // re-set on every step — so the preview re-layouts live.
      def scopeVar: String =
        page.evalString(s"document.querySelector('#scope').style.getPropertyValue(${jsString(varName)}).trim()")

      scopeVar should not be empty
      val start = sliderValue

      // The wrap holds [−, range, +] — last-child is +, first-child is −.
      val wrap = "document.querySelector('.ctrl .slider-wrap')"
      def click(child: String): Unit =
        page.eval(s"$wrap.querySelector(${jsString(child)}).click()")

      click("button.step:last-child")
      val up = sliderValue
      up should be > start
      // The CSS var tracks the slider (2-dp format + the control's unit).
      scopeVar shouldBe f"$up%.2f" + "rem"

      click("button.step:first-child")
      click("button.step:first-child")
      sliderValue should be < up
    }
  }

  // ── Expiring showtimes ────────────────────────────────────────────────────
  //
  // The rendered page is a snapshot. The server drops everything already past
  // at render time, but a tab left open through the evening keeps listing
  // screenings that have since started — so the view prunes them itself as
  // their moment passes. `showtimeNow()` is the page's clock (the server's
  // render instant carried forward by elapsed browser time), which is what
  // lets these tests place an expiry a few hundred ms out.

  "an expired showtime" should "be removed from the DOM, not merely hidden" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val before = page.evalInt("document.querySelectorAll('.badge-time').length")
      before should be > 0

      page.evalInt("__expiry.expireFirst(-1); pruneExpiredShowtimes()") shouldBe 1
      page.evalInt("document.querySelectorAll('.badge-time').length") shouldBe (before - 1)
    }
  }

  // `ShowingsMarkup` sends a booking link as its group's prefix + its own suffix (and
  // without the class, target and nofollow a link that is not one yet has no use for),
  // a cinema's name only as its label, and its page for the film only on its first
  // day. `_showingsHydrate` puts all of it back before any script reads the tree —
  // every link in it ends up whole, opening in a new tab, nofollowed and classed.
  private val HydratedShowings = "__expiry.hydrated()"

  "the showings tree" should "come back whole in the browser: names, booking links, cinema pages" in {
    onPath("/") { page => page.evalBool(HydratedShowings) shouldBe true }
  }

  it should "come back whole on a film page too" in {
    onPath(s"/movie/${tools.Slugify(firstFixtureTitle)}") { page => page.evalBool(HydratedShowings) shouldBe true }
  }

  // `browse.scala.html` renders the same `_filmCards` showings tree as the listing —
  // without `_showingsHydrate` its pills had no `href` at all.
  it should "come back whole on the facet listing too" in {
    onPath("/filmy?country=Polska") { page => page.evalBool(HydratedShowings) shouldBe true }
  }

  // A pill carries no `data-expires` of its own unless its day's base would get it
  // wrong (`ShowingsMarkup`): it lapses at `.date-group[data-expires-from]` plus its
  // clock time, so moving the day's base is what expires it — and only it and the
  // slots before it, never a later one.
  it should "lapse a pill at its day's base plus its clock time" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.evalBool("__expiry.lapseAtDayBase()") shouldBe true
    }
  }

  // A US pill prints "7:30 PM" (`ClockStyle.TwelveHour`), and the listing reads its
  // time back off that text: read raw, "7:30 PM" sorted before "10:00 AM", passed an
  // 18:00 from-hour filter as 7:30 and lapsed twelve hours early.
  // The page clock is live (`Date.now()`), so "not yet lapsed" sits a minute ahead:
  // a 1 ms margin lapsed whenever a millisecond ticked before the prune ran.
  it should "read a 12-hour pill's time back as the 24-hour clock it spells" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.evalBool("__expiry.twelveHourPillReadsBack()") shouldBe true
    }
  }

  it should "take its cinema-group, date-group and film card with it when it was the last one" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val cardsBefore = page.evalInt("document.querySelectorAll('#film-grid .col[data-title]').length")
      cardsBefore should be > 1

      // Expire every slot of the first card, then prune: the card itself goes,
      // and no childless cinema-group / date-group is left behind anywhere.
      page.evalBool("__expiry.lapseFirstCard()") shouldBe true
      page.evalInt("document.querySelectorAll('#film-grid .col[data-title]').length") shouldBe (cardsBefore - 1)
      page.evalBool("[...document.querySelectorAll('.cinema-group')].every(g => g.querySelector('.badge-time'))") shouldBe true
      page.evalBool("[...document.querySelectorAll('.date-group')].every(g => g.querySelector('.badge-time'))") shouldBe true
    }
  }

  it should "leave the empty state showing once every film has lapsed" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.eval("__expiry.expireAll(); pruneExpiredShowtimes()")
      page.evalInt("document.querySelectorAll('#film-grid .col[data-title]').length") shouldBe 0
      page.evalBool("document.getElementById('no-films').style.display !== 'none'") shouldBe true
    }
  }

  it should "go on its own, at the moment it lapses, with no user interaction" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      val before = page.evalInt("document.querySelectorAll('.badge-time').length")

      // Re-arm the clock with one slot lapsing shortly: nothing is pruned yet,
      // and nothing but the scheduled timer runs between here and the assert.
      page.eval("__expiry.expireFirst(300); scheduleExpiryPrune()")
      page.evalInt("document.querySelectorAll('.badge-time').length") shouldBe before

      page.waitFor(s"document.querySelectorAll('.badge-time').length === ${before - 1}")
    }
  }

  // Every time the page comes back into view it re-checks the clock over every
  // pill — 54k of them on New York. That pass looked each pill's day up from
  // the pill (`closest('.date-group')`), and ran twice: once to prune, once
  // more to find the next lapse. One walk, day by day, does both.
  it should "re-check the clock in one walk over the days, not a lookup per pill" in {
    onPath("/many-showtimes") { page =>
      val pills = page.evalInt("document.querySelectorAll('.badge-time').length")
      pills should be > 10000
      page.eval("__expiry.watchDayLookups(); document.dispatchEvent(new Event('visibilitychange'))")
      page.evalInt("__expiry.dayLookups") shouldBe 0
      page.evalInt("document.querySelectorAll('.badge-time').length") shouldBe pills
    }
  }

  // The guard that keeps expiry anchored to the SERVER's clock: the fixture
  // corpus is rendered against a pinned June-2026 `now`, so a prune reading the
  // visitor's wall clock would wipe the whole grid the moment the page loaded.
  it should "prune nothing on a freshly rendered page, whatever the visitor's clock says" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)
      page.evalInt("document.querySelectorAll('.badge-time').length") should be > 0
      page.evalInt("pruneExpiredShowtimes()") shouldBe 0
    }
  }

  /**
   * A prune re-indexes the grid, and it does so against a DOM the previous
   * filter pass has already written `display:none` all over. The rebuilt index
   * used to claim every node was on screen, which made `setVisible` — a no-op
   * when the flag already matches — skip the write that brings a row back. The
   * rows that stayed stale were the ones under a card the pass never descends
   * into: a card excluded by the SEARCH BOX (or genre/country/hidden) is
   * dismissed whole, its date- and cinema-groups untouched. Relax the filters
   * afterwards and the card returns with every showtime permanently hidden.
   *
   * Reported from prod: "/poznan/?date=tomorrow, type spider → I see no
   * screenings, only the movie card".
   */
  it should "not strand a card's showtimes hidden when the search box was narrowing the grid" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      pinDateFilterAnytime(page)

      val card = page.evalString("document.querySelector('#film-grid .col[data-title]').dataset.title")
      card should not be empty
      val badgesOfCard = s"__expiry.cardOf(${jsString(card)})"
      val baselineBadges = page.evalInt(s"$badgesOfCard.querySelectorAll('.badge-time').length")
      baselineBadges should be > 0

      // 1. A cinema filter hides the rows INSIDE every card (cinema-groups, and
      //    the date-groups left with nothing in them).
      page.eval(
        "localStorage.setItem('disabledCinemas', JSON.stringify(ALL_CINEMAS)); applyFilters()"
      )
      // 2. A search that matches nothing then excludes every card at the CARD
      //    level — the pass stops there and never revisits those hidden rows.
      page.eval("document.getElementById('search-input').value = 'zzzzz-no-such-film'; applyFilters()")

      // 3. A slot lapses: sweepExpired → buildIndex → applyFilters, all while
      //    the search is still narrowing the grid.
      page.evalInt("__expiry.expireFirst(-1); pruneExpiredShowtimes()") shouldBe 1

      // 4. The user clears both filters — everything must come back.
      page.eval("localStorage.setItem('disabledCinemas', '[]'); document.getElementById('search-input').value = ''; applyFilters()")

      withClue(s"card '$card' is on screen: ") {
        page.evalBool(s"$badgesOfCard.style.display !== 'none'") shouldBe true
      }
      withClue(s"showtimes visible under card '$card': ") {
        page.evalInt(
          s"[...$badgesOfCard.querySelectorAll('.badge-time')].filter(b => b.offsetParent !== null).length"
        ) should be > 0
      }
      // The invariant the report is an instance of: a card is only ever on
      // screen because something under it is.
      // (Also asserted below over the reported journey itself.)
      withClue("every visible card shows at least one showtime: ") {
        page.evalBool("__expiry.everyShownCardHasBadge()") shouldBe true
      }
    }
  }

  /**
   * The reported journey, end to end: "/poznan/?date=tomorrow, type spider → I
   * see no screenings, only the movie card". The test above reaches the same
   * defect through the cinema filter; this one walks the route the user took —
   * a tab open long enough for a slot to lapse, then the "Jutro" pill, then the
   * search box.
   *
   * The detail that makes it bite: the search box has to be narrowing the grid
   * at the moment the slot lapses. A card excluded at the CARD level is the one
   * case `applyFilters` dismisses whole without descending into it, so its rows
   * keep whatever the rebuilt index fabricated for them. With no filter in play
   * the prune's own pass visits every row and the flags come out honest.
   *
   * (The fixture render pins "today" to the corpus date, so today/tomorrow here
   * are the corpus's own days rather than the wall clock's.)
   */
  it should "keep the searched film's showtimes through a day change on a long-open tab" in {
    onPath("/") { page =>
      clearLocalStorage(page)

      // A film playing tomorrow — the one we'll search for once we get there.
      val film = page.evalString("__expiry.filmPlayingTomorrow()")
      withClue("no fixture film plays tomorrow: ") { film should not be empty }

      // On "today", with the search box narrowed to something else — our film is
      // off screen and its tomorrow rows are hidden.
      page.eval("document.getElementById('date-filter').value = 'today'")
      page.eval("document.getElementById('search-input').value = 'zzzzz-no-such-film'; applyFilters()")

      // The tab has been open a while: a slot lapses and the grid re-indexes.
      // The slot belongs to ANOTHER film — expiring one of this film's own would
      // cascade its card out of the DOM entirely when it's a one-screening event.
      page.evalInt(s"__expiry.lapseOneNotOf(${jsString(film)})") shouldBe 1

      // "Jutro", then the film's name in the search box.
      page.eval("document.getElementById('date-filter').value = 'tomorrow'; applyFilters()")
      page.eval(s"document.getElementById('search-input').value = ${jsString(film)}; applyFilters()")

      withClue(s"'$film' is on screen: ") {
        page.evalBool(s"__expiry.cardShown(${jsString(film)})") shouldBe true
      }
      withClue(s"showtimes visible under '$film': ") {
        page.evalInt(s"__expiry.shownBadgesOf(${jsString(film)})") should be > 0
      }
    }
  }

  // ── Midnight day rollover ─────────────────────────────────────────────────
  //
  // "Today" is baked into the render — the day pills, the default date filter,
  // the bounds `applyFilters` compares against. Once the city's clock crosses
  // midnight the whole page is a day behind, so it reloads itself rather than
  // trying to re-derive each of those in place. `#view-root[data-next-day]`
  // carries that instant, which is what lets this test bring it forward.

  "the city's midnight" should "reload the page so the listing rolls over to the next day" in {
    onPath("/") { page =>
      clearLocalStorage(page)
      // A marker on the current document instance: a real reload discards it.
      page.eval("window.__preRollover = true")
      page.eval("document.getElementById('view-root').dataset.nextDay = String(showtimeNow() + 300); scheduleDayRollover()")
      page.evalBool("window.__preRollover === true") shouldBe true

      // The rollover fires at ~550ms; the marker going is the navigation landing.
      page.waitFor("window.__preRollover === undefined && document.readyState === 'complete'")
      // The reloaded page is a working listing again — and, since its own
      // midnight is a day out, it settles rather than reloading on a loop: a
      // bounce would come within one ~250ms grace of the load, well inside this.
      page.evalInt("document.querySelectorAll('.badge-time').length") should be > 0
      page.eval("window.__postRollover = true")
      Thread.sleep(800L)
      page.evalBool("document.readyState === 'complete' && window.__postRollover === true") shouldBe true
    }
  }

  it should "be scheduled from the city's clock, not the visitor's" in {
    onPath("/") { page =>
      // Poznań renders against a pinned 2026-06-08T00:00 local, so the next
      // rollover is exactly 24h of page-uptime later — whatever timezone the
      // browser running this test happens to be in.
      page.evalInt("Math.round((Number(document.getElementById('view-root').dataset.nextDay) - showtimeNow()) / 60000)")
        .toDouble shouldBe (24 * 60.0 +- 2.0)
    }
  }

  // ── helpers ──────────────────────────────────────────────────────────────

  /** Wait until every hiddenFilms write this page has made so far has come back
   *  — the tail of `shared.js`'s per-country write chain. A negative check ("no
   *  PUT for X") read after this is final, not a guess at how long a request takes. */
  private def awaitHiddenFilmsWrites(page: CdpPage, country: String = "pl"): Unit =
    page.eval(s"(pageState.hiddenFilmsWrites[${jsString(country)}] || Promise.resolve()).then(() => true)")

  /** Hold each `GET /api/me/state` this tab makes -- the boot's language reconcile -- for `delayMs` in the browser
   *  before it goes out, as a slow runner answers it (Main #2201), without holding the one-at-a-time fixture server
   *  every other request waits on. Every other request is left alone. */
  private def answerStateReadsLate(page: CdpPage, delayMs: Long): Unit = {
    val later = java.util.concurrent.Executors.newSingleThreadScheduledExecutor()
    page.onEvent("Fetch.requestPaused") { params =>
      val go: Runnable = () => page.send("Fetch.continueRequest", Json.obj("requestId" -> (params \ "requestId").as[String]))
      val read = (params \ "request" \ "method").asOpt[String].contains("GET")
      later.schedule(go, if read then delayMs else 0L, java.util.concurrent.TimeUnit.MILLISECONDS)
    }
    page.send("Fetch.enable", Json.obj("patterns" -> Json.arr(Json.obj("urlPattern" -> "*/api/me/state"))))
  }

  private def clearLocalStorage(page: CdpPage): Unit =
    page.eval("localStorage.clear(); applyFilters()")

  private def visibleBadgeCount(page: CdpPage): Int = page.evalInt("__grid.visibleBadges()")

  private def visibleCardCount(page: CdpPage): Int = page.evalInt("__grid.visibleCards()")

  /** Pipe-joined titles of the visible `/` grid cards in current DOM order —
   *  used to assert the sort axis reorders (and restores) the grid. */
  private def visibleTitleOrder(page: CdpPage): String = page.evalString("__grid.titleOrder()")

  /** Point `#date-filter` at a specific ISO date and run a filter pass. The
   *  static select only carries today/tomorrow/week/anytime, so the option the
   *  URL-sync / stepDate path would have added is added here first. */
  private def selectSpecificDay(page: CdpPage, day: String): Unit =
    page.eval(s"__grid.selectDay(${jsString(day)})")

  /** Each visible card's earliest VISIBLE showtime on `day`, in current DOM
   *  order — the key `sortByEarliestVisible` claims to have sorted on, read back
   *  off the rendered grid. Reads `slotTime` (what `badgeFacts` reads) rather
   *  than badge text, which also carries the format chip. Cards showing nothing
   *  on `day` contribute nothing. */
  private def visibleEarliestTimes(page: CdpPage, day: String): Seq[String] =
    page.evalString(s"__grid.earliestTimes(${jsString(day)})").split('|').filter(_.nonEmpty).toSeq

  /** Drag left far enough to lock and arm the carousel, and keep the finger
   *  down: the NEXT day's preview column stays mounted for inspection. */
  private def dragLeftAndHold(page: CdpPage): Unit = {
    coarsePointer(page)
    page.eval(synthDrag("pointerdown", 300, 500))
    page.eval(synthDrag("pointermove", 240, 505))   // dx = -60 → lock + arm (reveals NEXT day)
    page.eval(synthDrag("pointermove", 120, 505))   // keep dragging left, stay held
  }

  /** The visible cards of the NEXT-day preview — the `.day-col` mounted to the
   *  right of `#view-root` — in the order releasing the drag would commit. */
  private def neighbourColumnTitles(page: CdpPage): String = page.evalString("__carousel.neighbourTitles()")

  /** Which day that preview column is for — the next entry in the day ring, so
   *  a commit can target the SAME day the preview showed. */
  private def neighbourDayValue(page: CdpPage): String = page.evalString("__carousel.neighbourDay()")

  /** Release below the commit threshold: the track snaps back and the clones
   *  are torn down, leaving the real day unchanged. */
  private def releaseBelowThreshold(page: CdpPage): Unit = {
    page.eval(synthDrag("pointerup", 120, 505))
    page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
  }

  /** While a directed slide is armed, `animateToDay` mounts the TARGET day's
   *  populated `.day-col` on just one flank of `#view-root` (the other flank is
   *  an empty spacer) — the right/next side for `directory > 0`, the left/previous side
   *  for `directory < 0`. Returns "next" or "previous" for whichever side holds the
   *  populated column, or "" if neither is populated (no slide in flight). This
   *  is the deterministic read of the slide direction the dropdown picked. */
  private def armedSlideSide(page: CdpPage): String = page.evalString("__carousel.armedSide()")

  /** Pick `day` from the date dropdown and read, in the SAME evaluate, whether the slide armed and from which
   *  side. A second evaluate came too late on a loaded machine (a remote pre-commit check, 2026-10-27): a stall
   *  between the two round-trips outlasted the 550 ms slide, which had committed and disarmed by the time the
   *  check ran -- "should enter from the right ..." failed with the page doing nothing wrong. */
  private def pickFromDropdown(page: CdpPage, day: String): (Boolean, String) = {
    val armed = page.eval(
      s"(() => { document.getElementById('date-filter').value = '$day'; onDateSelect(); " +
        "return [document.getElementById('day-track').classList.contains('day-track--armed'), String(__carousel.armedSide())] })()")
    (armed(0).as[Boolean], armed(1).as[String])
  }

  private def firstVisibleTitle(page: CdpPage): String = page.evalString("__grid.firstTitleWithPoster()")

  /** Pin every visible element on the page to Arial / Liberation Sans
   *  before layout-sensitive measurements. Why: the layout sweeps below
   *  read `getBoundingClientRect()` to assert "navbar fits in ≤ 2 rows"
   *  and "no horizontal overflow". Those assertions are font-metric
   *  sensitive, and Bootstrap's `--bs-font-sans-serif` resolves
   *  differently per platform:
   *
   *    - macOS local Chrome  → `system-ui` → SF Pro Text
   *    - GitHub Linux runner → `system-ui` → Ubuntu / DejaVu Sans (~3 %
   *      wider per character than SF Pro at the same px size)
   *
   *  Same CSS, different rendered widths — the sweep passes locally and
   *  fails on CI even when the production layout is fine. (Real iOS /
   *  Android users see SF Pro / Roboto, both narrow.)
   *
   *  Pinning to Arial with `Liberation Sans` as the fallback gives
   *  identical metrics on both platforms (Liberation Sans was designed
   *  to be byte-for-byte metric-compatible with Arial; both ship by
   *  default on the Ubuntu GitHub runners and on macOS). Arial is
   *  also a hair wider than SF Pro / Roboto, so the test runs as a
   *  worst-case font width — passing the assertion here means real
   *  users on narrower system fonts are even more comfortably inside
   *  the layout bounds. */
  private def pinDeterministicFont(page: CdpPage): Unit =
    page.eval("__dom.pinFont()")

  /** A real key press through CDP's input pipeline: a modal `<dialog>` closes on
   *  it (a synthetic `KeyboardEvent` never closes one), Enter activates the
   *  focused control. `text` is what keyDown types.
   *
   *  No `nativeVirtualKeyCode`: given one, macOS Chrome also hands the press to
   *  the browser's own key handling, and an Escape so sent opened (or brought
   *  forward) a `chrome://settings/help` tab ~12 ms later, hiding the page under
   *  test — every time, with 27 or with Escape's real macOS code 53. A hidden
   *  page stops rendering, and Chrome fires a `<dialog>`'s `close` from the next
   *  frame, so the area picker, which removes itself on `close`, stayed in the
   *  DOM whenever the tab was hidden before that frame (~1 in 5). */
  private def pressKey(page: CdpPage, key: String, keyCode: Int, text: String = ""): Unit =
    Seq("keyDown", "keyUp").foreach { kind =>
      page.send("Input.dispatchKeyEvent", play.api.libs.json.Json.obj(
        "type" -> kind, "key" -> key, "code" -> key, "windowsVirtualKeyCode" -> keyCode,
        "text" -> (if kind == "keyDown" then text else "")))
    }

  private def pressEscape(page: CdpPage): Unit = pressKey(page, "Escape", 27)

  /** Quote a string for embedding inside a JS expression. Round-trips
   *  Polish diacritics + apostrophes via `JSON.stringify`-compatible
   *  escaping. */
  private def jsString(s: String): String =
    play.api.libs.json.JsString(s).toString

  /** Run a single today → tomorrow animated slide and read the transition
   *  duration the production code applies to `#day-track` while it's in flight,
   *  in ms. The transition is set inside a `requestAnimationFrame`, so we wait
   *  for it to land (computed `transitionDuration` leaves `0s`) before parsing
   *  the seconds value into ms, then let the slide settle before returning. */
  private def slideDurationMs(page: CdpPage): Int = {
    page.eval("document.getElementById('date-filter').value = 'today'; onDateChange()")
    page.eval("window.animateToDay('tomorrow')")
    page.waitFor(
      "getComputedStyle(document.getElementById('day-track')).transitionDuration !== '0s'"
    )
    val ms = page.evalInt(
      "Math.round(parseFloat(getComputedStyle(document.getElementById('day-track')).transitionDuration) * 1000)"
    )
    page.waitFor("document.querySelectorAll('#day-track > .day-col').length === 0")
    ms
  }

  /** Force `prefers-reduced-motion: no-preference` so the carousel takes its
   *  animated slide path (not the reduced-motion instant-commit shortcut)
   *  regardless of the runner's OS/headless defaults — the slide-in-flight
   *  assertions need the transition to actually run. */
  private def enableSlideAnimation(page: CdpPage): Unit = emulateReducedMotion(page, "no-preference")

  /** The browser answering `prefers-reduced-motion` with `preference`. */
  private def emulateReducedMotion(page: CdpPage, preference: String): Unit =
    page.send("Emulation.setEmulatedMedia", play.api.libs.json.Json.obj(
      "features" -> play.api.libs.json.Json.arr(
        play.api.libs.json.Json.obj("name" -> "prefers-reduced-motion", "value" -> preference)
      )
    ))

  /** Make the swipe handlers — gated on `matchMedia('(pointer: coarse)')` —
   *  engage. Enabling CDP touch emulation flips the page's pointer media query
   *  to coarse reliably across headless Chrome on macOS/Linux (the
   *  `setDeviceMetricsOverride mobile:true` width path is flaky for this; see
   *  the mobile-navbar test note), which the `mobile:true` device-metrics
   *  override alone does not guarantee. */
  private def coarsePointer(page: CdpPage): Unit = {
    page.send("Emulation.setTouchEmulationEnabled", play.api.libs.json.Json.obj(
      "enabled" -> true, "maxTouchPoints" -> 5
    ))
    page.setViewport(380, 800)
    require(
      page.evalBool("matchMedia('(pointer: coarse)').matches"),
      "expected a coarse pointer after touch emulation — swipe handlers are gated on it"
    )
  }

  // Clicking a corpus-table (#t) column header sorts the data rows by that
  // column's data-* key. The heavy collapsed `tr.details` siblings are parked
  // OFF-DOM (the perf win — the sort drags only the light data rows); a row's
  // details is spliced back in, adjacent, only while it's expanded. The fixture
  // corpus is Pending/Unresolved/Done Film; the FIRST click sorts descending, so
  // by title that is Unresolved, Pending, Done, and a second click reverses it.
  private val corpusTitles = "__debugTable.titles()"
  private val attachedDetailsCount = "String(__debugTable.attachedDetails())"
  // Every EXPANDED data row is immediately followed by its own visible details row.
  private val expandedDetailsAdjacent = "__debugTable.expandedDetailsAdjacent()"

  "the /debug corpus table" should "sort data rows and keep an expanded row's details beside it" in {
    onDebug { page =>
      page.waitFor("""document.querySelectorAll('#t tbody tr.data').length === 3""")
      // Collapsed details never sit in the table — that's what keeps the sort cheap.
      page.evalString(attachedDetailsCount) shouldBe "0"
      // First click → descending; re-click → ascending.
      page.eval("""document.querySelector('#t thead th[data-key="title"]').click()""")
      page.evalString(corpusTitles) shouldBe "Unresolved Film|Pending Film|Done Film"
      page.evalString(attachedDetailsCount) shouldBe "0"
      page.eval("""document.querySelector('#t thead th[data-key="title"]').click()""")
      page.evalString(corpusTitles) shouldBe "Done Film|Pending Film|Unresolved Film"
      // Expand the first data row → its details splices in, adjacent and visible.
      page.eval("""document.querySelector('#t tbody tr.data').click()""")
      page.evalString(attachedDetailsCount) shouldBe "1"
      page.evalBool(expandedDetailsAdjacent) shouldBe true
      // Re-sort (descending) → the now-expanded row moves and its details follows it.
      page.eval("""document.querySelector('#t thead th[data-key="title"]').click()""")
      page.evalString(corpusTitles) shouldBe "Unresolved Film|Pending Film|Done Film"
      page.evalBool(expandedDetailsAdjacent) shouldBe true
    }
  }

  // The per-source breakdown (every cinema × day × showtime) is NOT in the page
  // — rendering every row's up front built one giant HTML string that OOM'd the
  // view on the full corpus. Each row's details cell ships empty and its body is
  // fetched from /debug/details on first expand. `cacheKey` is a `<dt>` only the
  // debugDetails partial renders, so it's absent until a row is opened.
  "the /debug corpus table" should "fetch a row's per-source details lazily on expand" in {
    onDebug { page =>
      page.waitFor("""document.querySelectorAll('#t tbody tr.data').length === 3""")
      // Nothing heavy in the initial document — proves the details aren't inline.
      page.evalBool("""document.body.innerHTML.indexOf('cacheKey') === -1""") shouldBe true
      // Expand the first row → its details cell fills from the fetched fragment.
      page.eval("""document.querySelector('#t tbody tr.data').click()""")
      page.waitFor("__debugTable.detailsHold('cacheKey')")
    }
  }

  // The read-model dump ships per-film COUNTS; a film's screening docs are fetched
  // on first expand — inlining every showtime of the US read model (~100k screening
  // docs) OOM'd the dev server.
  "the /debug/readmodel table" should "fetch a film's screenings lazily on expand, not ship them in the page" in {
    open("/debug/readmodel") { page =>
      page.waitFor("""document.querySelectorAll('#t tbody tr.data').length === 1""")
      page.evalBool("""document.body.innerHTML.indexOf('book.example/readmodel') === -1""") shouldBe true
      page.eval("""document.querySelector('#t tbody tr.data').click()""")
      page.waitFor(
        """[...document.querySelectorAll('.screenings-slot')].some(s => s.innerHTML.indexOf('book.example/readmodel') !== -1)""")
    }
  }

  // Regression coverage for `filterRows`/the row-click expand handler ahead of
  // extracting their shared shape (with debugReadModel.scala.html's own
  // filter+expand) into one helper both pages call — pins today's behavior so
  // the extraction can't silently change it.
  "the /debug corpus table" should "hide rows the search box doesn't match, and collapse a hidden row that was expanded" in {
    onDebug { page =>
      page.waitFor("""document.querySelectorAll('#t tbody tr.data').length === 3""")
      // Expand "Pending Film" before filtering it away.
      page.eval("__debugTable.clickRowMatching('pending')")
      page.evalString(attachedDetailsCount) shouldBe "1"

      page.eval("__dom.type('#q', 'done')")

      page.evalString("__debugTable.shownHaystacks()") should include("done film")
      page.evalInt("__debugTable.shownRows()") shouldBe 1
      // The filtered-out "Pending Film" row was expanded — collapsing it detaches
      // its details rather than leaving them orphaned behind a hidden row.
      page.evalBool("__debugTable.rowExpanded('pending')") shouldBe false
      page.evalString(attachedDetailsCount) shouldBe "0"

      // Clearing the box restores every row, still collapsed.
      page.eval("__dom.type('#q', '')")
      page.evalInt("__debugTable.shownRows()") shouldBe 3
    }
  }

  // A change-stream frame fires on ANY write to a film's document, and the common
  // one re-asserts an unchanged scrape slot: it bumps `updatedAt` and nothing the
  // row renders. Applying such a frame re-parks an EMPTY details shell, so an
  // EXPANDED row refetched its /debug/details body — 4.4 MB every ~15s for a wide
  // release on the live UK corpus, without end (12 consecutive frames for The
  // Odyssey rendered byte-identical row markup). `data-digest` on the details row
  // covers the whole record INCLUDING per-slot showtimes, so an unchanged frame is
  // dropped whole while a showtime-only change — invisible in the light data row —
  // still refetches.
  "the /debug corpus table" should "drop a change-stream frame that changed nothing, and keep an expanded row loaded" in {
    onDebugSlots { page =>
      page.waitFor("""document.querySelectorAll('#t tbody tr.data').length === 1""")
      page.eval("""document.querySelector('#t tbody tr.data').click()""")
      page.waitFor("__debugTable.detailsHold('cacheKey')")
      // Count /debug/details fetches from here on. loadDetails calls the global
      // `fetch`, so the counter sees every refetch a replayed frame provokes.
      page.eval("__debugTable.countDetailFetches()")
      def applyUpsert(frame: String): Unit =
        page.eval(s"__debugTable.applyUpsert(${jsString(slotsRowId)}, ${jsString(frame)})")
      // An UNCHANGED frame (same digest) must not refetch — and must leave the
      // loaded body in place rather than swapping in a fresh empty shell.
      applyUpsert(slotsUnchangedFrame)
      page.evalInt("__debugTable.detailFetches") shouldBe 0
      page.evalBool("__debugTable.detailsHold('cacheKey')") shouldBe true
      // A frame whose showtimes changed shifts the digest, so the open row does
      // refetch — the guard suppresses no-ops, not real updates.
      applyUpsert(slotsChangedFrame)
      page.waitFor("__debugTable.detailFetches === 1")
    }
  }

  // The "Ratings" column sorts by the COMBINED weighted score (the same
  // MovieRecord.weightedRating the main page sorts cards by), not the raw IMDb
  // value. "Done Film" tops it on Metacritic+RT with no imdbRating at all, so a
  // sort keyed on the old `data-imdbR` (which never matched its header anyway)
  // could never produce this order — it asserts the real weighted-rating sort.
  it should "sort the Ratings column by the combined weighted rating, like the main page" in {
    onDebug { page =>
      page.waitFor("""document.querySelectorAll('#t tbody tr.data').length === 3""")
      page.evalString(attachedDetailsCount) shouldBe "0"
      // First click → descending by weighted rating (highest first: 9.0, 6.0,
      // 0.0), as the main page shows.
      page.eval("""document.querySelector('#t thead th[data-key="rating"]').click()""")
      page.evalString(corpusTitles) shouldBe "Done Film|Pending Film|Unresolved Film"
      // Re-click → ascending (0.0, 6.0, 9.0).
      page.eval("""document.querySelector('#t thead th[data-key="rating"]').click()""")
      page.evalString(corpusTitles) shouldBe "Unresolved Film|Pending Film|Done Film"
      // Sorting never dragged a collapsed details row into the DOM.
      page.evalString(attachedDetailsCount) shouldBe "0"
    }
  }

  // The corpus Cinemas cell shows the distinct-cinema count plus, when a venue
  // holds more per-title slots than cinemas, the slot count in parens (`1 (2)`).
  // That bracket must sit on the SAME line as the count — a regression where the
  // unrelated expanded-details `.cinemas` grid rule leaked onto `td.cinemas` made
  // the cell a grid and dropped the `(nr)` span to its own row. Assert the cell
  // is a normal table-cell and the slot span shares the count's line, to its right.
  "the /debug Cinemas cell" should "keep the (nr) slot count on the same line as the count" in {
    onDebugSlots { page =>
      page.waitFor("""!!document.querySelector('#t tbody td.cinemas .slots')""")
      // The bracket renders because slots (2) exceed distinct cinemas (1).
      page.evalString(
        """document.querySelector('#t tbody td.cinemas').textContent.replace(/\s+/g,'')""") shouldBe "1(2)"
      // Layout: the cell is a plain table-cell (NOT a grid), and the slot span
      // sits on the count's line (tops aligned within a line) and to its right.
      page.evalBool("__debugTable.slotCountBesideCount()") shouldBe true
    }
  }

  /** Dispatch a synthetic touch `PointerEvent` of `kind` at (`x`,`y`) on the
   *  document — drives the production `pointerdown`/`pointermove`/`pointerup`
   *  carousel handlers (which arm + translate `#day-track`) without needing real
   *  CDP touch injection. `pointerType:'touch'` clears the handlers'
   *  mouse-skip + coarse-pointer gates. */
  private def synthDrag(kind: String, x: Int, y: Int): String = s"__carousel.drag('$kind', $x, $y)"

  // ── Picker country crossing: an origin boundary, not a sign-in check ─────
  //
  // `/uk`, `/de` and `/us` are one origin and share the session cookie
  // outright (its path is the host root), so crossing between them is a
  // plain navigation straight to the picked city, and stays signed in by
  // itself. kinowo.net is a different registrable domain, where no cookie
  // setting can reach. `crossCountryUrl` (`landing.scala.html`) is the
  // decision: a same-origin target gets a plain link to the exact city; a
  // genuine origin crossing always goes through `/auth/sso/start` FIRST —
  // unconditionally, not gated on a signed-in check, because
  // `SsoController.ssoStart` is a documented safe no-op when there is
  // nothing to hand over (it just redirects on through), and the picker has
  // no navbar/`#auth-menu` to read a signed-in flag off in the first place
  // (unlike the repertoire pages the retired `#country-select` lived on).
  // The one extra redirect hop this costs a signed-out visitor crossing
  // origins is the trade for never needing that check anywhere the picker
  // can be reached from.
  //
  // The fixture renders `/landing` as Poland; `window.location.origin` there
  // is the test server's own address, not the prod `kinowo.net`.

  "The picker's country crossing" should "route a same-origin pick straight to the picked city" in {
    onLanding { page =>
      val origin = page.evalString("window.location.origin")
      page.evalString("window.crossCountryUrl(window.location.origin + '/de', 'berlin')") shouldBe
        s"$origin/de/berlin/"
    }
  }

  it should "route a genuinely different origin through /auth/sso/start" in {
    onLanding { page =>
      val origin = page.evalString("window.location.origin")
      page.evalString("window.crossCountryUrl('https://showtimes.cc/uk', 'london')") shouldBe
        s"$origin/auth/sso/start?to=https%3A%2F%2Fshowtimes.cc%2Fuk&city=london"
    }
  }

  // A genuine origin crossing can't carry the picked city through `to`
  // itself: the far side matches `to` against the deployed base URLs
  // verbatim (open-redirect safety), so a query string — or a path — riding
  // inside it would be refused as "not a deployed country". The slug rides
  // BESIDE `to` instead, as its own `city=` parameter — `AuthController`
  // re-validates it against the TARGET country's own cities before trusting
  // it (see `SsoController.validatedCitySlug`), so the handoff still lands
  // on the exact city rather than bouncing to a cookie'd one.
  it should "carry the picked city's slug alongside `to`, since the handoff can't carry it inside `to`" in {
    onLanding { page =>
      page.evalString("window.crossCountryUrl('https://showtimes.cc/uk', 'london')") should endWith ("&city=london")
      page.evalString("window.crossCountryUrl('https://showtimes.cc/uk', 'london')") should include ("to=https%3A%2F%2Fshowtimes.cc%2Fuk&")
    }
  }


  // ── Who is looking, fetched rather than rendered ─────────────────────────
  //
  // The listing is handed to Cloudflare with an `s-maxage`, and a shared cache
  // may only hold a response that is byte-identical for every client. So the
  // document names nobody — not the avatar, not the display name, not a
  // logged-in flag — and `hydrateAuth` asks `/api/me` after first paint. These
  // assert both halves: the bytes on the wire carry no visitor, and the visitor
  // still ends up on screen.

  "The listing document" should "reach the browser naming nobody" in {
    onLoggedInIndex { page =>
      // The page as SERVED, re-fetched from inside the tab — the live DOM has the
      // avatar in it by now precisely because JS put it there.
      page.eval("__userState.fetchServedPage()")
      page.waitFor("__userState.servedNamesVisitor !== null")
      page.evalBool("__userState.servedNamesVisitor") shouldBe false
    }
  }

  it should "grow the avatar back from /api/me" in {
    onLoggedInIndex { page =>
      // "Tester" exists only in the `/api/me` payload — it is in no template and
      // in no fixture HTML — so finding it on screen is proof of the round trip.
      page.evalString("document.querySelector('.auth-name').textContent") shouldBe "Tester"
      page.evalBool("window.isLoggedIn()") shouldBe true
      // A real control, wired to this deployment's mount point, not a lookalike.
      page.evalString("document.querySelector('.auth-logout-form').action") should endWith ("/auth/logout")
      // And the pill it replaced is hidden rather than gone, so the sign-out swap
      // has something to put back.
      page.evalString("document.getElementById('auth-login').style.display") shouldBe "none"
    }
  }

  "A page with no OAuth provider configured" should "never ask who is looking" in {
    onPath("/") { page =>
      page.evalBool("window.isLoggedIn()") shouldBe false
      page.evalBool("!document.getElementById('auth-menu')") shouldBe true
    }
  }


  // ── Signing out ──────────────────────────────────────────────────────────
  //
  // The sign-out POST walks a redirect chain across two domains and lands on a
  // freshly rendered anonymous page. The HTML is the same bytes signed in or out
  // now, so the landing itself cannot be stale — but the avatar the visitor is
  // looking at was built from `/api/me`, and the round trip takes a moment. Two
  // halves, both asserted here: empty the section on submit, and re-fetch a page
  // that comes back signed in anyway.

  "Submitting the sign-out form" should "take the avatar down and mark the browser" in {
    onLoggedInIndex { page =>
      page.evalBool("!!document.getElementById('auth-menu')") shouldBe true
      // A synthetic `submit` event runs the listeners without navigating, so the
      // fixture page survives to be asserted on.
      page.eval("__dom.submit('.auth-logout-form')")

      page.evalString("document.getElementById('auth-menu').style.display") shouldBe "none"
      page.evalString("String(sessionStorage.getItem('signedOut'))")        shouldBe "1"
      // Tabs on one origin can share a session store; leave it as we found it so
      // the next spec's boot doesn't inherit a sign-out that never happened.
      page.eval("sessionStorage.removeItem('signedOut')")
    }
  }

  // Taking the avatar down is only half of it: the slot has to hold the way back
  // IN for the second or two the two-domain redirect chain takes, or signing out
  // reads as the login button disappearing too.
  it should "put the login pill back in the avatar's place" in {
    onLoggedInIndex { page =>
      page.setDesktopViewport(1280, 900)   // the pill is a desktop-only navbar control
      page.evalString("getComputedStyle(document.getElementById('auth-login')).display") shouldBe "none"

      page.eval("__dom.submit('.auth-logout-form')")

      page.evalString("getComputedStyle(document.getElementById('auth-menu')).display")  shouldBe "none"
      page.evalString("getComputedStyle(document.getElementById('auth-login')).display") should not be "none"
      // And it is the real control, not a lookalike: clicking it opens the modal.
      page.eval("document.getElementById('auth-login').click()")
      page.evalBool("document.querySelector('.login-modal').checkVisibility()") shouldBe true

      page.eval("sessionStorage.removeItem('signedOut')")
    }
  }

  "A page that comes back signed in after a sign-out" should "be fetched again" in {
    onLoggedInIndex { page =>
      page.eval("sessionStorage.setItem('signedOut', '1')")
      page.evalBool("window.signedOutPageIsStale()") shouldBe true

      // `timeOrigin` is minted per document, so a change is proof the browser
      // really went back for the page rather than re-running boot in place.
      //
      // WAIT FOR THE NEW DOCUMENT TO BE READY, not merely to exist: `timeOrigin`
      // changes the instant it is created, which is before its scripts have run,
      // so anything reaching for `window.…` in that gap finds nothing there. The
      // reload is driven from page JS rather than through `CdpPage.reload`, so it
      // gets none of that helper's waiting for free — this is the same
      // `readyState` gate `openPage` and `reload` both use. A fast machine wins
      // the race and CI loses it, which is how this passed here and failed there.
      val before = page.evalString("String(performance.timeOrigin)")
      page.eval("setTimeout(window.settleSignOut, 0)")
      page.waitFor(
        s"String(performance.timeOrigin) !== '$before' && document.readyState === 'complete'")

      // Cleared BEFORE the reload, so the fixture — which always renders signed
      // in — settles after one fetch instead of looping forever.
      page.evalString("String(sessionStorage.getItem('signedOut'))") shouldBe "null"
      page.evalBool("window.signedOutPageIsStale()")                 shouldBe false
    }
  }

  it should "be left alone when no sign-out is in flight" in {
    onLoggedInIndex { page =>
      page.eval("sessionStorage.removeItem('signedOut')")
      page.evalBool("window.signedOutPageIsStale()") shouldBe false
      val before = page.evalString("String(performance.timeOrigin)")
      page.eval("window.settleSignOut()")
      page.evalString("String(performance.timeOrigin)") shouldBe before
    }
  }


  // ── A sign-out that happened in another tab, or on the other domain ──────
  //
  // The sign-out mark is per tab and per origin, so it heals only the tab the
  // button was pressed in. Everything else — a second tab, and the whole of the
  // other domain — keeps showing an avatar for a session that is already gone,
  // and no cookie or cache header reaches a page that never asks again. So the
  // page asks when it returns to the foreground.

  "A signed-in page" should "know where to verify its own session" in {
    onLoggedInIndex { page =>
      // Off the sign-out form, which the server rendered with this deployment's
      // mount point already in it — so nothing new in the markup.
      page.evalString("String(window.sessionVerifyUrl())") should endWith ("/api/me")
      page.evalBool("window.sessionVerifyUrl().startsWith(window.location.origin)") shouldBe true
    }
  }

  "A signed-out page" should "have nothing to verify" in {
    onPath("/") { page =>
      page.evalString("String(window.sessionVerifyUrl())") shouldBe "null"
    }
  }

  it should "reload when the check comes back 401 — the session went while the tab sat there" in {
    onLoggedInIndex { page =>
      page.eval("__userState.answerEveryFetch(401)")
      val before = page.evalString("String(performance.timeOrigin)")

      page.eval("window.verifySessionOnReturn()")

      // Ready, not merely created: `timeOrigin` changes when the new document is
      // made, before its scripts have run.
      page.waitFor(
        s"String(performance.timeOrigin) !== '$before' && document.readyState === 'complete'")
    }
  }

  // A network blip is not evidence that anybody signed out, and throwing the
  // visitor's page away over one would be worse than the stale avatar.
  it should "leave the page alone when the check cannot be made" in {
    onLoggedInIndex { page =>
      page.eval("__userState.answerEveryFetch()")
      val before = page.evalString("String(performance.timeOrigin)")

      page.eval("window.verifySessionOnReturn()")
      Thread.sleep(300)

      page.evalString("String(performance.timeOrigin)") shouldBe before
    }
  }

  it should "not reload while the session is still good" in {
    onLoggedInIndex { page =>
      page.eval("__userState.answerEveryFetch(200)")
      val before = page.evalString("String(performance.timeOrigin)")

      page.eval("window.verifySessionOnReturn()")
      Thread.sleep(300)

      page.evalString("String(performance.timeOrigin)") shouldBe before
    }
  }

  // ── The vectors iOS and Android read too (`test/resources/`) ───────────────
  //
  // Display logic is identical on all three clients: each file's cases are driven through the
  // page's own code (`window.__vectors`, page/resources/listing/vectors.js) and must answer as the apps do.

  private def vectorFile(name: String): JsValue = Json.parse(RepoFile.read(RepoFile.locate(s"test/resources/$name")))

  /** The formats of the `/movie-tags` slots the page shows, in page order. */
  private def shownSlotFormats(page: CdpPage): Seq[String] =
    page.eval("[...document.querySelectorAll('.cinema-group .badge-time')].filter(s => s.offsetParent !== null)" +
      ".map(s => s.dataset.format || '')").as[Seq[String]]

  private def pressTag(page: CdpPage, token: String): Unit =
    page.eval(s"document.querySelector('.tag-pill[data-token=\"$token\"]').click()")

  "the film page's tag pills" should "offer a group per tag kind the showtimes vary in, nothing pressed" in {
    onPath("/movie-tags") { page =>
      page.eval("[...document.querySelectorAll('.tag-pill-group')].map(g => g.dataset.kind + ':' + " +
        "[...g.querySelectorAll('.tag-pill')].map(p => p.dataset.token).join(','))").as[Seq[String]] shouldBe
        Seq("dimension:2D,3D", "version:DUB,NAP")
      page.evalInt("document.querySelectorAll('.tag-pill[aria-pressed=\"true\"]').length") shouldBe 0
      shownSlotFormats(page) should have size (2 * tools.TaggedFormatsFilm.Formats.size + 1).toLong
    }
  }

  it should "keep only the slots carrying a pressed tag of every kind pressed, and give them all back" in {
    val all = (tools.TaggedFormatsFilm.Formats ++ tools.TaggedFormatsFilm.Formats).toVector :+ tools.TaggedFormatsFilm.LoneFormat
    onPath("/movie-tags") { page =>
      pressTag(page, "3D")
      shownSlotFormats(page) shouldBe all.filter(_.startsWith("3D"))
      pressTag(page, "DUB")
      // The lone 3D NAP cinema has nothing left: its whole group goes, not an empty label.
      shownSlotFormats(page) shouldBe Seq("3D DUB", "3D DUB")
      page.evalInt("[...document.querySelectorAll('.cinema-group')].filter(g => g.offsetParent !== null).length") shouldBe 2
      pressTag(page, "NAP")
      shownSlotFormats(page) shouldBe all.filter(_.startsWith("3D"))
      page.evalString("document.querySelector('.tag-pill[data-token=\"3D\"]').getAttribute('aria-pressed')") shouldBe "true"
      pressTag(page, "3D"); pressTag(page, "DUB"); pressTag(page, "NAP")
      shownSlotFormats(page) shouldBe all
    }
  }

  it should "show a slot exactly as format-tag-pills.json says, selection by selection" in {
    onPath("/movie-tags") { page =>
      val vectors  = vectorFile("format-tag-pills.json")
      val implied  = (vectors \ "impliedVersions").as[Map[String, String]]
      for tagCase <- (vectors \ "cases").as[Seq[JsObject]] do {
        val impliedVersion = Json.stringify(Json.toJson((tagCase \ "country").asOpt[String].flatMap(implied.get)))
        val kindOf = (tagCase \ "rows").as[Seq[JsObject]]
          .flatMap(row => (row \ "tokens").as[Seq[String]].map(_ -> (row \ "kind").as[String])).toMap
        val formats = (tagCase \ "formats").as[Seq[String]]
        for selection <- (tagCase \ "selections").as[Seq[JsObject]] do {
          val picked = (selection \ "selected").as[Seq[String]]
          val byKind = Json.stringify(Json.toJson(picked.groupBy(kindOf)))
          val shown  = page.eval(s"${Json.stringify(Json.toJson(formats))}.map(f => slotShows(slotTokensOf(f, $impliedVersion), $byKind))")
          withClue(s"${(tagCase \ "name").as[String]}, ${picked.mkString("+")}: ") {
            shown.as[Seq[Boolean]] shouldBe (selection \ "visible").as[Seq[Boolean]]
          }
        }
      }
    }
  }

  "the search's day" should "move the listing as search-day-transitions.json says, step by step" in {
    for searchCase <- (vectorFile("search-day-transitions.json") \ "cases").as[Seq[JsObject]] do {
      onPath("/") { page =>
        page.eval("__vectors.resetSearch()")
        for (step, i) <- (searchCase \ "steps").as[Seq[JsObject]].zipWithIndex do {
          val answer = Json.parse(page.evalString(s"__vectors.searchDayStep(${Json.stringify(step)})"))
          withClue(s"${(searchCase \ "name").as[String]}, step $i: ") {
            if !(step \ "pick").asOpt[Boolean].contains(true) then (answer \ "moveTo").asOpt[String] shouldBe (step \ "moveTo").asOpt[String]
            (answer \ "outsideOf").asOpt[String] shouldBe (step \ "outsideOf").asOpt[String]
          }
        }
      }
    }
  }

  "the Filtry cinema panel" should "tick, and toggle the excluded set, as cinema-filter-section.json says" in {
    val vectors  = vectorFile("cinema-filter-section.json")
    val catalogs = (vectors \ "catalogs").as[JsObject]
    onPath("/") { page =>
      for check <- (vectors \ "checks").as[Seq[JsObject]] do {
        val catalog = (catalogs \ (check \ "catalog").as[String]).get
        val answer  = Json.parse(page.evalString(
          s"__vectors.cinemaChecks(${Json.stringify(catalog)}, ${Json.stringify((check \ "disabled").get)})"))
        withClue(s"${(check \ "name").as[String]}: ") {
          (answer \ "all").as[String] shouldBe (check \ "all").as[String]
          for (cinema, state) <- (check \ "cinemas").asOpt[Map[String, String]].getOrElse(Map.empty) do
            (answer \ "cinemas" \ cinema).as[String] shouldBe state
          for (slug, state) <- (check \ "areas").asOpt[Map[String, String]].getOrElse(Map.empty) do
            (answer \ "areas" \ slug).as[String] shouldBe state
        }
      }
      for toggle <- (vectors \ "toggles").as[Seq[JsObject]] do {
        val catalog = (catalogs \ (toggle \ "catalog").as[String]).get
        val target  = (toggle \ "target").asOpt[String].fold("null")(t => Json.stringify(JsString(t)))
        val result  = page.evalString(
          s"__vectors.cinemaToggle(${Json.stringify(catalog)}, ${Json.stringify((toggle \ "disabled").get)}, " +
            s"'${(toggle \ "op").as[String]}', $target, ${(toggle \ "enabled").as[Boolean]})")
        withClue(s"${(toggle \ "name").as[String]}: ") {
          Json.parse(result).as[Seq[String]] shouldBe (toggle \ "result").as[Seq[String]].sorted
        }
      }
    }
  }

  "the day header" should "read as date-label.json says, in every language the page speaks" in {
    val vectors     = vectorFile("date-label.json")
    val currentYear = (vectors \ "currentYear").as[Int]
    onPath("/") { page =>
      try
        for c <- (vectors \ "cases").as[Seq[JsObject]]; (language, label) <- (c \ "labels").as[Map[String, String]] do {
          val date = (c \ "date").as[String]
          withClue(s"$date in $language: ") {
            page.evalString(s"__vectors.dateLabel('$date', '$language', $currentYear)") shouldBe label
          }
        }
      finally page.eval("localStorage.removeItem('kinowo_lang')")
    }
  }

  "the custom-date option" should "read as date-label.json's short labels say, in every language the page speaks" in {
    val vectors = vectorFile("date-label.json")
    onPath("/") { page =>
      try
        for c <- (vectors \ "cases").as[Seq[JsObject]]; (language, label) <- (c \ "short").as[Map[String, String]] do {
          val date = (c \ "date").as[String]
          withClue(s"$date in $language: ") {
            page.evalString(s"__vectors.dateLabelShort('$date', '$language')") shouldBe label
          }
        }
      finally page.eval("localStorage.removeItem('kinowo_lang')")
    }
  }

  "the listing's filters and sort" should "keep and order the films as film-listing.json says" in {
    val vectors = vectorFile("film-listing.json")
    val today   = (vectors \ "now").as[String].take(10)
    onPath("/") { page =>
      for c <- (vectors \ "cases").as[Seq[JsObject]] do {
        val name   = (c \ "name").as[String]
        val answer = Json.parse(page.evalString(
          s"__vectors.listing(${Json.stringify((c \ "filter").get)}, ${Json.stringify((c \ "films").get)}, '$today')")).as[Seq[JsObject]]
        val expect = (c \ "expect").as[Seq[JsObject]]
        withClue(s"$name: ") {
          answer.map(f => (f \ "title").as[String]) shouldBe expect.map(f => (f \ "title").as[String])
          for (shown, wanted) <- answer.zip(expect); slots <- (wanted \ "slots").asOpt[Seq[String]] do
            (shown \ "slots").as[Seq[String]] shouldBe slots
        }
      }
    }
  }

}

object PageJsBehaviourSpec {
  /** A share card as web_movies carries it: the path under /share-cards/<cc>/ and its version. */
  val ShareCardFile = "f0123456789abcd.jpg?v=0123456789abcdef"
}
