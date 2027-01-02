package controllers

import models.ImdbId
import play.api.Mode
import play.api.test.Helpers
import services.readmodel.{TestReadModel, WebReadModel}

/** The city-route controllers one deployment wires — the HTML pages ([[movie]])
 *  the JSON API ([[api]]), robots.txt + the sitemaps ([[crawler]]) and
 *  the legacy-address redirects ([[legacy]]) — over ONE [[CityRequests]] and ONE read model, as
 *  the composition root wires them, plus that [[WebReadModel]] so a test can
 *  `reload()` to bump the mtime. */
final case class TestCityControllers(movie: MovieController, filmPage: FilmPageController, api: MovieApiController,
                                    crawler: CrawlerController, legacy: LegacyRedirectController, readModel: WebReadModel)

/** Shared builder for fully-wired [[TestCityControllers]] backed by an in-memory
 *  read model and no live HTTP — the seam every controller spec needs. Pass the
 *  records the read model should hold. The dev-only `/debug*` pages have their
 *  own builder, [[TestDebugController]]. */
object TestCityControllers {

  /** The instant every controller built here runs at, unless a spec passes its own. */
  val clock: java.time.Clock = java.time.Clock.fixed(java.time.Instant.parse("2026-06-10T10:00:00Z"), java.time.ZoneOffset.UTC)

  /** [[clock]]'s wall-clock time in Poland — where a spec's fixture screenings are placed from. */
  def now: java.time.LocalDateTime = java.time.LocalDateTime.now(clock.withZone(java.time.ZoneId.of("Europe/Warsaw")))

  /** A film playing at Helios two hours from [[now]] — the one-row corpus most
   *  controller specs render — as the `(title, year, record)` row [[build]] takes.
   *  `otherSources` adds further sources' data beside the Helios slot. */
  def showing(
    title: String,
    year: Option[Int] = None,
    imdbId: Option[String] = None,
    posterUrl: Option[String] = None,
    otherSources: Map[models.Source, models.SourceData] = Map.empty,
  ): (String, Option[Int], models.MovieRecord) =
    (title, year, models.MovieRecord(
      imdbId = imdbId.map(ImdbId(_)),
      data = Map[models.Source, models.SourceData](models.Helios -> models.SourceData(
        title       = Some(title),
        releaseYear = year,
        posterUrl   = posterUrl,
        showtimes   = Seq(models.Showtime(now.plusHours(2), None, None, Nil)),
      )) ++ otherSources))

  def build(
    records: Seq[(String, Option[Int], models.MovieRecord)],
    mode: Mode = Mode.Test,
    // Injectable so a spec can assert what the blob cache ended up holding —
    // the "filter variants mint no blob" bound.
    responseCache: EncodedResponseCache = TestResponseCache(),
    // Which country's host this controller pretends to be. Defaults to Poland,
    // matching an unset KINOWO_COUNTRY; a spec exercising another country's
    // deployment passes it here rather than mutating the shared process env.
    //
    // This is now also what decides the UI language: `MovieController`
    // always renders `servingCountry.language`'s bundle (no per-request
    // Accept-Language/cookie resolution any more — every visitor gets the
    // same, edge-cacheable HTML), so a spec asserting on, say, the UK
    // deployment's English copy gets it for free just by passing
    // `servingCountry = Country.UnitedKingdom` — no separate `messages`
    // parameter to keep in sync any more.
    servingCountry: models.Country = models.Country.default,
    // A read model the caller built itself — and therefore still holds the
    // backing store for, so a spec can push INCREMENTAL change-stream events
    // (one city's showtime moving) rather than only a whole-corpus `reload()`.
    // Defaults to projecting `records`, which is what most specs want.
    readModel: Option[WebReadModel] = None,
    clock: java.time.Clock = clock,
    // The deployment's third-party page tags, read per render — none by default.
    pageTags: () => PageTags = () => PageTags.none,
    // Where a listing render's allocation is reported — nowhere by default.
    recordRender: (String, Long) => Unit = (_, _) => (),
    // Where each film page served is reported — nowhere by default.
    filmPageServed: (Option[String], String) => Unit = (_, _) => (),
    // The rendered film cards kept across renders — none by default; production keeps them
    // (`CaffeineFilmCardFragments`), which a spec measuring a warm render passes.
    filmCards: FilmCardFragments = FilmCardFragments.Uncached,
  ): TestCityControllers = {
    val readModel_ = readModel.getOrElse(TestReadModel.fromRecords(records))
    val service    = new MovieControllerService(readModel_, clock)
    // The REAL bundles, not Play's empty stub default — `CityRequests` resolves
    // its fixed deployment `Messages` off the `MessagesApi`, so a spec asserting
    // on actual rendered copy needs the checked-in `messages`/`messages.en`/…
    // behind it.
    val cc = Helpers.stubControllerComponents(messagesApi = testsupport.TestMessages.messagesApi)
    val cityRequests = new CityRequests(cc.messagesApi, servingCountry, readModel_, responseCache,
      now = () => service.now(), build = settings.CommitSha("unknown"))
    val movie = modules.webwiring.MovieControllerWiring.movieController(
      cc                     = cc,
      cityRequests           = cityRequests,
      movieControllerService = service,
      oauthProviders         = Set.empty,
      environment            = mode,
      minifier               = tools.Minifier.forMode(mode),
      pageTags               = pageTags,
      recordRender           = recordRender,
      filmCards              = filmCards, siteUrls = testsupport.RootUrls.siteUrls
    )
    val filmPage = new FilmPageController(cc, cityRequests, new FilmDeepLinks(readModel_, service), oauthProviders = Set.empty, tools.Minifier.forMode(mode),
      pageTags, filmPageServed, urls = testsupport.RootUrls.siteUrls)
    TestCityControllers(movie, filmPage, new MovieApiController(cc, cityRequests, service),
      new CrawlerController(cc, cityRequests, CrawlerFiles.live(servingCountry, service, readModel_)),
      new LegacyRedirectController(cc, cityRequests), readModel_)
  }
}
