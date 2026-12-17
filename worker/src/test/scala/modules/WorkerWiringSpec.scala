package modules

import java.util.concurrent.atomic.AtomicBoolean
import modules.wiring.WorkerWiring

import clients.tools.{AnyMethodByUrlHttpFetch, ScriptedByUrlHttpFetch}
import tools.SpecClock.given

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import models.{CitySlug, Country, ImdbId, TmdbId}
import services.MongoConnection
import models.ImdbIdMissing
import services.tasks.ScrapeReaper
import models.TaskType
import services.metrics.PrometheusExposition
import services.metrics.worker.WorkerHttpMetrics
import tools.{ExecutionBudget, HttpFetch, SharedExecutionBudget, TestWiring}

import scala.concurrent.duration._
import tools.ThePoint.thePoint
import tools.SpecCleanup.afterwards

/** The worker composition root must boot BOTH halves of the pipeline: the scrape side
 *  (the queue-driven `scrapeReaper`) and the identity projection (the `settleReaper`'s
 *  projection tick). `start()` is what production calls; this asserts it reaches both
 *  entry points.
 *
 *  Deterministic spy approach (no network): a `TestWiring` (disabled Mongo, stub
 *  TMDB key, in-memory task queue + freshness store so the unconditional queue
 *  path boots without a cluster) with `scrapeReaper` + `settleReaper`
 *  overridden by spy subclasses whose `start()` only records the call — the real
 *  `start()` (which schedules background pools) is never invoked for those two,
 *  so nothing touches the network. We then assert both flags flipped. */
class WorkerWiringSpec extends AnyFlatSpec with Matchers {

  class SpyWiring extends TestWiring {
    val scrapeStarted = new AtomicBoolean(false)
    val projectionStarted = new AtomicBoolean(false)
    override lazy val scrapeReaper: ScrapeReaper = {
      val scheduler = tools.DaemonExecutors.scheduler("scrape-reaper")
      val window    = services.freshness.Freshness.DefaultScrapeTtl
      val due       = new services.tasks.DueScrapes(cinemaScrapers, freshnessStore, new services.tasks.DueWindow(window))
      val admission = new services.tasks.ScrapeAdmission(cinemaScrapers.size, window, 1.minute)
      val tick      = new services.tasks.ScrapeTick(due, admission,
        new services.tasks.ScrapeEnqueuer(taskQueue, admission, _root_.tools.SpecClock.Pinned), 1.minute, scheduler = scheduler)
      new ScrapeReaper(due, tick, clock = _root_.tools.SpecClock.Pinned, scheduler = scheduler) {
        override def start(): Unit = scrapeStarted.set(true)
      }
    }

    override lazy val settleReaper: services.tasks.SettleReaper = {
      val runs = scheduledRunStore
      new services.tasks.SettleReaper(() => (), settings.SettleInterval(5.minutes), services.tasks.SettleReaper.InitialDelay(5.minutes),
          runStore = runs, clock = _root_.tools.SpecClock.Pinned, threadPools = tools.ThreadPools.Unmanaged) {
        override def start(): Unit = projectionStarted.set(true)
      }
    }
  }

  // A Filmweb-disabled country: same test seams as SpyWiring, but the per-country
  // Filmweb gate pinned off (Country is sealed with only Poland — filmwebEnabled
  // is the wiring's gate, so overriding it is how we simulate a non-Filmweb country).
  class NoFilmwebWiring extends SpyWiring {
    override protected def filmwebEnabled: Boolean = false
  }

  // A minimal wiring that varies the WorkerWiring CONSTRUCTOR (country + injected
  // budget) — which `TestWiring` can't, since it fixes the no-arg super-constructor.
  // Mongo is pinned disabled so nothing connects; we only read the derivation seams.
  class Probe(c: Country, b: ExecutionBudget, e: tools.Env = tools.Env.of())
      extends WorkerWiring(c, b, env = e) {
    override lazy val mongoConnection: MongoConnection =
      new MongoConnection(settings.MongoConnectionSettings(None, settings.MongoDatabaseName("unused")), services.MongoRequirement.Optional)
    def dbNameForTest: String              = mongoDbName.value
    def defaultScrapeCitiesForTest: Set[CitySlug] = scrapeCitiesDefault
  }

  "Constructing WorkerWiring" should "hand every country's movie cache the one intern pool the metrics bundle publishes" in {
    val shared = modules.wiring.WorkerMetrics.singleCountry(Country.default, poolSize = settings.WorkerPoolSize(1), threadPools = tools.ThreadPools.Unmanaged)
    def wiringOn(metrics: modules.wiring.WorkerMetrics) =
      new WorkerWiring(Country.default, injectedWorkerMetrics = Some(metrics)) with TestWiring
    val (first, second) = (wiringOn(shared), wiringOn(shared))
    afterwards { first.stop(); second.stop() } {
      thePoint {
        first.movieCache.stringPool should be theSameInstanceAs shared.stringPool
        second.movieCache.stringPool should be theSameInstanceAs shared.stringPool
      }
    }
  }

  it should "hand every country's poster shrinker the one gate it was given" in {
    val gate = services.sharecards.VipsPosterShrinker.newGate()
    def wiringWith(g: tools.PosterDecodeGate) =
      new WorkerWiring(Country.default, posterShrinkGate = g) with TestWiring
    val (first, second) = (wiringWith(gate), wiringWith(gate))
    afterwards { first.stop(); second.stop() } {
      thePoint {
        first.posterShrinker.gate should be theSameInstanceAs gate
        second.posterShrinker.gate should be theSameInstanceAs gate
      }
    }
  }

  "WorkerWiring.start()" should "boot both the scrape and the identity projection" in {
    val wiring = new SpyWiring
    afterwards(wiring.stop()) {
      wiring.start()
      thePoint {
        wiring.scrapeStarted.get shouldBe true
        wiring.projectionStarted.get shouldBe true
      }
    }
  }

  // The k3s move left the alerters' chat ids behind and nothing said so for weeks: an
  // alerter wired off must be on /metrics from boot, on or off, for WorkerAlerterDisabled.
  it should "publish whether each of the country's alerters is wired" in {
    val wiring = new SpyWiring
    wiring.start()
    val text = PrometheusExposition.render(wiring.workerMetrics.registry)
    wiring.stop()
    thePoint {
      Seq("filmweb_fallback", "filmweb_drop").foreach { alerter =>
        text should include regex s"""kinowo_worker_alerter_enabled\\{alerter="$alerter",country="pl"\\} [01]"""
      }
    }
  }

  // Smoothing guard: a resolution BUS EVENT must NOT fan out rating tasks. The old
  // cascade subscribed the rating fetchers to the resolution events and dumped four
  // rating tasks per event instantly (the unspread amplifier behind the midday
  // `kinowo_worker_tasks` rating spikes). Rating enqueues now come from only two
  // bounded paths: the EnrichmentReaper's capped + phase-spread corpus sweep, and the
  // identity projection's kick for the films it newly makes (a trickle). `ImdbIdMissing`
  // (the one surviving resolution event) drives id recovery alone, never a rating
  // enqueue — so publishing it on its own leaves the queue untouched.
  it should "not fan out rating tasks when a resolution event fires (only the reaper + the identity projection enqueue ratings)" in {
    val wiring = new SpyWiring
    afterwards(wiring.stop()) {
      val before = wiring.taskQueue.countByState().values.sum
      wiring.eventBus.publish(ImdbIdMissing("Dune", Some(2024), "Dune"))
      thePoint {
        wiring.taskQueue.countByState().values.sum shouldBe before
      }
    }
  }

  // Smoothing lever: the reapers are wired with the finer (≤1min) tick interval,
  // so the rating/detail sweeps enqueue a flat per-minute trickle instead of
  // dumping a 5-min-wide backlog in one tick (the residual `kinowo_worker_tasks`
  // spikes). The reapers now read the interval by-name (a live, mid-flight-
  // flippable knob), so this guards the wiring value the composition root supplies.
  it should "wire both reapers with a sub-5-minute tick interval so enqueues stay flat" in {
    val wiring = new SpyWiring
    afterwards(wiring.stop()) {
      thePoint {
        wiring.enrichmentTickInterval.value should be <= (1.minute: FiniteDuration)
        wiring.detailTickInterval.value     should be <= (1.minute: FiniteDuration)
      }
    }
  }

  // Smoothing default: scrape + enrichment + the rating refreshers share ONE
  // background concurrency budget; capping it at 4 (was 8) is what flattens the
  // per-tick CPU burst that drives the shared-cpu credit downslope — a 2026-06-27
  // live A/B showed 4 ~halved the burst (busy p95 156→58 centi-cores) at unchanged
  // scrape throughput. Guards the composition-root default against a silent bump.
  it should "cap the shared background concurrency budget at 4 by default" in {
    val wiring = new SpyWiring
    afterwards(wiring.stop()) {
      thePoint {
        wiring.backgroundBudget match {
          case budget: SharedExecutionBudget => budget.maxConcurrent shouldBe 4
          case other                         => fail(s"expected a SharedExecutionBudget, got $other")
        }
      }
    }
  }

  // Per-country Filmweb gate: a Filmweb-enabled country (Poland) wires the Filmweb
  // rating handler + bulk-refresh handler; a disabled country wires neither, so its
  // TaskWorker can't run any Filmweb task and no Filmweb source is constructed.
  "The Filmweb path" should "be wired for a Filmweb-enabled country and dropped for a disabled one" in {
    val enabled  = new SpyWiring
    enabled.ratingHandlers.map(_.taskType)   should contain (TaskType.FilmwebRating: TaskType)
    enabled.operatorHandlers.map(_.taskType) should contain (TaskType.RefreshAllFilmweb: TaskType)
    enabled.stop()

    val disabled = new NoFilmwebWiring
    afterwards(disabled.stop()) {
      thePoint {
        disabled.ratingHandlers.map(_.taskType)   should not contain (TaskType.FilmwebRating: TaskType)
        disabled.operatorHandlers.map(_.taskType) should not contain (TaskType.RefreshAllFilmweb: TaskType)
        // The other three rating sources are untouched by the gate.
        disabled.ratingHandlers.map(_.taskType) should contain allOf
          (TaskType.ImdbRating: TaskType, TaskType.RtRating: TaskType, TaskType.McRating: TaskType)
      }
    }
  }

  // The whole point of hoisting the budget into WorkerMain: N country wirings draw
  // permits from ONE shared SharedExecutionBudget (one Semaphore/cap), and each
  // wiring scopes to its own country's cities + database.
  "Two country wirings" should "share one injected background budget and scope to their own country" in {
    val budget = new SharedExecutionBudget(4)
    val w1 = new Probe(Country.Poland, budget)
    val w2 = new Probe(Country.Poland, budget)

    thePoint {
      (w1.backgroundBudget eq budget)              shouldBe true
      (w2.backgroundBudget eq budget)              shouldBe true
      (w1.backgroundBudget eq w2.backgroundBudget) shouldBe true

      w1.country shouldBe Country.Poland
      w1.defaultScrapeCitiesForTest shouldBe Country.Poland.cities.map(_.slug).toSet
      w1.dbNameForTest              shouldBe Country.Poland.mongoDb
    }
  }

  // Every knob the wiring reads comes off the Env its root handed it — not a
  // process-global — so two wirings built over different configs disagree.
  it should "read its knobs from the Env it was handed" in {
    val budget = new SharedExecutionBudget(4)
    val tuned = new Probe(Country.Poland, budget,
      tools.Env.of("MONGODB_DB" -> "kinowo_probe_db", "KINOWO_SCRAPE_TASKS_PER_VENUE" -> "3"))
    val plain = new Probe(Country.Poland, budget)
    thePoint {
      tuned.dbNameForTest       shouldBe "kinowo_probe_db"
      tuned.scrapeTasksPerVenue shouldBe settings.ScrapeTasksPerVenue(3)
      plain.dbNameForTest       shouldBe Country.Poland.mongoDb
      plain.scrapeTasksPerVenue shouldBe settings.ScrapeTasksPerVenue(1)
    }
  }

  // A wiring that only forces the pure, no-I/O catalog derivations (`detailEnrichers`)
  // for a chosen country — mirrors `Probe` above, minus the members `Probe` doesn't
  // need either.
  class DetailProbe(c: Country) extends WorkerWiring(c) {
    override lazy val mongoConnection: MongoConnection =
      new MongoConnection(settings.MongoConnectionSettings(None, settings.MongoDatabaseName("unused")), services.MongoRequirement.Optional)
    def detailEnricherClassNames: Set[String] = detailEnrichers.map(_.getClass.getSimpleName).toSet
    def fetchingGroups: Set[String] = pageFetchingEnrichers.map(_.detailGroup).toSet
    def readableGroups: Set[String] = detailEnrichers.map(_.detailGroup).toSet
  }

  // `detailEnrichers` is scoped to the worker's own country (not `cinemaScraperCatalog.all`, which spans every
  // country): Poland's worker once recorded a UK chain's detail fetches under its own /uptime. Cinema City is the
  // Polish chain-wide enricher, and a Polish worker holds it only.
  "detailEnrichers" should "exclude another country's chain-wide enricher" in {
    thePoint {
      new DetailProbe(Country.UnitedKingdom).detailEnricherClassNames should not contain "CinemaCityScraper"
    }
  }

  it should "include it for the country that actually has that chain" in {
    thePoint {
      new DetailProbe(Country.Poland).detailEnricherClassNames should contain ("CinemaCityScraper")
    }
  }

  // Cineworld's film details come with its listing (the platform's batched `movies?ids=`); cineworld.co.uk is never
  // asked for a film's details again, by a task, the reaper or the identity (the owner, 2026-12-05).
  it should "hold no Cineworld enricher: the chain's details come with its listing" in {
    val uk = new DetailProbe(Country.UnitedKingdom)
    thePoint {
      uk.detailEnricherClassNames should not contain "CineworldClient"
      uk.readableGroups should not contain "cineworld"
      uk.fetchingGroups should not contain "cineworld"
    }
  }

  // flicks.co.uk is retired: its venues' stored film pages stay readable to the identity (`detailEnrichers`), but no
  // task or reaper asks flicks.co.uk for a page (the owner, 2026-12-05: 970 of 970 reads were a Cloudflare challenge).
  "pageFetchingEnrichers" should "leave out the retired UK Flicks venues' pages, which the identity still reads" in {
    val uk     = new DetailProbe(Country.UnitedKingdom)
    val flicks = services.cinemas.common.FlicksClient.detailGroupOf(services.cinemas.common.FlicksMarket.UnitedKingdom)
    thePoint {
      uk.readableGroups should contain (flicks)
      uk.fetchingGroups should not contain flicks
      uk.detailEnrichersByGroup.keySet should not contain flicks
    }
  }

  // The phase split: cinema-site HTTP (`httpFetch`) and third-party metadata/rating
  // HTTP (`enrichmentFetch`) are separate chains sharing one wire leaf, differing
  // ONLY at the innermost counter's `phase` label. This is what lets a Grafana
  // panel read the cinema-scrape failure budget without the enrichment APIs' 404
  // slug-probing and 429s blurring it. Drives a real call through each full chain
  // over a fake leaf (no network) and asserts the two land on different series.
  class PhaseLeafProbe extends SpyWiring {
    override protected def realHttpLeaf: HttpFetch = new ScriptedByUrlHttpFetch(_ => "ok")
  }

  // Both side collections must be wired into the worker's repository, or their writes
  // silently go nowhere: `movies` keeps the embedded copy, the split never takes effect,
  // and the change stream keeps carrying whole documents. The seam is invisible from
  // outside the repository, so it is surfaced as `hasScreenings` / `hasSlots`.
  "The worker's movie repository" should "have both the screenings and the slots split wired" in {
    val wiring = new PhaseLeafProbe
    afterwards(wiring.stop()) {
      thePoint {
        wiring.movieRepository.hasScreenings shouldBe true
        wiring.movieRepository.hasSlots      shouldBe true
      }
    }
  }

  "The phase-split fetch chains" should "tally cinema-site calls under `scrape` and metadata calls under `enrich`, by service" in {
    val wiring = new PhaseLeafProbe
    afterwards(wiring.stop()) {
      (wiring.enrichmentFetch eq wiring.httpFetch) shouldBe false
      wiring.httpFetch.get("https://cinema.example/listing")
      wiring.enrichmentFetch.get("https://api.themoviedb.org/3/movie/1")

      val text = PrometheusExposition.render(wiring.workerMetrics.registry)
      val scrape = WorkerHttpMetrics.Phase.Scrape
      val enrich = WorkerHttpMetrics.Phase.Enrich
      thePoint {
        text should include (s"""kinowo_worker_http_total{country="pl",outcome="success",phase="$scrape",service="cinema"} 1""")
        text should include (s"""kinowo_worker_http_total{country="pl",outcome="success",phase="$enrich",service="tmdb"} 1""")
        // Not double-counted onto the other phase.
        text should not include (s"""kinowo_worker_http_total{country="pl",outcome="success",phase="$enrich",service="cinema"} 1""")
      }
    }
  }

  /** A Spanish probe wiring whose TMDB answers every search with no results, and the count of the requests it was asked. */
  private def spainWithEmptyTmdb(): (Probe, java.util.concurrent.atomic.AtomicInteger) = {
    val requests = new java.util.concurrent.atomic.AtomicInteger()
    val counting: HttpFetch = new AnyMethodByUrlHttpFetch(_ => { requests.incrementAndGet(); """{"results":[]}""" })
    (new Probe(Country.Spain, new SharedExecutionBudget(4), tools.Env.of("TMDB_API_KEY" -> "test-key")) {
      override lazy val enrichmentFetch: HttpFetch = counting
    }, requests)
  }

  // Record scrape fixtures #263: from 2026-12-14T22Z Letterboxd answered its id redirects (`/tmdb/<id>/`, `/imdb/<id>/`)
  // with a bot challenge, on every route, while its film pages stayed open. The ladder asked the redirect for every film
  // TMDB gives no IMDb id, so "no source knows one" became a failed lookup, retried for good.
  "the IMDb-id ladder" should "ask Letterboxd no id redirect, and settle a film no source knows as no match" in {
    val unknownFilm = "Nieznany film"
    val requests    = new tools.RequestJournal(new AnyMethodByUrlHttpFetch(url =>
      if (url.contains("letterboxd.com")) throw new tools.HttpStatusException(403, "GET", url, None)
      else if (url.contains("wikidata.org")) """{"query":{"search":[]}}"""
      else if (url.contains("cinemeta")) """{"metas":[]}"""
      else """{"d":[]}"""))
    val wiring = new SpyWiring {
      override lazy val enrichmentFetch: HttpFetch = requests
      override lazy val movieRepository: services.movies.MovieRepository & services.movies.MovieChangeFeed =
        new services.movies.InMemoryMovieRepository(Seq((unknownFilm, Some(2026), models.MovieRecord(tmdbId = Some(TmdbId(1702789))))),
          normalizer = titleNormalizer)
    }
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      thePoint {
        noException should be thrownBy wiring.imdbIdRecovery.resolve(unknownFilm, Some(2026), unknownFilm)

        requests.gets.filter(_.contains("cinemeta")) should not be empty // the ladder was walked to its last rung
        requests.gets.filter(_.contains("letterboxd.com")) shouldBe empty
      }
    }
  }

  /** A wiring whose four rating sources do no work of their own: each `refreshOneSync` is `droveSource(<source>)`, so a spec sees
   *  which the sweep drove, hermetic and reaching the gate -- the real sources would go to the network on the first call and a
   *  swallowed throw would skip everything after it. */
  abstract class RatingRefreshStubbedWiring extends SpyWiring {
    protected def droveSource(source: String): Option[String]

    protected def stubbedRottenTomatoes(refresh: () => Option[String]): services.enrichment.SiteRatings[Int] =
      new services.enrichment.SiteRatings(movieCache, new services.enrichment.RottenTomatoesRatings(ratingSiteFilms, rottenTomatoesClient, movieCache.normalizer),
        services.enrichment.RatingColumns.RottenTomatoes, stopwatch, clock) {
        override def refreshOneSync(t: String, y: Option[Int]): Option[String] = refresh()
      }
    override lazy val imdbRatings: services.enrichment.ImdbRatings =
      new services.enrichment.ImdbRatings(movieCache, imdbClient, new services.enrichment.ImdbRowUpdates(country.language)) {
        override def refreshOneSync(t: String, y: Option[Int]): Option[String] = droveSource("imdb")
      }
    override lazy val rottenTomatoesRatings: services.enrichment.SiteRatings[Int] = stubbedRottenTomatoes(() => droveSource("rt"))
    override lazy val metascoreRatings: services.enrichment.SiteRatings[Int] =
      new services.enrichment.SiteRatings(movieCache, new services.enrichment.MetascoreRatings(ratingSiteFilms, metacriticClient, movieCache.normalizer, clock),
        services.enrichment.RatingColumns.Metacritic, stopwatch, clock) {
        override def refreshOneSync(t: String, y: Option[Int]): Option[String] = droveSource("mc")
      }
    override lazy val filmwebRatings: services.enrichment.SiteRatings[Double] =
      new services.enrichment.SiteRatings(movieCache, new services.enrichment.FilmwebRatings(ratingSiteFilms, filmwebClient, movieCache.normalizer),
        services.enrichment.RatingColumns.Filmweb, stopwatch, clock) {
        override def refreshOneSync(t: String, y: Option[Int]): Option[String] = droveSource("filmweb")
      }
  }

  private val Diuna = ("Diuna", 2024, 438631, "tt15239678")

  /** A store of films TMDB and IMDb both know, each its title, year, TMDB id and IMDb id: every rating source has one to ask about. */
  private def ratedFilms(films: (String, Int, Int, String)*): services.movies.InMemoryMovieRepository =
    new services.movies.InMemoryMovieRepository(films.map { case (title, year, tmdbId, imdbId) =>
      (title, Some(year), models.MovieRecord(tmdbId = Some(TmdbId(tmdbId)), imdbId = Some(ImdbId(imdbId)))) }, normalizer = services.movies.SingleCountryNormalizer.titleNormalizer)

  /** A wiring that records which rating sources the sweep actually drove. Asserting
   *  on the SOURCE rather than on an HTTP call is deliberate: `enrichRatingsSync`
   *  wraps all four refreshes in one `try`, so a throw from any earlier source (a stub
   *  leaf's unparseable body will do it) skips the rest — and a test watching the wire
   *  would then pass for Filmweb whether the gate existed or not. */
  class RatingSourceRecordingWiring extends RatingRefreshStubbedWiring {
    val refreshed = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    protected def droveSource(name: String): Option[String] = { refreshed.add(name); None }

    // `TestWiring` pins Mongo disabled, so the production repository swallows the
    // seed and the sweep would walk an empty cache — passing whatever the gate did.
    override lazy val movieRepository: services.movies.MovieRepository & services.movies.MovieChangeFeed = ratedFilms(Diuna)

    def sources: Seq[String] = refreshed.toArray(Array.empty[String]).toSeq
  }

  /**
   * The harness's rating sweep stands in for production's `RatingWork`s, so it has
   * to be gated where they are. Unconditional, it drove Filmweb for every country:
   * prod's German and British corpora hold 0 `filmwebRating` and 0 `filmwebUrl`, while
   * the convergence legs reported 972 and 1293 — a field invented by the harness, on
   * ~2,250 live calls prod never makes, on the two longest legs in the suite.
   */
  /** The eligibility production uses, not a tmdbId gate. `RatingSources` makes IMDb
   *  eligible on an `imdbId` alone and Filmweb on `tmdbId OR filmwebUrl` — the latter
   *  precisely so a tmdbId-less row can RESOLVE its tmdbId via Filmweb→Wikidata. The
   *  harness gated all four on `tmdbId`, so the row that route exists for was the one
   *  row it never walked; 21 of the 25 films production identifies and the replay does
   *  not carry a Filmweb slot. */
  it should "refresh a tmdbId-less row that IMDb and Filmweb are still eligible for" in {
    val wiring = new RatingSourceRecordingWiring {
      override lazy val movieRepository: services.movies.MovieRepository & services.movies.MovieChangeFeed =
        new services.movies.InMemoryMovieRepository(Seq(("Brzezina", Some(1970), models.MovieRecord(
          imdbId = Some(ImdbId("tt0068321")), filmwebUrl = Some("https://www.filmweb.pl/film/Brzezina-1970-8085")))), normalizer = titleNormalizer)
    }
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      wiring.enrichRatingsSync()

      thePoint {
        withClue(s"sources driven: ${wiring.sources.mkString(", ")}: ") {
          wiring.sources should contain allOf ("imdb", "filmweb")   // eligible without a tmdbId
          wiring.sources should not contain "rt"                     // RT/MC really are tmdbId-gated
          wiring.sources should not contain "mc"
        }
      }
    }
  }

  /** A wiring whose rating sources report how many of them are in flight at once.
   *
   *  Each `refreshOneSync` holds its slot briefly, so a serial drain peaks at one
   *  claimant and a pooled one peaks at the budget's cap. The sleep is what makes the
   *  difference observable at all — without it a handler returns before the next
   *  claimant has started and even four threads peak at one. */
  class ConcurrencyRecordingWiring(budget: tools.ExecutionBudget) extends RatingRefreshStubbedWiring {
    override lazy val backgroundBudget: tools.ExecutionBudget = budget

    private val inFlight = new java.util.concurrent.atomic.AtomicInteger(0)
    private val peak     = new java.util.concurrent.atomic.AtomicInteger(0)
    def peakInFlight: Int = peak.get()

    protected def droveSource(name: String): Option[String] = {
      val now = inFlight.incrementAndGet()
      peak.updateAndGet(seen => math.max(seen, now))
      try { Thread.sleep(120); None } finally { inFlight.decrementAndGet(); () }
    }

    // Four films rather than one: a single film's four sources would let a serial
    // drain look concurrent if the queue ever handed the same task out twice.
    override lazy val movieRepository: services.movies.MovieRepository & services.movies.MovieChangeFeed =
      ratedFilms(Diuna, ("Zimna wojna", 2018, 468622, "tt6543652"), ("Ida", 2013, 228150, "tt2718492"), ("Boże Ciało", 2019, 550310, "tt9078374"))

  }

  /**
   * Production drains the rating queue with a POOL — `TaskWorker` runs
   * `TaskWorker.DefaultPoolSize` threads, each claiming and handling independently.
   * The harness's synchronous stand-in claimed one task at a time, and that is a rule
   * it restated rather than inherited: it made the harness strictly slower than the
   * thing it stands in for, and it dominated the convergence legs. Poland's
   * `enrichRatings` phase was 1,615s of a 2,201s boot — 85% of its enrichment calls
   * are free fixture replays, so nearly all of that was a serial tail of network
   * round-trips that production would have overlapped four ways.
   */
  "the harness rating drain" should "claim through as many workers as the background budget allows" in {
    val wiring = new ConcurrencyRecordingWiring(new SharedExecutionBudget(4))
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      wiring.enrichRatingsSync()

      thePoint {
        withClue(s"peak in-flight rating handlers: ${wiring.peakInFlight}: ") {
          wiring.peakInFlight should be > 1
        }
      }
    }
  }

  /** …and follows that same budget DOWN. The convergence suite's order-independence
   *  passes wire `SameThreadExecutionBudget` precisely so the only nondeterminism left
   *  is their seeded shuffle; a drain that pooled regardless would put a thread race
   *  back under the assertion written to catch order dependence, and it would flake
   *  rather than fail. The budget is the one lever, so no spec has to restate it. */
  it should "stay strictly serial under a same-thread budget" in {
    val wiring = new ConcurrencyRecordingWiring(new tools.SameThreadExecutionBudget)
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      wiring.enrichRatingsSync()

      thePoint {
        withClue(s"peak in-flight rating handlers: ${wiring.peakInFlight}: ") {
          wiring.peakInFlight shouldBe 1
        }
      }
    }
  }

  "the harness rating sweep" should "not drive Filmweb for a country that has no Filmweb" in {
    val wiring = new RatingSourceRecordingWiring { override protected def filmwebEnabled: Boolean = false }
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      wiring.enrichRatingsSync()

      thePoint {
        withClue(s"sources driven: ${wiring.sources.mkString(", ")}: ") {
          wiring.sources should contain allOf ("imdb", "rt", "mc")   // the sweep DID run
          wiring.sources should not contain "filmweb"                 // …and skipped only this
        }
      }
    }
  }

  /** Each source gets its own `try`, so one that throws cannot skip the ones after
   *  it. Shared, a single `try` made coverage depend on a source's POSITION: a local
   *  run whose Rotten Tomatoes probes 404'd finished with Metacritic 12 and Filmweb 11
   *  against CI's 307 and 478, because RT is listed above them. */
  it should "keep refreshing the other sources when one of them throws" in {
    val wiring = new RatingSourceRecordingWiring {
      override lazy val rottenTomatoesRatings: services.enrichment.SiteRatings[Int] =
        stubbedRottenTomatoes(() => throw new RuntimeException("RT slug probe 404'd"))
    }
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      wiring.enrichRatingsSync()

      thePoint {
        withClue(s"sources driven: ${wiring.sources.mkString(", ")}: ") {
          wiring.sources should contain allOf ("imdb", "mc", "filmweb")
        }
      }
    }
  }

  // …and still does for a country that HAS it, so the gate can't be "off everywhere".
  it should "still drive Filmweb for a country that has it" in {
    val wiring = new RatingSourceRecordingWiring
    afterwards(wiring.stop()) {
      wiring.movieCache.rehydrate()

      wiring.enrichRatingsSync()

      thePoint {
        wiring.sources should contain ("filmweb")
      }
    }
  }

  // Confidence-gated ratings are a staged migration (identity phase 3), country by country: a
  // country not in `ReadModelWiring.RatingGateCountries` serves ungated cards unless its worker
  // sets KINOWO_IDENTITY_RATING_GATE.
  "the rating gate" should "be off for a country that has not chosen it, unless KINOWO_IDENTITY_RATING_GATE switches it on" in {
    val budget = new SharedExecutionBudget(4)
    thePoint {
      new Probe(Country.Poland, budget).ratingGate shouldBe theSameInstanceAs(models.RatingGate.off)
      new Probe(Country.Poland, budget, tools.Env.of("KINOWO_IDENTITY_RATING_GATE" -> "true")).ratingGate should not be
        theSameInstanceAs(models.RatingGate.off)
    }
  }

  it should "be on for the countries that chose it, with no KINOWO_IDENTITY_RATING_GATE set" in {
    val budget = new SharedExecutionBudget(4)
    thePoint {
      Seq(Country.Germany, Country.Spain).foreach { c =>
        withClue(s"${c.code}: ") {
          new Probe(c, budget).ratingGate should not be theSameInstanceAs(models.RatingGate.off)
        }
      }
      Seq(Country.UnitedKingdom, Country.UnitedStates).foreach { c =>
        withClue(s"${c.code}: ") {
          new Probe(c, budget).ratingGate shouldBe theSameInstanceAs(models.RatingGate.off)
        }
      }
    }
  }

  // The model reads TMDB from its normalized store first (`StoredFirstLookups`): a question the
  // store has no answer to is asked live once, filed into the store as it arrives, and read from there
  // after — never asked again per take-up.
  "the identity model's lookups" should "ask TMDB live only for what the model's store lacks, and file the answer there" in {
    val (wiring, requests) = spainWithEmptyTmdb()
    afterwards(wiring.stop()) {
      val question = services.identity.vocabulary.CandidateQuery.Title("dune")
      wiring.cutoverLookups().candidates(question) shouldBe services.identity.vocabulary.Answer.Known(Nil)
      val asked = requests.get
      thePoint {
        asked should be > 0
        wiring.cutoverLookups().candidates(question) shouldBe services.identity.vocabulary.Answer.Known(Nil)
        requests.get shouldBe asked
      }
    }
  }

  // The agreement's fill resolves a cluster alone, asking TMDB what the model's whole-corpus resolve never did: read from
  // the store alone, those were gaps nothing asked, and the fill never took (PL "Lalka (Dolly)" ×5, right → unmatched).
  "the agreement stage's fill" should "read TMDB as the model does: what the store lacks asked live" in {
    import services.identity.vocabulary.VoterFamily
    val (wiring, requests) = spainWithEmptyTmdb()
    afterwards(wiring.stop()) {
      val venues   = Seq(models.KinoMuza, models.Multikino, models.KinoPalacowe)
      val listings = venues.map(venue => services.identity.measures.Listing(venue, models.ListingKey.Published(venue.displayName, "Dolly", None, Nil),
        "Dolly", "Dolly", "Dolly", None, Nil, None, None, None))
      val model = services.identity.ModelResolution.of(services.identity.measures.ResolverDecision(listings.map(_.key), None, 0.2,
        services.identity.measures.ResolverDecision.Basis.BelowThreshold, Nil)())
      val byKey = listings.map(l => l.key -> l).toMap
      def apply() = wiring.agreementStage.apply(model, byKey.get, wiring.familyAnswerStore.version)
      apply()
      // every family answers that it knows no such film, so the families agree on nothing and the fill reads the cluster
      var rounds = 0
      def asked = services.identity.vocabulary.Question.families(wiring.agreementStage.wanted)
      while (asked.nonEmpty && rounds < 5) {
        rounds += 1
        asked.foreach { case (family: VoterFamily, question) => question.split("\\|", 2) match {
          case Array("title", text)    => wiring.familyAnswerStore.fileTitled(family, text, Nil)
          case Array("director", name) => wiring.familyAnswerStore.fileDirected(family, name, Nil)
          case Array("record", id)     => wiring.familyAnswerStore.fileRecord(family, id, None)
          case Array("showing", venue) => wiring.familyAnswerStore.fileShowing(family, venue, Nil)
          case _                       => fail(s"unknown question $question")
        } }
        apply()
      }
      thePoint {
        asked shouldBe empty
        requests.get should be > 0
      }
    }
  }

  // The model asks live only what its store lacks: an answer it holds — a search that found nothing
  // before TMDB had the film, a record TMDB has since changed — is renewed only by the fill's refreshes
  // and change sweep, on a schedule of their own.
  "the identity model's live lookup fill" should "be wired on a claimed schedule of its own that starts a round, at its configured rate" in {
    val rounds = new java.util.concurrent.atomic.AtomicInteger()
    val wiring = new Probe(Country.Spain, new SharedExecutionBudget(4)) {
      override protected lazy val lookupFillExecutor: java.util.concurrent.ExecutorService = new java.util.concurrent.AbstractExecutorService {
        def execute(command: Runnable): Unit = { rounds.incrementAndGet(); () }
        def shutdown(): Unit = (); def shutdownNow(): java.util.List[Runnable] = java.util.List.of()
        def isShutdown: Boolean = false; def isTerminated: Boolean = false
        def awaitTermination(timeout: Long, unit: java.util.concurrent.TimeUnit): Boolean = true
      }
    }
    wiring.lookupFill.effectiveRate shouldBe WorkerWiring.DefaultLookupFillRate
    wiring.identityLookupRefreshSchedule.tickIfClaimed() shouldBe Some(tools.TickRun.Completed)
    rounds.get shouldBe 1
    wiring.stop()
    thePoint {
      new Probe(Country.Spain, new SharedExecutionBudget(4), tools.Env.of("KINOWO_IDENTITY_SHADOW_LOOKUP_RATE" -> "12"))
        .lookupFill.effectiveRate shouldBe settings.IdentityLookupFillRate(12)
    }
  }

  // The model's thread and its prefetch pool outlived `stop()`: a drain still writing families to a
  // Mongo connection the same stop had closed, and every stopped test wiring's threads left behind.
  "stopping a wiring" should "shut down the identity model's thread and its prefetch pool" in {
    final class Threads extends Probe(Country.Spain, new SharedExecutionBudget(4)) {
      def modelThreads: Seq[java.util.concurrent.ExecutorService] = Seq(identityModelScheduler, identityPrefetchPool)
    }
    val wiring = new Threads
    wiring.identityModel
    wiring.stop()
    thePoint {
      wiring.modelThreads.map(_.isShutdown) shouldBe Seq(true, true)
    }
  }

  // Each rebuild built its own trace store, whose writer thread no one ever stopped: one idle thread per
  // rebuild for the life of the process, and the replaced model's queued writes racing the new one's.
  it should "write every rebuilt identity model's traces through one store, and close it" in {
    val client = org.mongodb.scala.MongoClient("mongodb://127.0.0.1:1") // never connected: a store only binds to it
    try {
      final class Traces extends Probe(Country.Spain, new SharedExecutionBudget(4)) {
        // The traces' database alone: a whole wiring over an unreachable one would hydrate its stores for minutes.
        override protected def identityTracesDatabase = Some(client.getDatabase("wiring-traces-spec"))
        def traces: services.identity.IdentityTraceStore = identityTraces
      }
      val wiring = new Traces
      wiring.traces should be theSameInstanceAs wiring.traces
    } finally client.close()

    var closed = false
    final class Stopped extends Probe(Country.Spain, new SharedExecutionBudget(4)) {
      override protected def newIdentityTraces: services.identity.IdentityTraceStore = new services.identity.IdentityTraceStore {
        def replace(removed: Set[services.identity.StoredFamilyId], added: Seq[services.identity.FamilyTraces]): Unit = ()
        override def close(): Unit = closed = true
      }
      def traces: services.identity.IdentityTraceStore = identityTraces
    }
    val stopped = new Stopped
    stopped.traces   // a model's first rebuild builds it
    stopped.stop()
    thePoint {
      closed shouldBe true
    }
  }

  "the rating gate, switched on," should "withhold a title-only match no venue's facts back — scored from the row alone" in {
    import models._
    val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer
    val relay = "Samson i dalila | metropolitan opera: live in hd 2026/27"
    val stored = models.StoredMovieRecord.synthesised(relay, None, MovieRecord(
      imdbRating = Some(6.8), imdbId = Some(ImdbId("tt0041838")), tmdbId = Some(TmdbId(29993)), data = Map[Source, SourceData](
        Kino1410 -> SourceData(title = Some(relay), rawTitle = Some(relay)),
        Tmdb     -> SourceData(title = Some("Samson i Dalia"), originalTitle = Some("Samson and Delilah"), releaseYear = Some(1949),
                      runtimeMinutes = Some(131), director = Seq("Cecil B. DeMille"), countries = Seq("USA")))), normalizer)
    val movie = services.readmodel.ReadModelProjection.resolve(stored, normalizer)
    val gate = new Probe(Country.Poland, new SharedExecutionBudget(4), tools.Env.of("KINOWO_IDENTITY_RATING_GATE" -> "true")).ratingGate
    thePoint {
      gate(stored, movie) shouldBe models.RatingGate.withheld(movie)
    }
  }

  // A pod that boots inside an hour a previous pod already claimed (`SettleReaper`'s window) still projects as soon as its
  // model is taken up: every projection on scrapes waits for that first one, and behind the claim a restarted worker
  // projected nothing until the next hour (2026-10-04, US/UK/DE).
  "A worker's boot projection" should "run once the model is taken up, whatever the reconcile's window claim says" in {
    class Booting extends TestWiring {
      val manual    = new tools.ManualScheduler(new tools.MutableClock(TestWiring.FixedInstant))
      var projected = 0
      override lazy val scheduledRunStore: services.schedule.ScheduledRunStore = services.schedule.NeverClaimScheduledRunStore
      override protected lazy val identityProjectionTriggerScheduler: java.util.concurrent.ScheduledExecutorService = manual
      override def bootProjectionTick(): Unit = projected += 1
    }
    val w = new Booting
    w.settleReaper
    w.manual.advance(java.time.Duration.ofHours(3))
    w.projected shouldBe 0                                        // no timer: the model's take-up is the signal
    w.identityModelTakenUp()
    w.manual.advance(java.time.Duration.ZERO)
    w.projected shouldBe 1
    w.manual.advance(java.time.Duration.ofHours(3))
    thePoint {
      w.projected shouldBe 1                                        // once: the hours are the claimed reconcile's
    }
  }

  // A host that is back has the identity questions that failed against it asked again at once (the owner, 2026-10-24):
  // the enrichment chain's breakers tell the identity side, which releases the host's failures in the question memory.
  "the enrichment chain's host breakers" should "release the identity questions that failed against a host once it answers again" in {
    import services.identity.vocabulary.Question
    import services.identity.vocabulary.VoterFamily
    val host    = "films.example.org"
    val down = new AtomicBoolean(true)
    val leaf: HttpFetch = new AnyMethodByUrlHttpFetch(_ =>
      if (down.get) throw new java.net.http.HttpTimeoutException("request timed out") else "{}")
    val wiring = new Probe(Country.Spain, new SharedExecutionBudget(4)) {
      override protected def realHttpLeaf: HttpFetch = leaf
      override protected lazy val identityHostRecoveryExecutor: java.util.concurrent.ExecutorService = tools.DaemonExecutors.directExecutor()
      // The timeouts pause the host (the 429 gate); the enrich chain would turn the next call back until the pause ends.
      // This spec is the breakers' and asks again at once: its callers park, and parking costs no time.
      override protected def hostWaitFor(phase: String): tools.HostWait = tools.HostWait.parked(_ => ())
    }
    afterwards(wiring.stop()) {
      val question = Question.Family(VoterFamily.Imdb, "title|Lalka")
      // one read, asked again on the spot (RetryingHttpFetch): its tries are the host's failures in a row (a timeout is
      // the host's; a server error would count once for the page)
      tools.RetryingHttpFetch.Attempts should be >= services.tmdb.QuestionMemory.MinOutageReads
      a[java.net.http.HttpTimeoutException] should be thrownBy wiring.enrichmentFetch.get(s"https://$host/lalka")
      wiring.identityQuestionMemory.failed(Seq(question), wiring.clock.instant(), Some(host))
      wiring.identityQuestionMemory.due(Set[Question](question), wiring.clock.instant()) shouldBe empty
      down.set(false)
      thePoint {
        wiring.enrichmentFetch.get(s"https://$host/lalka") shouldBe "{}"
        wiring.identityQuestionMemory.due(Set[Question](question), wiring.clock.instant()) shouldBe Set(question)
      }
    }
  }
}
