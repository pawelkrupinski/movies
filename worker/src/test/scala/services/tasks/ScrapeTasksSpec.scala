package services.tasks

import models.FreshnessKind
import models.TaskType

import models.{Cinema, CinemaMovie, Helios, KinoApollo, KinoMuza, Movie, Multikino, Rialto, ScrapeAttempt, Showtime}
import services.cinemas.StubCinemaScraper
import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import services.schedule.{InMemoryScheduledRunStore, NeverClaimScheduledRunStore}
import services.freshness.{Freshness, InMemoryFreshnessStore}
import services.cinemas.common.{CinemaScraper, CinemaScrapeRunner, ListingLedger}
import services.scrapes.InMemoryScrapeArchiveRepository

import java.time.{Clock, Instant, LocalDateTime, ZoneOffset}
import scala.concurrent.duration._
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.Eventually.eventually
import tools.ThePoint.thePoint
import tools.SpecCleanup.afterwards

class ScrapeTasksSpec extends AnyFlatSpec with Matchers {

  /** A reaper tick over one venue, ticking every minute: what the slice plan is read from. */
  private def slicingTick: ScrapeTick = {
    val due       = new DueScrapes(Seq(new StubCinemaScraper(Multikino, movieAt(Multikino))), new InMemoryFreshnessStore, new DueWindow(Freshness.DefaultScrapeTtl))
    val admission = new ScrapeAdmission(1, Freshness.DefaultScrapeTtl, 1.minute, costs = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1)))
    new ScrapeTick(due, admission, new ScrapeEnqueuer(new InMemoryTaskQueue, admission), 1.minute,
      scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
  }

  // Every cache here runs at one fixed instant; the listings' showtimes sit a day after it.
  private val specClock = Clock.fixed(Instant.parse("2026-06-01T10:00:00Z"), ZoneOffset.UTC)

  private def movieAt(c: Cinema, title: String = "Dune") = Seq(
    CinemaMovie(Movie(title), c, None, None, None, Seq.empty, Seq.empty,
      Seq(Showtime(LocalDateTime.now(specClock).plusDays(1), Some("https://book"))))
  )

  // The production sink: the identity intake, which places nothing itself — so the venue's horizon
  // must come from the listing the runner fetched, not from what the sink wrote.
  /** The identity listing intake over fresh in-memory archives, reading the time from `clock`. */
  private def intakeOn(clock: java.time.Clock) = {
    val acc  = new InMemoryScrapeArchiveRepository
    val arch = new InMemoryScrapeArchiveRepository
    new services.identity.IdentityListingIntake(acc, arch, new services.identity.ScrapeLanding(acc, arch, new services.scrapes.InMemoryScrapeGuardLedger,
      titleNormalizer, 3, services.movies.ListingIntakeMetrics.noop), titleNormalizer, clock)
  }

  /** Five venues' stub scrapers, each listing one film. */
  /** The scrape reaper over `scrapers` and a fresh freshness store, admitting at most 20 outstanding tasks, each venue priced by `costs`. */
  private def reaperOver(scrapers: Seq[StubCinemaScraper], queue: InMemoryTaskQueue, costs: ScrapeCostEstimates) =
    ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(20),
      costs = costs, clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

  private def fiveVenueScrapers = Seq(Multikino, KinoApollo, KinoMuza, Rialto, Helios).map(c => new StubCinemaScraper(c, movieAt(c)))

  private def freshRunner() = new CinemaScrapeRunner(intakeOn(specClock), specClock,
    services.scrapes.ScrapeArchiveRepository.empty, services.cinemas.common.ListingCompletenessRecorder.none)

  private def task(c: Cinema) =
    Task("id", TaskType.ScrapeCinema, ScrapeFreshnessPolicy.scrapeKey(c),
      Map(ScrapeCinemaWork.CinemaKey -> c.displayName), attempts = 1)

  // ── ScrapeCinemaWork ───────────────────────────────────────────────────

  /** A handler over `scraper` on Multikino's key, scraping through the fresh runner, the freshness store it stamps and that store's key. */
  private final case class PlainScrape(fresh: InMemoryFreshnessStore, key: String, handler: ScrapeCinemaWork)
  private def plainScrapeOf(scraper: CinemaScraper): PlainScrape = {
    val fresh = new InMemoryFreshnessStore
    PlainScrape(fresh, ScrapeFreshnessPolicy.scrapeKey(Multikino),
      ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper), freshRunner(), fresh, clock = specClock))
  }

  /** Multikino's own due schedule over a 14h country default, on a clock fixed at 2026-09-08 10:00Z: what a handler stamps and a due window reads. */
  private final class VenueCadenceRun {
    val zone         = models.City.forCinema(Multikino).get.zoneId
    val fixedClock   = Clock.fixed(Instant.parse("2026-09-08T10:00:00Z"), ZoneOffset.UTC)
    val nowLocal     = LocalDateTime.now(fixedClock.withZone(zone))
    val freshness    = new InMemoryFreshnessStore
    val venueCadence = new VenueCadenceStore(countryDefault = settings.ScrapeFreshness(14.hours))
    val dueWindow    = new DueWindow(venueCadence.periodFor, 14.hours)
    val venueKey     = ScrapeFreshnessPolicy.scrapeKey(Multikino)
    private val policy = new ScrapeFreshnessPolicy(freshness, clock = fixedClock, venueCadence = Some(venueCadence))
    def handlerOver(scraper: CinemaScraper, runner: CinemaScrapeRunner): ScrapeCinemaWork =
      ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper), runner, freshness, dueWindow, fixedClock, scrapeFreshness = Some(policy))
  }

  "ScrapeCinemaWork" should "skip (no scrape) when the cinema is already fresh" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val fresh   = new InMemoryFreshnessStore
    fresh.markFresh(ScrapeFreshnessPolicy.scrapeKey(Multikino), FreshnessKind.CinemaScrape, specClock.instant())
    val h = ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper), freshRunner(), fresh, clock = specClock)
    h.handle(task(Multikino)) shouldBe HandlerOutcome.Skipped
    scraper.calls shouldBe 0
  }

  it should "read the clock once for a plain scrape: its due check, its stamp and its failure line judge one instant" in {
    val clock   = new tools.MutableClock(specClock.instant()).movingEachReadBy(java.time.Duration.ofDays(1))
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val h = ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper), freshRunner(), new InMemoryFreshnessStore, clock = clock)
    h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    clock.readCount shouldBe 1
  }

  it should "scrape and mark fresh when stale" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val PlainScrape(fresh, key, h) = plainScrapeOf(scraper)
    h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 1
    fresh.isFresh(key, FreshnessKind.CinemaScrape, specClock.instant()) shouldBe true
  }

  // A plain scrape is one queue task: that is its cost to the cost-spaced schedule.
  // A failed one records nothing, so a broken venue's retries don't skew its cost.
  it should "record a plain scrape's cost as one task, and nothing for a failed scrape" in {
    val costs  = new InMemoryScrapeCostStore
    val ok     = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val broken = new StubCinemaScraper(KinoApollo, throw new java.io.IOException("down"))
    val h = ScrapeCinemaWorks(
      Map(ScrapeCinemaWork.scraperKey(Multikino) -> ok, ScrapeCinemaWork.scraperKey(KinoApollo) -> broken),
      freshRunner(), new InMemoryFreshnessStore, clock = specClock, costs = costs)
    h.handle(task(Multikino))  shouldBe HandlerOutcome.Done
    h.handle(task(KinoApollo)) shouldBe HandlerOutcome.Done
    costs.recent() shouldBe Map(ScrapeFreshnessPolicy.scrapeKey(Multikino) -> Seq(ScrapeCost(1)))
  }

  // ── Thin-venue cadence: durant/moab's mechanism, end to end ─────────────────
  // `ScrapeCinemaWork` must compute the just-landed listing's remaining
  // runway and feed it through the SAME `ScrapeFreshnessPolicy` /
  // `VenueCadenceStore` the reaper's `DueWindow` reads — proven here through the
  // real seam (a shared `DueWindow`), not by calling `VenueScrapeCadence`
  // directly, since a wiring mistake (forgetting to bind `touched`, passing the
  // wrong cinema) would pass a unit test of the pure function alone.
  it should "shorten a thin venue's own due schedule after landing a listing that runs out early" in {
    val cadence = new VenueCadenceRun
    import cadence.{fixedClock, nowLocal}
    // 2h of runway against a 14h country default (the US cadence durant/moab sit
    // on) — well under, so periodFor halves it: 1h, still above the 30min floor.
    val thin = Seq(CinemaMovie(Movie("Coyote vs. Acme"), Multikino, posterUrl = None, filmUrl = None,
      synopsis = None, cast = Nil, director = Nil, showtimes = Seq(Showtime(nowLocal.plusHours(2), None))))
    val scraper      = new StubCinemaScraper(Multikino, thin)
    import cadence.{dueWindow, freshness, venueKey}
    val handler = cadence.handlerOver(scraper, freshRunner())

    handler.handle(task(Multikino)) shouldBe HandlerOutcome.Done

    // Just scraped: not due again this instant either way — this isolates the
    // ASSERTION below to the period the store now holds, not a same-tick fluke.
    dueWindow.isDue(venueKey, freshness.lastFetchedAt(venueKey), fixedClock.instant()) shouldBe false
    // 90 minutes on: past the shortened ~1h period, so it must already be due —
    // the flat 14h country default would have left it stale for another 12.5h.
    val ninetyMinutesOn = fixedClock.instant().plusSeconds(90 * 60)
    thePoint {
      withClue(s"expected the halved ~1h period to have elapsed by +90min: ") {
        dueWindow.isDue(venueKey, freshness.lastFetchedAt(venueKey), ninetyMinutesOn) shouldBe true
      }
    }
  }

  // The sink, the identity intake, places nothing itself: a venue's runway has to be read
  // off the listing the runner fetched. Read off what the sink placed, every venue's runway was zero,
  // so every venue came due again at the 30-minute floor — the whole roster at up to 28x its cadence.
  it should "keep a well-stocked venue on the country's cadence when the scrape goes to the identity intake" in {
    val cadence = new VenueCadenceRun
    import cadence.{fixedClock, nowLocal}
    val stocked = Seq(CinemaMovie(Movie("Coyote vs. Acme"), Multikino, posterUrl = None, filmUrl = None,
      synopsis = None, cast = Nil, director = Nil, showtimes = Seq(Showtime(nowLocal.plusDays(2), None))))
    val intake = intakeOn(fixedClock)
    val runner = new CinemaScrapeRunner(intake, specClock, services.scrapes.ScrapeArchiveRepository.empty, services.cinemas.common.ListingCompletenessRecorder.none)
    import cadence.{dueWindow, freshness, venueKey}
    val handler = cadence.handlerOver(new StubCinemaScraper(Multikino, stocked), runner)

    handler.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    withClue("two days of runway keeps the 14h country cadence, not the 30-minute floor: ") {
      dueWindow.isDue(venueKey, freshness.lastFetchedAt(venueKey), fixedClock.instant().plusSeconds(90 * 60)) shouldBe false
    }
  }

  // ── A venue whose page is gone ────────────────────────────────────────────
  // Both aggregators keep advertising venues whose pages 404 forever — 2 in the
  // US roster, 21 in the German one — and because the roster is harvested FROM
  // those sitemaps, re-harvesting brings them straight back. Every scrape of one
  // is a request that cannot succeed, so after a day of 404s it is probed once a
  // day instead of once a window.
  private val FlicksPage  = "https://www.flicks.us/cinema/acme/"
  private val AcmeOwnSite = "https://acmescreeningroom.org/events"

  // The 404s were answered by `source` — Flicks' page unless a spec says otherwise; `None` is a row
  // written before the archive recorded sources.
  private def goneArchive(cinema: Cinema, since: Instant, lastAttempt: Instant,
                          source: Option[String] = Some(CinemaScraper.urlKey(FlicksPage))) = {
    val archive = new InMemoryScrapeArchiveRepository
    Seq(since, lastAttempt).foreach { at =>
      archive.record(ScrapeAttempt(cinema, None, at, listingComplete = true, films = Seq.empty,
        error = Some(s"HttpStatusException: HTTP 404 for GET $FlicksPage"), sourceKey = source))
    }
    archive
  }

  private def flicksScraper() = new StubCinemaScraper(Multikino, movieAt(Multikino), sourceUrl = Some(FlicksPage))

  private val GoneNow = Instant.parse("2026-08-31T12:00:00Z")

  private def goneHandler(scraper: CinemaScraper, archive: InMemoryScrapeArchiveRepository,
                          fresh: InMemoryFreshnessStore = new InMemoryFreshnessStore) =
    ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(scraper.cinema) -> scraper),
      freshRunner(), fresh, new DueWindow(60.minutes), Clock.fixed(GoneNow, ZoneOffset.UTC),
      scrapeArchive = archive)

  it should "skip a venue whose page has 404'd for over a day, and stamp it so the reaper stops re-enqueuing" in {
    val scraper = flicksScraper()
    val fresh   = new InMemoryFreshnessStore
    val key     = ScrapeFreshnessPolicy.scrapeKey(Multikino)
    val archive = goneArchive(Multikino, since = GoneNow.minusSeconds(5 * 86400), lastAttempt = GoneNow.minusSeconds(3600))

    goneHandler(scraper, archive, fresh).handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 0
    // Unstamped is what makes the reaper re-enqueue it every single tick, ahead of
    // healthy cinemas — the starvation this same spec guards against below.
    // Read at the handler's OWN `now`: the stamp is written at the fixed clock,
    // so asking `isFresh` at the wall clock made this pass only until the real
    // day caught up with the literal above and the TTL expired underneath it.
    fresh.isFresh(key, FreshnessKind.CinemaScrape, GoneNow) shouldBe true
  }

  // The only way out of quarantine is a scrape that works, so one has to happen.
  it should "probe a gone venue again once a day has passed since the last attempt" in {
    val scraper = flicksScraper()
    val archive = goneArchive(Multikino, since = GoneNow.minusSeconds(5 * 86400), lastAttempt = GoneNow.minusSeconds(30 * 3600))

    goneHandler(scraper, archive).handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 1
  }

  // ACME Screening Room, 2026-10-12: Flicks' page 404'd for days, so the venue was parked; it was then
  // re-wired to its own Squarespace feed, and the new worker still skipped it on Flicks' verdict. A
  // 404 condemns the page that answered it, not the venue — a venue now read from somewhere else is
  // scraped at once.
  it should "scrape a venue parked on one source's 404 once it is wired to another source" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino), sourceUrl = Some(AcmeOwnSite))
    val archive = goneArchive(Multikino, since = GoneNow.minusSeconds(5 * 86400), lastAttempt = GoneNow.minusSeconds(3600))

    goneHandler(scraper, archive).handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 1
  }

  // The prod row behind that incident predates the archive recording a source: an unknown source
  // parks nothing, or every venue re-sourced before this shipped would stay parked on its old page.
  it should "scrape a venue parked on a 404 recorded before sources were" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino), sourceUrl = Some(AcmeOwnSite))
    val archive = goneArchive(Multikino, since = GoneNow.minusSeconds(5 * 86400), lastAttempt = GoneNow.minusSeconds(3600),
      source = None)

    goneHandler(scraper, archive).handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 1
  }

  // Filmstarts venues are CHUNKED, and the chunked branch ran before the gone check: 28 German
  // open-air pages 404'd since 2026-08-31 and were still planned ~7 times a day on 10-19 (Open Air
  // Kelkheim, A2767: every ~10h, three retries each) — ~450 WARNs a week for pages that cannot answer.
  it should "skip a CHUNKED venue whose page has 404'd for over a day, without planning it" in {
    var plans   = 0
    val scraper = new FakeChunkedScraper(Map("k" -> movieAt(Multikino))) {
      override def sourceUrl: Option[String] = Some(FlicksPage)
      override def planChunks()(using ListingLedger): Seq[String] = { plans += 1; super.planChunks() }
    }
    val clock   = Clock.fixed(GoneNow, ZoneOffset.UTC)
    val fresh   = new InMemoryFreshnessStore
    val planner = ChunkScrapePlanners(Map(Multikino.displayName -> scraper), new InMemoryChunkScrapeStore,
      new InMemoryTaskQueue, _ => (), new ScrapeFreshnessPolicy(fresh, clock = clock), clock = clock)
    val archive = goneArchive(Multikino, since = GoneNow.minusSeconds(5 * 86400), lastAttempt = GoneNow.minusSeconds(3600))
    val handler = ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper), freshRunner(), fresh,
      new DueWindow(60.minutes), clock, chunkPlanner = Some(planner), scrapeArchive = archive)

    handler.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    plans shouldBe 0
    fresh.isFresh(ScrapeFreshnessPolicy.scrapeKey(Multikino), FreshnessKind.CinemaScrape, GoneNow) shouldBe true
  }

  // Filmstarts takes an open-air venue's page down off-season: in October all 28 of those German
  // 404s were seasonal venues, which the closure sweep rightly leaves alone ("out of season"). A gone
  // page there is the season, not a fault — so its daily probe says so at INFO, not as a WARN. The
  // same 404 in season, or at a year-round venue, still warns.
  it should "have the chunked planner log an off-season venue's gone page as the season, and warn for it in season" in {
    val openAir = new models.GermanCinema("Open Air Spec", "Open Air Spec", models.Opening.Seasonal(models.SeasonWindow.Germany))
    def planWarnings(cinema: Cinema, at: String): Seq[String] = {
      val clock   = Clock.fixed(Instant.parse(at), ZoneOffset.UTC)
      val scraper = new FakeChunkedScraper(Map.empty, cinema = cinema) {
        override def planChunks()(using ListingLedger): Seq[String] =
          throw new tools.HttpStatusException(404, "GET", "https://www.filmstarts.de/kinoprogramm/kino/A2767/", None)
      }
      val planner = ChunkScrapePlanners(Map(cinema.displayName -> scraper), new InMemoryChunkScrapeStore,
        new InMemoryTaskQueue, _ => throw new RuntimeException("no fallback"),
        new ScrapeFreshnessPolicy(new InMemoryFreshnessStore, clock = clock), clock = clock)
      tools.LogCapture.thisThread(classOf[GonePageScrapePolicy].getName) { planner.plan(cinema.displayName) shouldBe 0 }
        .filter(_.getLevel == ch.qos.logback.classic.Level.WARN).map(_.getFormattedMessage)
    }

    thePoint {
      planWarnings(openAir, "2026-10-19T12:00:00Z") shouldBe empty
      planWarnings(openAir, "2026-07-19T12:00:00Z") should have size 1
      planWarnings(Multikino, "2026-10-19T12:00:00Z") should have size 1
    }
  }

  // 50 Filmstarts and 16 SensaCine venue pages have answered 404 for weeks (2026-10-29..11-12). The
  // quarantine already re-probes each of them once a day, not once a window, but every probe still
  // warned "chunked plan ... failed: HTTP 404": ~600 WARN lines in two weeks repeating an answer the
  // archive had held for days. A probe that finds a known-gone page still gone is the quarantine
  // working, so it says so at INFO; the FIRST 404 (not yet gone a day) still warns.
  it should "have the chunked planner log a quarantined venue's still-gone page at INFO, and warn for its first 404" in {
    val clock = Clock.fixed(GoneNow, ZoneOffset.UTC)
    def planWarnings(archive: InMemoryScrapeArchiveRepository): Seq[String] = {
      val scraper = new FakeChunkedScraper(Map.empty, cinema = Multikino) {
        override def planChunks()(using ListingLedger): Seq[String] =
          throw new tools.HttpStatusException(404, "GET", FlicksPage, None)
      }
      val planner = ChunkScrapePlanners(Map(Multikino.displayName -> scraper), new InMemoryChunkScrapeStore,
        new InMemoryTaskQueue, _ => throw new RuntimeException("no fallback"),
        new ScrapeFreshnessPolicy(new InMemoryFreshnessStore, clock = clock), clock = clock,
        scrapeArchive = archive)
      tools.LogCapture.thisThread(classOf[GonePageScrapePolicy].getName) { planner.plan(Multikino.displayName) shouldBe 0 }
        .filter(_.getLevel == ch.qos.logback.classic.Level.WARN).map(_.getFormattedMessage)
    }

    thePoint {
      planWarnings(goneArchive(Multikino, since = GoneNow.minusSeconds(5 * 86400), lastAttempt = GoneNow.minusSeconds(86400))) shouldBe empty
      planWarnings(goneArchive(Multikino, since = GoneNow.minusSeconds(3600), lastAttempt = GoneNow.minusSeconds(600))) should have size 1
      planWarnings(new InMemoryScrapeArchiveRepository) should have size 1
    }
  }

  // A venue that is merely BROKEN keeps its normal cadence: a 503 or a timeout is
  // a page that exists, and the fast retry is what recovers it.
  it should "keep scraping a venue that is failing for any other reason" in {
    val scraper = flicksScraper()
    val archive = new InMemoryScrapeArchiveRepository
    archive.record(ScrapeAttempt(Multikino, None, GoneNow.minusSeconds(5 * 86400), listingComplete = true,
      films = Seq.empty, error = Some("HttpStatusException: HTTP 503 for GET https://x/"),
      sourceKey = scraper.sourceKey))

    goneHandler(scraper, archive).handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 1
  }

  // Phoenix Leicester, 2026-10-12: three "the Savoy template changed" parse failures inside three
  // minutes filed a Sentry ERROR, and the next scrape was fine and stayed fine. An ERROR is a page to
  // act on; a parser that read the venue within the last day is a hiccup, so it is a WARN, and a
  // venue broken for a day (or never read at all) still files one, with its stack.
  private def levelOfParseFailure(lastSuccess: Option[Instant]): Seq[ch.qos.logback.classic.Level] =
    scrapeFailureLogged(new IllegalArgumentException("requirement failed: no '#Detail'"), lastSuccess).map(_.getLevel)

  /** What a plain scrape failing with `failure` logs at WARN and above, the venue last read at `lastSuccess`. */
  private def scrapeFailureLogged(failure: => Exception, lastSuccess: Option[Instant]): Seq[ch.qos.logback.classic.spi.ILoggingEvent] = {
    val scraper = new StubCinemaScraper(Multikino, throw failure)
    val archive = new InMemoryScrapeArchiveRepository
    lastSuccess.foreach(at => archive.record(ScrapeAttempt(Multikino, None, at, listingComplete = true, films = movieAt(Multikino))))
    val h = ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper), freshRunner(),
      new InMemoryFreshnessStore, clock = specClock, scrapeArchive = archive)
    tools.LogCapture.thisThread(classOf[GonePageScrapePolicy].getName, Some(ch.qos.logback.classic.Level.WARN)) {
      h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    }
  }

  // 46 prod WARNs a week read "Failed to refresh Kino Astra after 4786ms: null" (2026-12-06..13): an exception with
  // no message hid what failed. The line names it as the archive records it, its class when it says nothing.
  it should "name a failure that has no message by its class in the WARN line" in {
    scrapeFailureLogged(new NullPointerException(), Some(specClock.instant().minusSeconds(3600)))
      .map(_.getFormattedMessage.replaceAll("after \\d+ms", "after Nms")) shouldBe
      Seq(s"Failed to refresh ${Multikino.displayName} after Nms: java.lang.NullPointerException")
  }

  it should "log a parse failure at WARN, not ERROR, when the venue scraped fine within the last day" in {
    levelOfParseFailure(Some(specClock.instant().minusSeconds(3600))) shouldBe Seq(ch.qos.logback.classic.Level.WARN)
  }

  it should "log a parse failure at ERROR once the venue has not scraped for a day, or never has" in {
    levelOfParseFailure(Some(specClock.instant().minusSeconds(25 * 3600))) shouldBe Seq(ch.qos.logback.classic.Level.ERROR)
    levelOfParseFailure(None) shouldBe Seq(ch.qos.logback.classic.Level.ERROR)
  }

  it should "drop a task whose cinema is no longer in the catalogue" in {
    val h = ScrapeCinemaWorks(Map.empty, freshRunner(), new InMemoryFreshnessStore, clock = _root_.tools.SpecClock.Pinned)
    h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
  }

  // A deploy that retires a venue drops its queued tasks by policy: a WARN, nothing for anyone to act on.
  it should "log the drop of a task whose cinema left the catalogue at WARN" in {
    val h = ScrapeCinemaWorks(Map.empty, freshRunner(), new InMemoryFreshnessStore, clock = _root_.tools.SpecClock.Pinned)
    val logged = tools.LogCapture.thisThread(classOf[ScrapeCinemaWork].getName) { h.handle(task(Multikino)) }
    logged.filter(_.getFormattedMessage.startsWith("No scraper for task")).map(_.getLevel) shouldBe Seq(ch.qos.logback.classic.Level.WARN)
  }

  it should "swallow a scrape failure as Done and leave the cinema stale so the reaper retries" in {
    val scraper = new StubCinemaScraper(Multikino, throw new RuntimeException("HTTP 503 for GET https://x"))
    val PlainScrape(fresh, key, h) = plainScrapeOf(scraper)
    h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    fresh.isFresh(key, FreshnessKind.CinemaScrape, specClock.instant()) shouldBe false
  }

  // The plain path's twin of ChunkScrapeFlowSpec's: a stop's interrupt mid-fetch is no failed scrape of the venue.
  it should "let a shutdown's interrupt through a plain scrape rather than recording a failed one" in {
    val h = plainScrapeOf(new StubCinemaScraper(Multikino, throw new InterruptedException())).handler
    an[InterruptedException] should be thrownBy h.handle(task(Multikino))
  }

  // A worker's shutdown interrupts a chunked plan mid-fetch or mid-enqueue. It logged ERROR, so
  // every restart filed a Sentry issue (KINOWO-1F, KINOWO-2R) for the shutdown it was obeying.
  it should "let a chunked plan interrupted by shutdown go without an ERROR, keeping the interrupt" in {
    val interrupted = new InMemoryChunkScrapeStore with tools.contracts.FailsOnPurpose {
      override def activeRun(cinema: String): Option[ChunkRun] = throw new InterruptedException("sleep interrupted")
    }
    val scraper = new FakeChunkedScraper(Map("k" -> Nil))
    val planner = ChunkScrapePlanners(Map(Multikino.displayName -> scraper), interrupted, new InMemoryTaskQueue, _ => (),
      new ScrapeFreshnessPolicy(new InMemoryFreshnessStore, clock = specClock), clock = specClock)
    val h = ScrapeCinemaWorks(Map.empty, freshRunner(), new InMemoryFreshnessStore, clock = specClock, chunkPlanner = Some(planner))
    val errors = tools.LogCapture.thisThread(classOf[ChunkScrapePlanner].getName, Some(ch.qos.logback.classic.Level.ERROR)) {
      h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    }
    thePoint {
      Thread.interrupted() shouldBe true // re-asserted for the task loop's stop, and cleared for this test's thread
      errors shouldBe empty
    }
  }

  // Starvation regression (prod 2026-07-24 → 07-27, kinowo_de + kinowo_uk). A cinema
  // that never marks fresh has `lastFetchedAt = None`, and the reaper orders the due
  // set oldest-first with never-fetched AHEAD of every timestamp — so a permanently
  // broken venue sorts to the front of every tick and eats the per-tick cap forever,
  // while healthy cinemas behind it are never enqueued at all. Germany ran ~40 such
  // venues against a cap of 40 and scraped none of its other ~1000 cinemas for days.
  // After `immediateRetries` fast retries the failing cinema is parked on the normal
  // window, so the healthy ones behind it finally get their turn.
  it should "stop a permanently failing cinema from monopolising the per-tick cap and starving healthy cinemas" in {
    val now     = Instant.parse("2026-07-26T12:00:00Z")
    val broken  = new StubCinemaScraper(Multikino, throw new tools.HttpStatusException(404, "GET", "https://x", None))
    val healthy = new StubCinemaScraper(KinoApollo, movieAt(KinoApollo))
    val fresh   = new InMemoryFreshnessStore
    val queue   = new InMemoryTaskQueue
    // The prod shape: the healthy cinema was scraped at some point (an old stamp,
    // long past due), the broken one NEVER succeeded so it has no stamp at all —
    // and never-fetched sorts ahead of every timestamp in the reaper's oldest-first
    // order. Cap of 1 makes the contention explicit: one cinema wins each tick.
    fresh.markFresh(ScrapeFreshnessPolicy.scrapeKey(KinoApollo), FreshnessKind.CinemaScrape, now.minusSeconds(10 * 86400))
    val clock   = Clock.fixed(now, ZoneOffset.UTC)
    val reaper  = ScrapeReapers(Seq(broken, healthy), queue, fresh, maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(1), clock = clock, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    val handler = ScrapeCinemaWorks(
      Seq(broken, healthy).map(s => ScrapeCinemaWork.scraperKey(s.cinema) -> (s: CinemaScraper)).toMap,
      freshRunner(), fresh, new DueWindow(60.minutes), clock)

    // Each round: the reaper enqueues one cinema, the worker runs it to completion.
    def round(): Unit = {
      reaper.tick()
      var next = queue.claim(WorkerId("w"), 1.minute, now)
      while (next.isDefined) {
        handler.handle(next.get)
        queue.complete(next.get.id, WorkerId("w"))
        next = queue.claim(WorkerId("w"), 1.minute, now)
      }
    }

    // The broken cinema wins the first rounds — that fast retry is deliberate, for
    // transients — but its budget runs out, so the healthy cinema behind it is no
    // longer starved. Before the fix `healthy.calls` stayed 0 for ANY number
    // of ticks: that is precisely the German/UK outage.
    (1 to 5).foreach(_ => round())
    broken.calls should be >= 3
    healthy.calls should be >= 1
  }

  it should "scrape (not skip) a cinema the reaper deems due even when its last scrape was inside the rolling TTL" in {
    // Regression: the reaper enqueues on a phase-window boundary; the handler must
    // re-gate on the SAME DueWindow, not a rolling freshness TTL. A cinema scraped
    // just before its boundary is due again just after it, yet still within the
    // window's TTL — the old isFresh re-gate would skip a task the reaper keeps
    // enqueuing, churning the queue without ever scraping. Both share DueWindow now.
    val period    = 15.minutes
    val due        = new DueWindow(period)
    val key        = ScrapeFreshnessPolicy.scrapeKey(Multikino)
    val phase      = tools.DueBoundary.hashedPhaseMillis(key, period.toMillis)
    val w          = 100L
    val stampedAt  = Instant.ofEpochMilli(phase + w * period.toMillis + period.toMillis - 60000) // 1 min before boundary
    val now        = Instant.ofEpochMilli(phase + (w + 1) * period.toMillis + 60000)             // 1 min after  boundary
    val scraper    = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val fresh      = new InMemoryFreshnessStore
    fresh.markFresh(key, FreshnessKind.CinemaScrape, stampedAt)
    val h = ScrapeCinemaWorks(Map(ScrapeCinemaWork.scraperKey(Multikino) -> scraper),
      freshRunner(), fresh, due, Clock.fixed(now, ZoneOffset.UTC))
    h.handle(task(Multikino)) shouldBe HandlerOutcome.Done
    scraper.calls shouldBe 1
  }

  // ── ScrapeReaper ──────────────────────────────────────────────────────────

  "ScrapeReaper" should "enqueue a stale cinema and not double-enqueue while the task is still active" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val queue   = new InMemoryTaskQueue
    val reaper  = ScrapeReapers(Seq(scraper), queue, new InMemoryFreshnessStore, clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tick() shouldBe 1
    reaper.tick() shouldBe 0 // dedup — task still waiting
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
  }

  it should "submit a tick's tasks at the instant the tick is handed, not a second read of its clock" in {
    val queue  = new InMemoryTaskQueue
    val tickAt = Instant.parse("2026-07-03T09:40:00Z")
    // a minute on every read: a second read of it would stamp the enqueue at another instant
    val clock  = new _root_.tools.MutableClock(tickAt).movingEachReadBy(java.time.Duration.ofMinutes(1))
    val reaper = ScrapeReapers(Seq(new StubCinemaScraper(Multikino, movieAt(Multikino))), queue, new InMemoryFreshnessStore, clock = clock,
      scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tickIfClaimed(tickAt) shouldBe 1
    thePoint { queue.monitor(10).active.map(_.submittedAt) shouldBe Seq(tickAt) }
  }

  it should "not enqueue a cinema that is still fresh" in {
    val scraper = new StubCinemaScraper(KinoApollo, movieAt(KinoApollo))
    val fresh   = new InMemoryFreshnessStore
    fresh.markFresh(ScrapeFreshnessPolicy.scrapeKey(KinoApollo), FreshnessKind.CinemaScrape, specClock.instant())
    val reaper  = ScrapeReapers(Seq(scraper), new InMemoryTaskQueue, fresh, clock = specClock, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tick() shouldBe 0
  }

  it should "enqueue each of several stale cinemas once" in {
    val scrapers = Seq(new StubCinemaScraper(Multikino, movieAt(Multikino)), new StubCinemaScraper(KinoApollo, movieAt(KinoApollo)))
    val queue    = new InMemoryTaskQueue
    val reaper   = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore, clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tick() shouldBe 2
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 2L
  }

  // Boot-storm guard: a cold worker sees every cinema stale at once. Enqueuing all
  // of them lets the TaskWorker pool drain flat-out for minutes and exhaust the
  // shared-CPU credit balance. The reaper caps the per-tick batch so it drains
  // inside the tick interval (idle gaps let credit recover); the backlog clears
  // over later ticks. The queue dedups, so in-flight cinemas don't re-count.
  it should "enqueue at most maxEnqueuePerTick stale cinemas per tick and drain the rest on later ticks" in {
    val scrapers = fiveVenueScrapers
    val queue  = new InMemoryTaskQueue
    val reaper = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore, maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(2), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tick() shouldBe 2            // first batch capped at 2
    reaper.tick() shouldBe 2            // first 2 still in-flight (deduped) → next 2 enqueue
    reaper.tick() shouldBe 1            // last stale cinema
    reaper.tick() shouldBe 0            // nothing left to enqueue
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 5L
  }

  // Post-boot enqueue RAMP: even with the per-tick cap, enqueuing the FULL cap from
  // the very first tick drains a restart's whole-corpus backlog flat-out, re-draining
  // the CPU-credit the restart just reset (the residual boot-storm spike). The ramp
  // grows the cap from ~1/5 up to full over `bootRamp` so the early ticks stay small
  // and the pool idles to rebuild credit. `rampedCap` is the pure curve.
  it should "ramp the per-tick cap from a fraction up to the full cap over bootRamp" in {
    val t0 = Instant.parse("2026-07-03T09:40:00Z")
    val reaper = new ScrapeAdmission(1, Freshness.DefaultScrapeTtl, 1.minute,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(10), bootRamp = settings.ScrapeBootRamp(10.minutes), costs = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1)))
    reaper.rampedCap(t0) shouldBe 2                       // first tick: floor = max(1, 10/5)
    reaper.rampedCap(t0.plusSeconds(5 * 60)) shouldBe 5   // half-way through the ramp
    reaper.rampedCap(t0.plusSeconds(10 * 60)) shouldBe 10 // ramp complete → full cap
    reaper.rampedCap(t0.plusSeconds(30 * 60)) shouldBe 10 // stays at full cap afterwards
  }

  it should "leave the cap unramped when bootRamp is disabled (the default) or the cap is unbounded" in {
    val t0 = Instant.parse("2026-07-03T09:40:00Z")
    // bootRamp defaults to 0 → no ramp, full cap from the first tick.
    val noRamp = new ScrapeAdmission(1, Freshness.DefaultScrapeTtl, 1.minute, maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(10), costs = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1)))
    noRamp.rampedCap(t0) shouldBe 10
    // Unbounded cap (the direct-tick test default) is never ramped.
    val unbounded = new ScrapeAdmission(1, Freshness.DefaultScrapeTtl, 1.minute, bootRamp = settings.ScrapeBootRamp(10.minutes), costs = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1)))
    thePoint {
      unbounded.rampedCap(t0) shouldBe Int.MaxValue
    }
  }

  it should "enqueue only the ramped floor on the first post-boot tick, then the full cap once the ramp elapses" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    val reaper   = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(5), bootRamp = settings.ScrapeBootRamp(10.minutes), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    val t0 = Instant.parse("2026-07-03T09:40:00Z")
    reaper.tickIfClaimed(t0) shouldBe 1                        // ramped floor max(1,5/5)=1 — NOT all 5 due (the pre-ramp behaviour)
    reaper.tickIfClaimed(t0.plusSeconds(10 * 60)) shouldBe 4   // ramp done → full cap 5, minus the 1 still waiting (deduped)
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 5L
  }

  // Fairness under the cap: when more cinemas are due than the per-tick cap allows,
  // the reaper must enqueue the MOST-OVERDUE first, not the head of its fixed
  // city→catalogue list. Otherwise a credit-throttled worker that drains slowly
  // keeps re-enqueuing the same front cinemas every tick and STARVES the tail (the
  // last cities) — they'd never get scraped while the backlog persists. Here the
  // tail-of-list cinemas carry the OLDEST stamps; under a cap of 2 they (not the
  // two head-of-list cinemas) must win the tick.
  it should "enqueue the most-overdue cinemas first when the per-tick cap bites, not the head of the list" in {
    val now = Instant.parse("2026-06-20T08:00:00Z")
    // List order: Multikino, KinoApollo, KinoMuza, Rialto, Helios.
    // Stamp them so the LAST two in the list are the most overdue (oldest stamps),
    // and all are past their DueWindow boundary so every one is due.
    val ordered = Seq(Multikino, KinoApollo, KinoMuza, Rialto, Helios)
    val ageMinutes = Map(    // larger age = more overdue
      Multikino  -> 31L, KinoApollo -> 32L, KinoMuza -> 33L, Rialto -> 90L, Helios -> 120L)
    val fresh = new InMemoryFreshnessStore
    ordered.foreach(c =>
      fresh.markFresh(ScrapeFreshnessPolicy.scrapeKey(c), FreshnessKind.CinemaScrape,
        now.minusSeconds(ageMinutes(c) * 60)))
    val scrapers = ordered.map(c => new StubCinemaScraper(c, movieAt(c)))
    val queue    = new InMemoryTaskQueue
    val reaper   = ScrapeReapers(scrapers, queue, fresh, maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(2),
      clock = Clock.fixed(now, ZoneOffset.UTC), scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    reaper.tick() shouldBe 2
    val enqueuedKeys = queue.monitor(100).active.map(_.dedupKey).toSet
    // The two OLDEST (Helios=120m, Rialto=90m) — at the TAIL of the list — must win,
    // NOT the head-of-list Multikino/KinoApollo the old fixed-order takeWhile chose.
    thePoint {
      enqueuedKeys shouldBe Set(ScrapeFreshnessPolicy.scrapeKey(Helios), ScrapeFreshnessPolicy.scrapeKey(Rialto))
    }
  }

  // THE CAP IS COUNTED IN VENUES, and on a chunked country a venue is not a unit of
  // work — which is what re-arms the burst on every boot, since a restart clears the
  // backlog accounting and the reaper takes this path with a whole corpus due.
  // 40 UK venues
  // is ~1,440 chunk fetches dumped in one tick: ~20 minutes of work for a 4-worker
  // pool paced at 5 req/s. The pool pins at 100% and stays there, carrying a backlog
  // that keeps it pinned.
  //
  // The work itself is sustainable — UK needs ~72 tasks/min against a ~300/min ceiling,
  // a 24% duty cycle. Only the BURST is the problem, so bound the outstanding work and
  // let the steady rate through.
  it should "not pile a fresh batch onto a backlog that is still draining" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    val reaper = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(4), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    // Not throttled: the healthy path. A previous tick's venue is still fanned out.
    (1 to 4).foreach(i => queue.enqueue(TaskType.ScrapeChunk, s"chunk-$i", Map("chunk" -> i.toString), submittedAt = _root_.tools.SpecClock.Pinned.instant()))
    reaper.tick() shouldBe 0

    // Two chunks finish → two task-slots free → two more cinemas may go in.
    (1 to 2).foreach { _ =>
      val c = queue.claim(WorkerId("w"), 1.minute, _root_.tools.SpecClock.Pinned.instant()).get
      queue.complete(c.id, WorkerId("w"))
    }
    thePoint {
      reaper.tick() shouldBe 2
    }
  }

  // Both bounds above are checked BEFORE the fan-out exists, so on an EMPTY queue they
  // still wave through a full batch of venues that becomes ~36x that many tasks a
  // moment later — the sawtooth visible on kinowo-worker-uk 2026-07-28, where
  // ScrapeCinema draining 19 -> 0 put ScrapeChunk 244 -> 791 in one step. Budgeting in
  // tasks only works if the venue count is converted at ADMISSION time, which means
  // knowing what a venue costs: ~36 tasks for a UK Flicks venue, ~16 for a German one,
  // 1 for an unchunked Polish one.
  it should "admit venues by what they will FAN OUT to, not by their own count" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    val reaper = reaperOver(scrapers, queue, new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(10)))

    // Empty queue, 5 cinemas due, a 20-task budget and 10 tasks per venue → 2 venues.
    // Without the conversion this admits all 5, i.e. ~50 tasks against a budget of 20.
    reaper.tick() shouldBe 2
  }

  // The flat per-venue number is a country-wide guess; each venue's own measured cost
  // replaces it once scrapes have recorded one. Five venues measured at 4 tasks fit a
  // 20-task budget, where the guess of 10 a venue admitted only 2.
  it should "admit venues by their own measured cost once one is recorded" in {
    val scrapers  = fiveVenueScrapers
    val estimates = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(10))
    estimates.update(scrapers.map(s => ScrapeFreshnessPolicy.scrapeKey(s.cinema) -> 4.0).toMap)
    val reaper = reaperOver(scrapers, new InMemoryTaskQueue, estimates)

    reaper.tick() shouldBe 5
  }

  // Priced per venue, not at the typical cost: four venues at 1 task and one at 18 are 22
  // tasks, which a 20-task budget cannot take in one tick — though at the typical (median)
  // cost of 1 all five would look like 5.
  it should "price each venue at its own cost, not the typical one" in {
    val scrapers  = fiveVenueScrapers
    val estimates = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1))
    estimates.update(scrapers.map(s => ScrapeFreshnessPolicy.scrapeKey(s.cinema) -> (if (s.cinema == Multikino) 18.0 else 1.0)).toMap)
    val reaper = reaperOver(scrapers, new InMemoryTaskQueue, estimates)

    reaper.tick() should be < 5
  }

  // Admission stops at the first venue that doesn't fit, so a venue heavier than the whole
  // budget would never fit and would stay overdue forever. It goes alone once the room
  // could hold a typical venue.
  it should "still admit a venue heavier than the whole budget, alone" in {
    val scrapers  = Seq(Multikino, KinoApollo, KinoMuza).map(c => new StubCinemaScraper(c, movieAt(c)))
    val fresh     = new InMemoryFreshnessStore
    Seq(KinoApollo, KinoMuza).foreach(c => fresh.markFresh(ScrapeFreshnessPolicy.scrapeKey(c), FreshnessKind.CinemaScrape, specClock.instant()))
    val estimates = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1))
    estimates.update(Map(ScrapeFreshnessPolicy.scrapeKey(Multikino) -> 100.0,
      ScrapeFreshnessPolicy.scrapeKey(KinoApollo) -> 4.0, ScrapeFreshnessPolicy.scrapeKey(KinoMuza) -> 4.0))
    val reaper = ScrapeReapers(scrapers, new InMemoryTaskQueue, fresh, clock = specClock,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(20),
      costs = estimates, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    reaper.tick() shouldBe 1
    reaper.tick() shouldBe 0 // its 100 tasks now fill the budget
  }

  // A chunked venue is stamped by whichever step TERMINATES its scrape, not by the
  // ScrapeCinema task that starts it — so it stays "most overdue" for the whole
  // duration of its own run, and most-overdue-first ordering re-admits it every tick.
  // Those re-admissions no-op against the run mutex, burning the admission budget
  // without advancing anything. Prod 2026-07-29: ~139 ScrapeCinema/h completed but
  // only ~30-45/h stamped, against ~120/h needed, so the oldest UK cinema aged in a
  // straight diagonal to 14.6h against a 7h window.
  // Any cap must still sweep the roster once per freshness window — that is what the
  // cadence floor is for. Expressed in VENUES that held; once a budget became
  // task-denominated, dividing it by a chunked country's fan-out collapsed it to ONE
  // venue a tick, and the oldest-scrape age climbed in a straight diagonal (UK to 15h
  // against a 7h window) while the queue sat EMPTY.
  // A chunked venue's fan-out is deliberately staggered over ChunkEnqueueSpread so it
  // can't monopolise the pool, which means a venue takes the WHOLE spread window to
  // finish however fast the pool is. Throughput is therefore concurrent-venues divided
  // by the spread — so the outstanding budget, which decides how many venues can be in
  // flight, has to account for it. A flat 150 tasks gave UK 4 concurrent venues over a
  // 5min spread = 48 venues/h against the 120 its roster needs, and DE 9 = 108/h
  // against 511. Prod 2026-07-29 showed the signature: pool worked_on=0 (IDLE) beside
  // 116 waiting tasks, because the waiting chunks were not yet ELIGIBLE.
  it should "size the outstanding budget for the spread, so venues can run concurrently" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    // 5 cinemas / 2-tick window = 3 venues per tick, each dripping over a 3-tick
    // spread → 9 venues must be in flight at once. At 10 tasks a venue a flat 20-task
    // budget would admit 2; the spread floor lifts it to cover all 5 that are due.
    val reaper = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore,
      dueWindow = new DueWindow(2.minutes), interval = services.tasks.ScrapeReaper.TickInterval(1.minute),
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(20),
      costs = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(10)), chunkSpread = settings.ScrapeChunkSpread(3.minutes), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    reaper.tick() shouldBe 5
  }

  // The floor is the roster's work per window, which is the SUM of its venues' costs, so
  // it must be priced at the mean venue, not the median. Priced at the median it starved
  // US (median 17, mean 30): the sweep took ~16h against a 14h window, fell behind a little
  // more each pass, and every ~3 days the lag crossed half a period and left a cohort of
  // chunked venues un-due for hours at once (2026-10-20, 10-23, 10-26).
  it should "price the cadence floor at the mean venue's cost, not the median's" in {
    val scrapers  = fiveVenueScrapers
    val estimates = new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(1))
    // Median 1, mean 9: one chunked venue among four unchunked ones.
    estimates.update(scrapers.map(s => ScrapeFreshnessPolicy.scrapeKey(s.cinema) -> (if (s.cinema == Multikino) 41.0 else 1.0)).toMap)
    // 3 venues per tick over a 3-tick spread = 9 in flight: 9 tasks at the median, which
    // cannot take the 45 the five due venues cost; 81 at the mean, which can.
    val reaper = ScrapeReapers(scrapers, new InMemoryTaskQueue, new InMemoryFreshnessStore,
      dueWindow = new DueWindow(2.minutes), interval = services.tasks.ScrapeReaper.TickInterval(1.minute),
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(1),
      costs = estimates, chunkSpread = settings.ScrapeChunkSpread(3.minutes), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    reaper.tick() shouldBe 5
  }

  it should "leave a cinema whose scrape is already running out of the due set" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    val running  = scala.collection.mutable.Set(Multikino.displayName, KinoApollo.displayName)
    val reaper = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue),
      inFlight = (name: String) => running.contains(name), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    // All 5 are due, but two are mid-run → only the other three are admitted.
    reaper.tick() shouldBe 3

    // The run finishes; the venue is still unstamped, so now it may be admitted.
    running.clear()
    thePoint {
      reaper.tick() shouldBe 2
    }
  }

  // Asked one venue at a time, the chunk-run store was read once per due venue every tick
  // (~24 reads/s of `scrape_runs` on US, 2026-10-01). A tick asks for one snapshot.
  it should "ask which cinemas are mid-scrape once per tick, not once per due cinema" in {
    val scrapers  = fiveVenueScrapers
    var snapshots, single = 0
    val inFlight = new ScrapeInFlight {
      def isRunning(cinemaName: String): Boolean = { single += 1; false }
      override def snapshot(): String => Boolean = { snapshots += 1; _ == Multikino.displayName }
    }
    val reaper = ScrapeReapers(scrapers, new InMemoryTaskQueue, new InMemoryFreshnessStore,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), inFlight = inFlight, clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tick() shouldBe 4
    snapshots shouldBe 1
    single shouldBe 0
  }

  // A venue whose planner has been admitted but has NOT run yet is 36 tasks of work
  // that exist only as an intention. Counting it as the one task it currently is lets
  // the reaper keep admitting against a budget it has already committed: prod showed
  // ScrapeCinema=13 waiting with ScrapeChunk=0, i.e. ~470 tasks of pending fan-out that
  // the bound read as 13. Left alone it accumulates to the budget in VENUES and then
  // fans out to ~36x it, which is worse than the burst it replaced.
  it should "count an un-run planner as the fan-out it is about to become" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    val reaper = reaperOver(scrapers, queue, new ScrapeCostEstimates(settings.ScrapeTasksPerVenue(10)))

    // First tick admits 2 venues (20-task budget / 10). They are still WAITING — none
    // has fanned out — so the budget is already fully committed and the next tick must
    // add nothing. Counting those two as 2 tasks instead of 20 would admit 1 more.
    reaper.tick() shouldBe 2
    queue.waitingCount(TaskType.ScrapeCinema) shouldBe 2
    reaper.tick() shouldBe 0
  }

  // The backlog gauge used to fail OPEN: a count Mongo could not answer came back as 0,
  // which is the reading of an EMPTY queue — so the one moment the queue's state was
  // unknown was the moment the reaper admitted its whole budget on top of it. Unknown
  // must admit nothing; the next tick re-reads.
  it should "admit NOTHING when the waiting count cannot be read (unknown is not empty)" in {
    val scrapers = Seq(Multikino, KinoApollo, KinoMuza).map(c => new StubCinemaScraper(c, movieAt(c)))
    val unreadable = new InMemoryTaskQueue {
      override def waitingCount(taskType: TaskType): Int = throw new RuntimeException("mongo down")
    }
    val reaper = ScrapeReapers(scrapers, unreadable, new InMemoryFreshnessStore,
      maxEnqueuePerTick = settings.ScrapeMaxEnqueuePerTick(Int.MaxValue), maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(20), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))

    reaper.tick() shouldBe 0
    unreadable.countByState() shouldBe empty
  }

  // Parse-wave smoothing: a healthy tick's due batch otherwise hits the queue at one
  // instant, so the scrapes fetch in parallel and their payloads PARSE together — a
  // CPU spike that floors the shared-CPU credit balance. `planSlices` splits the
  // batch into staggered groups (same total, lower peak). Pure-curve check: 5 items
  // into 3 slices → sizes [2,2,1] at offsets 0/20/40s of the 1-min interval.
  it should "plan the tick's batch into staggered, size-balanced slices" in {
    val reaper = slicingTick
    val batch  = Vector("a" -> "A", "b" -> "B", "c" -> "C", "d" -> "D", "e" -> "E")
    val plan   = reaper.planSlices(batch, slices = 3)
    plan.map(_._2.size) shouldBe Vector(2, 2, 1)                 // remainder to the earlier groups
    plan.map(_._1)      shouldBe Vector(0.seconds, 20.seconds, 40.seconds) // spread across the 1-min tick
    plan.flatMap(_._2)  shouldBe batch                          // every cinema kept, in order
  }

  it should "leave the batch a single un-staggered group when spread is disabled (slices <= 1)" in {
    val reaper = slicingTick
    reaper.planSlices(Vector("a" -> "A", "b" -> "B"), slices = 1) shouldBe
      Vector((0.seconds, Vector("a" -> "A", "b" -> "B")))
  }

  // End-to-end: with enqueueSpread > 1 a healthy tick enqueues only the FIRST slice
  // synchronously and DEFERS the rest onto the scheduler, so the parses don't clump.
  // (With the un-spread default the whole batch would enqueue at once — the pre-change
  // behaviour this asserts against.) A capturing `scheduleSlice` observes the stagger
  // deterministically without wall-clock waits.
  it should "enqueue only the first slice synchronously and defer the rest when enqueueSpread > 1" in {
    val scrapers = fiveVenueScrapers
    val queue    = new InMemoryTaskQueue
    val deferred = scala.collection.mutable.ArrayBuffer[Runnable]()
    val reaper   = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore, enqueueSpread = settings.ScrapeEnqueueSpreadSlices(3), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"), scheduleSlice = Some((_, task) => { deferred += task; () }))
    // 5 due → slices [2,2,1]; only the first 2 enqueue now, the two later slices defer.
    reaper.tick() shouldBe 2
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 2L
    deferred.size shouldBe 2
    // Draining the deferred slices enqueues the remaining cinemas — same total, spread out.
    deferred.foreach(_.run())
    thePoint {
      queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 5L
    }
  }

  it should "not enqueue when another machine has claimed this minute's occurrence" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val queue   = new InMemoryTaskQueue
    val reaper  = ScrapeReapers(Seq(scraper), queue, new InMemoryFreshnessStore,
      runStore = NeverClaimScheduledRunStore, clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tickIfClaimed(_root_.tools.SpecClock.Pinned.instant()) shouldBe 0
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 0L
  }

  it should "enqueue stale cinemas when it wins this minute's occurrence claim" in {
    val scraper = new StubCinemaScraper(Multikino, movieAt(Multikino))
    val queue   = new InMemoryTaskQueue
    val reaper  = ScrapeReapers(Seq(scraper), queue, new InMemoryFreshnessStore,
      runStore = new InMemoryScheduledRunStore, clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tickIfClaimed(_root_.tools.SpecClock.Pinned.instant()) shouldBe 1
    queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L
  }

  // Boot-cost guard: on a cold worker every cinema is stale, so the first tick
  // enqueues all of them at once for the TaskWorker to drain — the queue-mode
  // boot scrape burst. `start()` must hold that first tick back by `initialDelay`
  // so it doesn't pile onto the cold-JVM cache hydrate. (Before this change the
  // initial delay was a hardcoded `0L`, so the tick fired immediately and the
  // `shouldBe 0L` assertion below would fail.)
  it should "hold the first tick until the initial delay elapses" in {
    val queue     = new InMemoryTaskQueue
    val clock     = new tools.MutableClock(specClock.instant())
    val scheduler = new tools.ManualScheduler(clock)
    val reaper = ScrapeReapers(Seq(new StubCinemaScraper(Multikino, movieAt(Multikino))),
                                  queue, new InMemoryFreshnessStore, initialDelay = settings.ScrapeInitialDelay(300.millis),
                                  clock = clock, scheduler = scheduler)
    afterwards(reaper.stop()) {
      reaper.start()
      scheduler.advance(java.time.Duration.ofMillis(299))
      queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 0L // still within the delay
      scheduler.advance(java.time.Duration.ofMillis(1))
      thePoint {
        queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 1L // delay elapsed → first tick ran
      }
    }
  }

  /** A freshness store whose scrape readiness waits on the returned promise, counting how often it is asked. */
  private final class GatedFreshness(gate: scala.concurrent.Promise[Unit]) extends InMemoryFreshnessStore {
    val asked = new java.util.concurrent.atomic.AtomicInteger(0)
    override def whenReady(kind: FreshnessKind): scala.concurrent.Future[Unit] =
      if (kind == FreshnessKind.CinemaScrape) { asked.incrementAndGet(); gate.future } else super.whenReady(kind)
  }
  private def gatedFreshness() = { val gate = scala.concurrent.Promise[Unit](); (gate, new GatedFreshness(gate)) }

  /** Grants every tick's occurrence claim and counts them — how a spec sees that a tick ran. */
  private final class CountingRunStore extends services.schedule.ScheduledRunStore {
    val claims = new java.util.concurrent.atomic.AtomicInteger(0)
    def claim(occurrenceId: services.schedule.OccurrenceId): Boolean = { claims.incrementAndGet(); true }
  }

  // Boot-storm guard: at a cold boot the freshness mirror hydrates asynchronously,
  // so before it lands every cinema reads as stale. If the reaper ticked then, it
  // would enqueue ALL of them — the 300-wide storm that drained the CPU credit
  // balance. `start()` must hold the first tick until `whenReady(CinemaScrape)`
  // signals the scrape stamps are loaded; by then they're fresh, so nothing
  // enqueues. (Before the gate, the first tick fired at initialDelay=0 against the
  // empty mirror and the first `shouldBe 0L` below would see both cinemas queued.)
  it should "wait for the freshness mirror to hydrate before its first tick, so a slow boot doesn't re-scrape every cinema" in {
    val (gate, fresh) = gatedFreshness()
    val scrapers = Seq(new StubCinemaScraper(Multikino, movieAt(Multikino)),
                       new StubCinemaScraper(KinoApollo, movieAt(KinoApollo)))
    val queue  = new InMemoryTaskQueue
    val ticks  = new CountingRunStore
    val reaper = ScrapeReapers(scrapers, queue, fresh, initialDelay = settings.ScrapeInitialDelay(0.seconds),
      readyTimeout = services.tasks.ScrapeReaper.ReadyTimeout(20.millis), runStore = ticks, clock = specClock, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    afterwards(reaper.stop()) {
      reaper.start()
      // Several readiness waits have run out with the gate closed → the reaper is holding, not ticking.
      eventually(fresh.asked.get should be >= 3)
      ticks.claims.get shouldBe 0
      queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 0L
      // Boot hydrate lands: stamps populate the mirror (fresh), then readiness fires.
      scrapers.foreach(s => fresh.markFresh(ScrapeFreshnessPolicy.scrapeKey(s.cinema), FreshnessKind.CinemaScrape, specClock.instant()))
      gate.success(())
      eventually(ticks.claims.get should be >= 1)
      // First tick ran post-hydrate and found every cinema fresh → no storm.
      thePoint {
        queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 0L
      }
    }
  }

  // Boot-storm guard, the stacked-restart case: if the freshness mirror never
  // hydrates within a single ready timeout (a slow/throttled Mongo — exactly what
  // an in-progress storm causes), the reaper must keep HOLDING its ticks, not fail
  // open and re-scrape every cinema. Before this fix it waited only `readyTimeout`
  // then ticked against the empty mirror, enqueuing all ~300 — which threw more
  // load at the already-slow Mongo so the next restart hydrated slower still and
  // stormed again. Now it keeps waiting for as long as the mirror is unready (and
  // readiness itself is withheld until a hydrate succeeds), so a cold mirror yields
  // zero enqueues no matter how many ready timeouts elapse; once readiness fires,
  // normal ticking resumes.
  it should "keep holding ticks instead of failing open and storming while the freshness mirror stays unhydrated" in {
    val (gate, fresh) = gatedFreshness()
    val scrapers = Seq(new StubCinemaScraper(Multikino, movieAt(Multikino)),
                       new StubCinemaScraper(KinoApollo, movieAt(KinoApollo)))
    val queue  = new InMemoryTaskQueue
    val reaper = ScrapeReapers(scrapers, queue, fresh,
      initialDelay = settings.ScrapeInitialDelay(0.seconds), readyTimeout = services.tasks.ScrapeReaper.ReadyTimeout(20.millis), interval = services.tasks.ScrapeReaper.TickInterval(50.millis), clock = _root_.tools.SpecClock.Pinned, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    afterwards(reaper.stop()) {
      reaper.start()
      // Several ready timeouts pass with the mirror still cold: the reaper asks again each time.
      // Before the fix it asked once, failed open, and enqueued both stale cinemas.
      eventually(fresh.asked.get should be >= 5)
      queue.countByState().getOrElse(TaskState.Waiting, 0L) shouldBe 0L
      gate.success(()) // mirror reports ready → the legitimate cold-start scrape may now proceed
      thePoint {
        eventually(queue.countByState().getOrElse(TaskState.Waiting, 0L) should be > 0L)
      }
    }
  }

  // ── WorkerHeartbeat: queue-depth diagnostic ─────────────────────────────────

  "WorkerHeartbeat.statusLine" should "report the queue backlog depth" in {
    val queue = new InMemoryTaskQueue
    queue.enqueue(TaskType.ScrapeCinema, "a", submittedAt = _root_.tools.SpecClock.Pinned.instant())
    queue.enqueue(TaskType.ScrapeCinema, "b", submittedAt = _root_.tools.SpecClock.Pinned.instant())
    val line = new WorkerHeartbeat(queue, now = () => _root_.tools.SpecClock.Pinned.millis(), threadPools = tools.ThreadPools.Unmanaged).statusLine(scala.util.Try(queue.countByState()))
    line should include ("waiting=2")
    line should include ("backlog=2")
  }

  // The scrape reaper's completion was recorded when its tick RETURNED, so a tick that merely handed its spread slices to
  // the scheduler completed though every slice then failed, and one whose waiting count could not be read (admitting
  // nothing) or whose every enqueue the queue refused completed too. The work completes it now.
  "A scheduled scrape tick" should "complete only once its last spread slice has enqueued" in {
    val scrapers  = Seq(Multikino, KinoApollo, KinoMuza).map(c => new StubCinemaScraper(c, movieAt(c)))
    val clock     = new tools.MutableClock(specClock.instant())
    val scheduler = new tools.ManualScheduler(clock)
    val ticks     = new tools.RecordingTickRecorder
    val deferred  = scala.collection.mutable.ArrayBuffer[Runnable]()
    val reaper    = ScrapeReapers(scrapers, new InMemoryTaskQueue, new InMemoryFreshnessStore,
      enqueueSpread = settings.ScrapeEnqueueSpreadSlices(3), initialDelay = settings.ScrapeInitialDelay(0.millis),
      clock = clock, scheduler = scheduler, ticks = ticks, scheduleSlice = Some((_, task) => { deferred += task; () }))
    afterwards(reaper.stop()) {
      reaper.start()
      scheduler.advance(java.time.Duration.ZERO)
      deferred.size shouldBe 2
      ticks.completedRuns shouldBe empty      // handed off, not done
      deferred(0).run()
      ticks.completedRuns shouldBe empty
      deferred(1).run()
      thePoint {
        ticks.completedRuns.map(_._1) shouldBe Seq("scrape-reaper")
      }
    }
  }

  it should "not complete when a spread slice could not enqueue" in {
    val scrapers  = Seq(Multikino, KinoApollo, KinoMuza).map(c => new StubCinemaScraper(c, movieAt(c)))
    val queue     = new FailingEnqueueTaskQueue
    queue.failing.set(false)
    val ticks     = new tools.RecordingTickRecorder
    val deferred  = scala.collection.mutable.ArrayBuffer[Runnable]()
    val reaper    = ScrapeReapers(scrapers, queue, new InMemoryFreshnessStore,
      enqueueSpread = settings.ScrapeEnqueueSpreadSlices(3), clock = _root_.tools.SpecClock.Pinned, ticks = ticks, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"), scheduleSlice = Some((_, task) => { deferred += task; () }))
    reaper.tickIfClaimed(_root_.tools.SpecClock.Pinned.instant())
    queue.failing.set(true)
    tools.LogCapture.capture(classOf[ScrapeTick].getName)(deferred.foreach(_.run()))
    ticks.completedRuns shouldBe empty
  }

  it should "stamp a completed tick with the instant it was run at, not a read of its own" in {
    val ticks  = new tools.RecordingTickRecorder
    val at     = _root_.tools.SpecClock.Pinned.instant().plusSeconds(90)
    val reaper = ScrapeReapers(Seq(Multikino).map(c => new StubCinemaScraper(c, movieAt(c))), new InMemoryTaskQueue, new InMemoryFreshnessStore,
      runStore = NeverClaimScheduledRunStore, clock = _root_.tools.SpecClock.Pinned, ticks = ticks, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper.tickIfClaimed(at)
    ticks.completedAt shouldBe Seq(at)
  }

  it should "not complete when its waiting count is unreadable or its enqueues fail, and complete a lost claim" in {
    val scrapers = Seq(Multikino, KinoApollo).map(c => new StubCinemaScraper(c, movieAt(c)))
    val ticks    = new tools.RecordingTickRecorder
    val queue    = new FailingEnqueueTaskQueue
    def reaper(q: TaskQueue, runStore: services.schedule.ScheduledRunStore = new InMemoryScheduledRunStore) =
      ScrapeReapers(scrapers, q, new InMemoryFreshnessStore, maxOutstandingScrapeTasks = settings.ScrapeMaxOutstandingTasks(20),
        runStore = runStore, clock = _root_.tools.SpecClock.Pinned, ticks = ticks, scheduler = tools.DaemonExecutors.scheduler("scrape-reaper"))
    reaper(new FailingReadTaskQueue).tickIfClaimed(_root_.tools.SpecClock.Pinned.instant()) shouldBe 0
    reaper(queue).tickIfClaimed(_root_.tools.SpecClock.Pinned.instant()) shouldBe 0
    ticks.completedRuns shouldBe empty
    reaper(queue, NeverClaimScheduledRunStore).tickIfClaimed(_root_.tools.SpecClock.Pinned.instant()) shouldBe 0
    ticks.completedRuns should have size 1   // another replica's window: a no-op, completed
    queue.failing.set(false)
    thePoint {
      reaper(queue).tickIfClaimed(_root_.tools.SpecClock.Pinned.instant()) shouldBe 2
      ticks.completedRuns should have size 2
    }
  }
}
