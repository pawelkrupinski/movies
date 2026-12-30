package services.venuepages

import models.{EnrichmentUptimeService, KinoApollo}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.UptimeMonitor
import services.cinemas.FakeDetailEnricher
import services.cinemas.common.FilmDetail
import services.events.RecordingEventBus
import models.VenueDetailRead
import services.freshness.InMemoryFreshnessStore
import services.tasks.{HandlerOutcome, Task}
import models.TaskType

import scala.concurrent.duration.DurationInt

import java.time.{Clock, Instant, ZoneOffset}
import models.FreshnessKind

/** A cut-over listing's venue page, read by page into venue_pages before any film row holds it. */
class ReadVenuePageWorkSpec extends AnyFlatSpec with Matchers {

  private val clock  = Clock.fixed(Instant.parse("2026-10-01T10:00:00Z"), ZoneOffset.UTC)
  private val Page   = "https://kinoapollo.pl/film/dune"
  private val Detail = FilmDetail(director = Seq("Denis Villeneuve"), runtimeMinutes = Some(155), releaseYear = Some(2021))

  private def taskFor(enricher: FakeDetailEnricher) =
    Task("id", TaskType.ReadVenuePage, EnrichDetailsTasks.pageDedupKey(enricher.detailGroup, Page), ReadVenuePageTasks.payload(enricher, Page), 1)

  "ReadVenuePageWork" should "read the page into venue_pages, stamp it, announce it and record it on /uptime" in {
    val enricher  = new FakeDetailEnricher(KinoApollo, "kino-apollo", Some(Detail))
    val store     = new InMemoryVenuePageStore
    val freshness = new InMemoryFreshnessStore
    val bus       = new RecordingEventBus
    val uptime    = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    val handler   = handlerOver(Map("kino-apollo" -> enricher), store, freshness, e => bus.publish(e), uptime)

    handler.handle(taskFor(enricher)) shouldBe HandlerOutcome.Done
    store.get(VenuePageKey("kino-apollo", Page)).map(_.outcome) shouldBe Some(VenuePage.Read(Detail))
    freshness.isFresh(EnrichDetailsTasks.pageRead("kino-apollo", Page), FreshnessKind.DetailEnrich, clock.instant()) shouldBe true
    bus.published should contain (VenueDetailRead("kino-apollo", Page))
    uptime.history(EnrichmentUptimeService.forCinema(KinoApollo.displayName)).map(_.successes).sum shouldBe 1
  }

  it should "record a read on /uptime at the moment the read itself took, not at the monitor's own clock" in {
    val enricher = new FakeDetailEnricher(KinoApollo, "kino-apollo", Some(Detail))
    val uptime   = new UptimeMonitor(clock = Clock.fixed(clock.instant().plusSeconds(6 * 60 * 60), ZoneOffset.UTC), sleep = _ => ())
    handlerOver(Map("kino-apollo" -> enricher), new InMemoryVenuePageStore, new InMemoryFreshnessStore, _ => (), uptime)
      .handle(taskFor(enricher)) shouldBe HandlerOutcome.Done
    uptime.history(EnrichmentUptimeService.forCinema(KinoApollo.displayName)).map(_.timestamp) shouldBe
      Seq(UptimeMonitor.bucketTimestamp(clock.millis()))
  }

  it should "leave a page that failed for now unread, and record the failure" in {
    val enricher = new FakeDetailEnricher(KinoApollo, "kino-apollo", None)
    val store    = new InMemoryVenuePageStore
    val uptime   = new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())
    handlerOver(Map("kino-apollo" -> enricher), store, new InMemoryFreshnessStore, _ => (), uptime)
      .handle(taskFor(enricher)) shouldBe HandlerOutcome.Done
    store.get(VenuePageKey("kino-apollo", Page)) shouldBe None
    uptime.history(EnrichmentUptimeService.forCinema(KinoApollo.displayName)).map(_.failures).sum shouldBe 1
  }

  // WorkerErrorLogRate counts this line: a task for a venue group nothing enriches is dropped, never done.
  it should "drop a task for a group it has no enricher for, logging it at ERROR" in {
    val enricher = new FakeDetailEnricher(KinoApollo, "kino-apollo", Some(Detail))
    val handler  = handlerOver(Map.empty, new InMemoryVenuePageStore, new InMemoryFreshnessStore, _ => (),
      new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ()))
    var outcome: HandlerOutcome = HandlerOutcome.Skipped
    val lines = _root_.tools.LogCapture.errorsThisThread(classOf[ReadVenuePageWork].getName) { outcome = handler.handle(taskFor(enricher)) }
    (outcome, lines) shouldBe (HandlerOutcome.Done, Seq(s"No detail enricher or page for task ${taskFor(enricher).dedupKey}; dropping."))
  }

  it should "ask again for a page venue_pages did not take, neither stamping it tried nor announcing it" in {
    val enricher  = new FakeDetailEnricher(KinoApollo, "kino-apollo", Some(Detail))
    val freshness = new InMemoryFreshnessStore
    val bus       = new RecordingEventBus
    val handler   = handlerOver(Map("kino-apollo" -> enricher), new _root_.tools.UnacknowledgedVenuePageWrites(new InMemoryVenuePageStore), freshness, e => bus.publish(e), new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ()))

    handler.handle(taskFor(enricher)) shouldBe a [HandlerOutcome.Reschedule]
    freshness.lastFetchedAt(EnrichDetailsTasks.pageAttempted("kino-apollo", Page)) shouldBe None
    bus.published shouldBe empty

    handler.handle(taskFor(enricher)) shouldBe HandlerOutcome.Done
    bus.published shouldBe Seq(VenueDetailRead("kino-apollo", Page))
  }

  it should "stamp the page as tried, whatever the read said — a display-only venue's listing waits for no more" in {
    val enricher  = new FakeDetailEnricher(KinoApollo, "kino-apollo", None)
    val freshness = new InMemoryFreshnessStore
    handlerOver(Map("kino-apollo" -> enricher), new InMemoryVenuePageStore, freshness, _ => (), new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ())).handle(taskFor(enricher)) shouldBe HandlerOutcome.Done
    freshness.lastFetchedAt(EnrichDetailsTasks.pageAttempted("kino-apollo", Page)) shouldBe Some(clock.instant())
  }

  /** The handler as the wiring builds it: its page reads into `store`, stamped in `freshness`, announced to `announce`
   *  and recorded on `uptime`. */
  private def handlerOver(enrichers: Map[String, services.cinemas.common.DetailEnricher], store: VenuePageStore,
                          freshness: services.freshness.FreshnessStore, announce: VenueDetailRead => Unit,
                          uptime: services.UptimeRecorder): ReadVenuePageWork = {
    val schedule = new DetailSchedule(new services.tasks.InMemoryTaskQueue, freshness, new services.tasks.DueWindow(6.hours))
    new ReadVenuePageWork(enrichers, new RecordedPageReader(new VenuePageReader(store, schedule, announce, clock), uptime), schedule, clock)
  }
}
