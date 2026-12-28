package services.tasks

import java.time.{Clock, Instant}

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import play.api.Logging
import services.cinemas.common.{ChunkPlan, ChunkedCinemaScraper, CinemaScraper, ListingReads, ListingStructure}

/**
 * The PLAN ("split") step of a chunked scrape, called from `ScrapeCinemaWork`
 * for a chunked cinema: enumerate the chunk keys (a nav/index fetch), start a
 * run (the per-cinema mutex in [[ChunkScrapeStore]]), and enqueue one
 * `ScrapeChunk` task per key. A day the plan's walk could not probe may hold films
 * no chunk will read: such a run is marked ([[ChunkScrapeStore.markPlanIncomplete]]).
 *
 * Failure handling matches a normal scrape: a nav-fetch throw — or a genuinely
 * empty repertoire — is published immediately as the scrape's outcome
 * ([[ChunkedListingPublisher.publishEmpty]], [[FailedChunkPlan]]) rather than starting an empty run. If a run is already
 * active for the cinema, planning is a no-op (one run at a time) — duplicate
 * `ScrapeCinema` tasks are harmless. The fan-out itself is [[ChunkFanOut]]'s.
 */
class ChunkScrapePlanner(
  chunkScrapers: Map[String, ChunkedCinemaScraper],
  store:         ChunkScrapeStore,
  fanOut:        ChunkFanOut,
  // A plan that never reaches the reduce (empty or failed) publishes and records its
  // outcome itself, so such a cinema still advances its due schedule.
  emptyPlan:     ChunkedListingPublisher,
  failedPlan:    FailedChunkPlan,
  staleAfter:    ChunkScrapePlanner.RunTimeout = ChunkScrapePlanner.RunTimeout(ChunkScrapePlanner.DefaultRunTimeout),
  clock:         Clock,
  // Told of each run this planner starts, so its abandonment deadline is armed then
  // ([[ChunkRunDeadlines.arm]]) rather than found by polling every run.
  runStarted:    (ChunkRun, Instant) => Unit = (_, _) => ()
) extends Logging {

  /** The chunked scraper for `cinema`, when it is scraped in chunks. */
  def scraper(cinema: String): Option[CinemaScraper] = chunkScrapers.get(cinema)

  /** [[plan]], for the `ScrapeCinema` handler: a plan records a failed fetch itself; what still escapes (a
   *  store write that failed) is logged and leaves the venue due for the next tick, so the queue never
   *  reschedules. A shutdown's interrupt is no fault: kept set for the task loop to stop on. */
  def planLogged(cinema: String, now: Instant): Unit =
    try { val _ = planAt(cinema, now) }
    catch {
      case _: InterruptedException =>
        Thread.currentThread().interrupt()
        logger.info(s"chunked plan for $cinema interrupted — the worker is stopping")
      case e: Exception => logger.error(s"chunked plan for $cinema threw", e)
    }

  /** Returns the number of `ScrapeChunk` tasks enqueued (0 when a run was already
   *  active, or when the plan was published directly as empty/failed). */
  def plan(cinema: String): Int = planAt(cinema, clock.instant())

  /** [[plan]] at `now`, the instant the planning task began: its staleness check, the run it starts and what it stamps. */
  def planAt(cinema: String, now: Instant): Int =
    // Bail BEFORE planChunks() when a run is already active. The store's `startRun` is
    // the real mutex, but reaching it costs a nav fetch of the venue's programme
    // page purely to discover keys we are about to throw away — and a duplicate
    // ScrapeCinema is the COMMON case, not a rare race, because a chunked venue
    // stays due for its whole run (see [[ScrapeInFlight]]). Prod 2026-07-29: ~90-110
    // such no-ops an hour on the UK worker, each paying that fetch.
    chunkScrapers.get(cinema).filterNot(_ => running(cinema, now)).fold(0)(planFrom(_, cinema, now))

  /** `scraper`'s plan fetched and acted on: a failed fetch is published as the scrape's outcome, a fetched plan goes to [[fetched]]. */
  private def planFrom(scraper: ChunkedCinemaScraper, cinema: String, now: Instant): Int =
    planned(scraper).fold(e => { failedPlan.publish(scraper, e, now); 0 }, (plan, complete) => fetched(scraper, cinema, plan, complete, now))

  /** A fresh run of `cinema` is under way. */
  private def running(cinema: String, now: Instant): Boolean = store.activeRun(cinema).exists(!_.isStale(now, staleAfter.value))

  /** The scraper's chunk plan with whether every page its walk read answered, or what its fetch threw. A stop's
   *  interrupt is no failed fetch: it goes on to [[planLogged]] or the dispatch, and the venue is not published failed. */
  private def planned(scraper: ChunkedCinemaScraper): Either[Exception, (ChunkPlan, Boolean)] =
    try { val (plan, reads) = ListingReads.during(scraper.planSchedule()); Right((plan, reads.complete)) }
    catch { case NonFatal(e: Exception) => Left(e) }

  /** A fetched plan: published as an empty repertoire when it has no keys, else a run started over them. */
  private def fetched(scraper: ChunkedCinemaScraper, cinema: String, plan: ChunkPlan, complete: Boolean, now: Instant): Int =
    if plan.keys.isEmpty then { emptyPlan.publishEmpty(scraper, plan, ListingStructure.wholeWhen(complete), now); 0 }
    else startRun(scraper, cinema, plan.keys, planComplete = complete, now)

  /** Start a run over the plan's `keys` and enqueue a chunk task for each — 0 when a run is already active. */
  private def startRun(scraper: ChunkedCinemaScraper, cinema: String, keys: Seq[String], planComplete: Boolean, now: Instant): Int = {
    store.startRun(cinema, keys, now, staleAfter.value).fold(0)(begun(scraper, cinema, keys, planComplete, now, _))
  }

  /** The run `runId` just started: marked when its plan was incomplete, its deadline armed, its chunks fanned out. */
  private def begun(scraper: ChunkedCinemaScraper, cinema: String, keys: Seq[String], planComplete: Boolean, now: Instant, runId: ChunkRunId): Int = {
    if !planComplete then store.markPlanIncomplete(cinema, runId, now)
    // Armed before the fan-out: a fan-out that throws part way leaves its run to the deadline's partial reduce, as
    // a chunk task the queue could not take does, not started with no timer until the hourly sweep.
    runStarted(ChunkRun(cinema, runId, keys, now), now)
    fanOut.enqueue(scraper, cinema, runId, keys, now)
  }
}

object ChunkScrapePlanner {

  /** How long a chunked run may go without finishing before it is abandoned and re-planned. */
  final case class RunTimeout(value: FiniteDuration) extends AnyVal

  /** A run with no fresh completion this long is considered abandoned: a new
   *  `ScrapeCinema` supersedes it, and the backstop reduces its partial data. */
  val DefaultRunTimeout: FiniteDuration = 15.minutes
}

