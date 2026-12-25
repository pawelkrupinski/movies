package services.tasks

import java.time.{Clock, Instant}
import java.util.concurrent.{ScheduledExecutorService, TimeUnit}

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.util.Try

import play.api.Logging
import services.schedule.{AlwaysClaimScheduledRunStore, OccurrenceKey, ScheduledRunStore}
import settings.ScrapeInitialDelay
import tools.{ScheduledTick, Stoppable, TickRecorder}

/**
 * Periodically enqueues a `ScrapeCinema` task for every cinema that is due under
 * the shared [[DueWindow]] — its phase-window boundary has passed since the last
 * successful scrape, or it has never been scraped. The window's period is the
 * freshness setting (`KINOWO_SCRAPE_FRESHNESS_MINUTES`, default 60min) — set per
 * country in that worker's k3s overlay, so the rate is NOT uniform across the
 * fleet: each country's value is sized so its PACED sweep fits inside it, which
 * on a chunked country with a big roster is many times PL's hour. The overlays
 * hold the live values and `WorkerScrapeCadenceConfigSpec` asserts the sweep
 * still fits each one — read them there, not from a number in this comment, which
 * is how the figures quoted here went stale before. Each cinema's boundary sits at its
 * own phase offset, spaced by what the cinema costs the queue ([[CostSpacedPhaseOffset]]),
 * so a country's scrape load spreads evenly across the period instead of all falling
 * due together and scraping in a lockstep wave. Enqueue is deduped by the queue, so a
 * cinema with a task already waiting/working isn't queued twice; the handler
 * re-checks the SAME `DueWindow` and skips only if a concurrent run already
 * refreshed it this window (never a still-due task — that churn is what [[DueWindow]] fixes).
 *
 * Instead of re-scraping every cinema back-to-back in a continuous loop, the
 * worker scrapes a cinema at most once per window, and a failed scrape
 * (which doesn't mark freshness) is naturally retried on the next reaper tick.
 *
 * When a backlog makes more cinemas due than `maxEnqueuePerTick`, the tick
 * enqueues the MOST-OVERDUE first (oldest last-scrape, never-scraped first), so a
 * credit-throttled worker draining slowly doesn't keep re-serving the head of the
 * fixed city list and starving the tail — see [[DueScrapes]]. What a tick may admit is
 * [[ScrapeAdmission]]'s, the tick's work [[ScrapeTick]]'s; this class is the schedule.
 *
 * On a multi-machine worker each tick is gated by a cluster-wide occurrence
 * claim ([[ScheduledRunStore]]) keyed by the tick's minute, so a given minute's
 * stale-cinema enqueue runs on one machine, rotating — not on every machine.
 */
class ScrapeReaper(
  // The due set (its roster and its readiness) and the tick that does the work of each wake.
  scrapes:   ScrapeReaper.Scrapes,
  timing:    ScrapeReaper.Timing = ScrapeReaper.Timing(),
  runStore: ScheduledRunStore = AlwaysClaimScheduledRunStore,
  clock:    Clock,
  // Runs the readiness wait and the ticks; a spec hands in a stepped one to cross the delays by hand.
  scheduler: ScheduledExecutorService,
  // Where the schedule is reported started; the tick's work reports each run completed ([[ScrapeTick]]).
  ticks: TickRecorder = TickRecorder.Unrecorded
) extends Stoppable with Logging {
  private val NoOffset = 0.seconds

  def start(): Unit = {
    if (scrapes.due.rosterSize == 0) logger.info("ScrapeReaper: no cinemas; not starting.")
    else {
      // Defer onto the scheduler thread so we can block it on the freshness hydrate
      // without holding up boot wiring; it then schedules the periodic ticks.
      scheduler.execute(() => ScheduledTick.logged("ScrapeReaper start", logger)(awaitReadyThenStart()))
      // Armed now, not once the freshness mirror is ready: a hydrate that never finishes is no scraping too.
      ticks.started(ScrapeTick.Name, timing.interval.value, timing.initialDelay.value)
      logger.info(s"ScrapeReaper started over ${scrapes.due.rosterSize} cinemas, first tick after freshness hydrate then ${timing.initialDelay.value.toSeconds}s, every ${timing.interval.value.toSeconds}s.")
    }
  }

  // Wait until the scrape freshness stamps are actually loaded, THEN begin the
  // periodic ticks. Readiness completes only once a hydrate SUCCEEDS (or its
  // bounded retry budget is spent — see MongoFreshnessStore.hydrateInPhases), so a
  // transient Mongo timeout no longer green-lights an empty mirror. We keep waiting
  // rather than ticking against a not-yet-hydrated mirror: ticking then would read
  // every cinema as stale and enqueue all ~300 at once — the boot storm that
  // drained the shared-CPU credit balance and slowed the next restart's hydrate,
  // storming again.
  private def awaitReadyThenStart(): Unit = {
    while (!Try(Await.ready(scrapes.due.whenReady, timing.readyTimeout.value)).isSuccess)
      logger.info("ScrapeReaper: freshness mirror still hydrating; holding scrape ticks (no cold re-scrape).")
    // The schedule records only that it started: the tick's work completes it ([[ScrapeTick]]).
    val _ = scheduler.scheduleWithFixedDelay(() => ScheduledTick.recorded(ScrapeTick.Name, timing.interval.value, logger, // cancelled by the scheduler's shutdown
      TickRecorder.completedByTheWork(ticks))(tickIfClaimed(clock.instant())), timing.initialDelay.value.toMillis, timing.interval.value.toMillis, TimeUnit.MILLISECONDS)
  }

  /** Tick only if this machine wins the current minute's occurrence claim —
   *  otherwise another machine is enqueuing this window's stale cinemas, so
   *  skip (a no-op, which completes). Returns the number enqueued (0 when the claim was lost). */
  private[tasks] def tickIfClaimed(now: Instant): Int = {
    val key = OccurrenceKey.at("scrape", now.toEpochMilli, timing.interval.value, NoOffset)
    if (runStore.claim(key)) scrapes.tick.run(now) else { scrapes.tick.skipped(now); 0 }
  }

  /** One tick's work ([[ScrapeTick]]) at the clock's instant. Package-private so tests can drive it directly — bypasses
   *  the occurrence claim; the scheduled task runs [[tickIfClaimed]] with the instant it read. */
  private[tasks] def tick(): Int = scrapes.tick.run(clock.instant())

  override def stop(): Unit = { scheduler.shutdown(); () }
}

object ScrapeReaper {
  private val DefaultTickInterval = 1.minute
  private val NoInitialDelay = 0.seconds
  private val DefaultReadyTimeout = 30.seconds
  /** What the reaper schedules: the `due` set (the roster it reaps, and when its freshness stamps are loaded) and the `tick`
   *  whose work each wake does. */
  final case class Scrapes(due: DueScrapes, tick: ScrapeTick)

  /** When the reaper wakes. `initialDelay`: a small extra spacing before the (now post-hydrate) first tick, so it doesn't land
   *  on the same instant as the cache hydrate finishing; 0 by default so the tests that drive `tick()` directly are unaffected.
   *  `readyTimeout`: how long each readiness wait blocks before logging and waiting again. We never tick against a not-ready
   *  mirror (that was the boot storm) — readiness itself now completes only once a hydrate SUCCEEDS or its bounded retry budget
   *  is spent (see MongoFreshnessStore.hydrateInPhases), so this just paces the holding log. */
  final case class Timing(interval: TickInterval = TickInterval(DefaultTickInterval), initialDelay: ScrapeInitialDelay = ScrapeInitialDelay(NoInitialDelay),
                          readyTimeout: ReadyTimeout = ReadyTimeout(DefaultReadyTimeout))


  /** How often the reaper wakes to enqueue what has come due. */
  final case class TickInterval(value: FiniteDuration) extends AnyVal
  /** How long the first tick waits for the freshness store to hydrate. */
  final case class ReadyTimeout(value: FiniteDuration) extends AnyVal
}
