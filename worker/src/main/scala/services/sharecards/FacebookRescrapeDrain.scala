package services.sharecards

import java.util.concurrent.{ScheduledExecutorService, TimeUnit}

import scala.concurrent.duration.*
import scala.util.Try

import play.api.Logging
import tools.{LogThrottle, ThreadPools}

/**
 * A country's side of draining the fleet queue, one [[tick]] every [[RescrapePacing.TickEvery]]
 * on its own daemon thread — never a task: a request waiting on the quota or on Facebook holds
 * no task-worker slot, so card renders never queue behind re-scrapes.
 *
 * Each tick expands the country's due films into their pages ([[RescrapeFilmExpansion]]), then sends
 * at most one page ([[RescrapePageSender]]).
 */
class FacebookRescrapeDrain(expansion: RescrapeFilmExpansion, sender: RescrapePageSender, country: String,
                            stopwatch: tools.Stopwatch, clock: java.time.Clock,
                            // Where each completed tick is reported (`ScheduledTickStale`).
                            ticks: tools.TickRecorder = tools.TickRecorder.Unrecorded,
                            threadPools: tools.ThreadPools) extends tools.Stoppable with Logging {
  private val FailureLogInterval = 10.minutes
  import RescrapePacing.TickEvery

  /** One drain tick: [[tools.TickRun.Incomplete]] when a film's pages could not be read (that film deferred or dropped,
   *  logged) — a drain whose reads fail every tick must go stale. Facebook's own answers (refused, rate-limited) are its
   *  word on a page, and the holds they bring are waits: they complete. */
  def tick(now: java.time.Instant): tools.TickRun = {
    val expanded = expansion.expandDue(now)
    sender.sendDue(now)
    expanded
  }

  // One tick at a time on one thread; a failed tick (the fleet database unreachable) is logged
  // at most once per ten minutes and the next tick tries again.
  private val failures = new LogThrottle(FailureLogInterval.toNanos, stopwatch)
  // The running schedule, if any: claimed by compare-and-set, so two starts never both schedule.
  private val scheduler = new java.util.concurrent.atomic.AtomicReference[Option[ScheduledExecutorService]](None)

  def start(): Unit = if (scheduler.get().isEmpty) startScheduler()

  /** Makes the schedule's thread and claims it; the loser of a race for the claim ends its own. */
  private def startScheduler(): Unit = {
    val s = threadPools.scheduler(s"facebook-rescrapes-$country")
    if (scheduler.compareAndSet(None, Some(s))) schedule(s) else { val _ = s.shutdownNow() }   // else another start won
  }

  private def schedule(s: ScheduledExecutorService): Unit = {
    ticks.started("facebook-rescrape-drain", TickEvery, TickEvery)
    s.scheduleWithFixedDelay(() => runAt(clock.instant()), TickEvery.toMillis, TickEvery.toMillis, TimeUnit.MILLISECONDS)
    ()
  }

  /** One scheduled tick at `now`, the tick's one read: its claims, pages and slot are judged by it, and its completion is stamped with it. */
  private def runAt(now: java.time.Instant): Unit = Try(tick(now)).fold(reportFailure, settled(_, now))

  private def settled(run: tools.TickRun, now: java.time.Instant): Unit = run match {
    case tools.TickRun.Completed  => ticks.completed("facebook-rescrape-drain", TickEvery, now)
    case tools.TickRun.Incomplete => ()   // a film's pages unreadable: logged by the tick
  }

  private def reportFailure(e: Throwable): Unit = failures.admit().foreach(suppressed => logger.warn(
    s"share card: re-scrape drain failed (${e.getClass.getSimpleName}: ${e.getMessage}); $suppressed more since the last report"))

  def stop(): Unit = scheduler.getAndSet(None).foreach(_.shutdownNow())
}
