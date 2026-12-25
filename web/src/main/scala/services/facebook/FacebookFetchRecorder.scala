package services.facebook

import java.time.{Clock, Instant}
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try

import play.api.Logging
import tools.{ThreadPools, LogThrottle, ScheduledTick, TickRecorder, TickRun}

/**
 * Records each film page Facebook's crawler fetches into [[FacebookFetches]] — the pages
 * Facebook holds a preview of, and so the only ones the worker's re-scrapes ask for.
 *
 * A fetch only joins a batch on the request thread; the batch is written every [[FacebookFetchRecorder.FlushEvery]]
 * on a thread of its own, one upsert per page however often Facebook fetched it (it fetched each
 * film page ~7.5 times in a fortnight), and holds at most [[FacebookFetchRecorder.MaxPending]] pages so a crawl of
 * every page cannot grow the heap between writes. A batch the store refuses is dropped and logged:
 * losing a fetch only means that page's next card change is not re-scraped.
 */
final class FacebookFetchRecorder(store: FacebookFetches, clock: Clock, stopwatch: tools.Stopwatch,
                                  // Where each completed flush is reported (`ScheduledTickStale`).
                                  ticks: TickRecorder = TickRecorder.Unrecorded,
                                  threadPools: ThreadPools) extends tools.Stoppable with Logging {
  private val FailureLogInterval = 10.minutes
  import FacebookFetchRecorder.*

  private val pending  = new ConcurrentHashMap[String, Instant]()
  private val failures = new LogThrottle(FailureLogInterval.toNanos, stopwatch)

  // lazy: the pool is made when the recorder starts (or stops), never by building it (CLAUDE.md, "No IO at construction")
  private lazy val scheduler = threadPools.scheduler("facebook-fetches")

  /** Begins writing the batch every [[FlushEvery]]; a fetch served before it only joins the batch. */
  def start(): Unit = {
    ticks.started("facebook-fetch-flush", FlushEvery, FlushEvery)
    scheduler.scheduleWithFixedDelay(() => ScheduledTick.recorded("facebook-fetch-flush", FlushEvery, logger, ticks)(flush()),
      FlushEvery.toMillis, FlushEvery.toMillis, TimeUnit.MILLISECONDS)
    ()
  }

  /** A film page served at `url` to a client naming itself `userAgent`: joins the batch when that
   *  is Facebook's crawler. */
  def served(userAgent: Option[String], url: String): Unit = { if (joinsBatch(userAgent, url)) { val _ = pending.put(url, clock.instant()) } }

  /** Whether a fetch of `url` by `userAgent` is Facebook's, and the batch has room for it (or already holds the page). */
  private def joinsBatch(userAgent: Option[String], url: String): Boolean =
    userAgent.exists(FacebookFetches.isFacebookCrawler) && (pending.size < MaxPending || pending.containsKey(url))

  /** Write the batch held so far: [[TickRun.Incomplete]] when the write failed (logged, throttled). */
  def flush(): TickRun = {
    val batch = pending.asScala.toMap
    batch.foreach { case (url, at) => pending.remove(url, at) }
    val written = Try(store.record(batch))
    written.failed.foreach { e =>
      failures.admit().foreach(suppressed => logger.warn(
        s"facebook fetches: ${batch.size} not recorded (${e.getClass.getSimpleName}: ${e.getMessage}); $suppressed more failures since the last report"))
    }
    TickRun.completedWhen(written.isSuccess)
  }

  def stop(): Unit = {
    scheduler.shutdownNow()
    val _ = flush() // the last batch: a failure logs itself
  }
}

object FacebookFetchRecorder {
  /** How often the batch is written. */
  val FlushEvery: FiniteDuration = 30.seconds
  /** The most pages a batch holds between writes. */
  val MaxPending: Int = 2000
}
