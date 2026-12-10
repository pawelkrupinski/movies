package tools

import java.util.concurrent.{Callable, ExecutorService, ExecutionException, TimeUnit, TimeoutException, Future as JavaFuture}

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}
import scala.jdk.CollectionConverters.*

import play.api.Logging

/** Parallel detail-page fetch, each fetch bounded by `timeout`.
 *
 *  The cinema clients share the same shape: spin up a bounded virtual-thread
 *  EC, map each URL to a `Future(url -> fetchOne(url))`, `Future.sequence`,
 *  `Await.result`, shutdown. Before this extraction none of them logged
 *  progress, so a timeout surfaced in Sentry as a bare `TimeoutException`
 *  with no indication of how many URLs were involved or which ones hung.
 *
 *  Adds:
 *    - DEBUG log at the start with batch size
 *    - A PER-FETCH timeout: a fetch that overruns loses only its own key
 *    - WARN log naming how many of the batch timed out, and which URLs
 *    - DEBUG log on success with elapsed time */
object ParallelDetailFetch extends Logging {

  /** `maxConcurrent` caps how many detail pages fetch at once within this one
   *  call (default 2). Each call still gets its OWN pool — it must not share
   *  the scrape/enrichment budget, since the caller `Await`s on these futures
   *  while itself holding a scrape permit (sharing would self-deadlock). The
   *  cap stops a single cinema with 30+ films from spinning up 30+ parsing
   *  threads at once and spiking the (single) vCPU on a cold-start scrape.
   *
   *  `timeout` bounds EACH fetch from the moment it starts (not the batch: a
   *  fetch queued behind the cap is not charged for the wait). A fetch that
   *  overruns is interrupted and its key is simply absent from the result —
   *  the rest of the batch returns. This used to be a batch deadline, then no
   *  deadline at all on the reasoning that the HTTP layer bounds every request;
   *  a fetch that hung past that bound then held the whole batch, and with it
   *  the scrape permit the caller was sitting on.
   *
   *  The `fetch` function MUST swallow its own failures and return a default
   *  (e.g. `Try(http.get(url)).toOption.map(parse).getOrElse(empty)`): a
   *  `fetch` that throws fails the whole `Future.sequence`, so one dead detail
   *  page would lose the entire batch instead of just that page. */
  def apply[T](
    label:         String,
    urls:          Seq[String],
    timeout:       FiniteDuration,
    maxConcurrent: Int = 2
  )(fetch: String => T): Map[String, T] =
    keyed(label, urls, timeout, maxConcurrent)(identity)(fetch)

  /** Like [[apply]] but keyed by a caller domain key `K` (film id, slug, date)
   *  rather than the URL. Each key maps to exactly one URL via `urlOf`; the
   *  result is keyed back by `K`, so call sites that group showings by id/slug
   *  don't have to round-trip through the URL. Keys are de-duplicated before
   *  fetching, so a key that appears twice is fetched once. */
  def keyed[K, T](
    label:         String,
    keys:          Seq[K],
    timeout:       FiniteDuration,
    maxConcurrent: Int = 2
  )(urlOf: K => String)(fetch: String => T): Map[K, T] =
    timed(Batch(label, timeout, maxConcurrent, FetchClock.System), keys)(urlOf)(fetch)

  /** What one batch is run with: its log label, the per-fetch `timeout`, the concurrency cap and the clock the timeout
   *  is read from (tests replace it to run the timeout on virtual time). */
  private[tools] final case class Batch(label: String, timeout: FiniteDuration, maxConcurrent: Int, clock: FetchClock)

  /** [[keyed]] on `batch`'s clock. */
  private[tools] def timed[K, T](batch: Batch, keys: Seq[K])(urlOf: K => String)(fetch: String => T): Map[K, T] = {
    val distinct = keys.distinct
    if (distinct.isEmpty) Map.empty else drain(batch, distinct)(urlOf)(fetch)
  }

  private def drain[K, T](batch: Batch, distinct: Seq[K])(urlOf: K => String)(fetch: String => T): Map[K, T] = {
    val Batch(label, timeout, maxConcurrent, clock) = batch
    logger.debug(s"$label: fetching ${distinct.size} detail pages (≤$maxConcurrent at once)")
    val executionContext = DaemonExecutors.boundedEC(label, maxConcurrent)
    // The fetch itself runs on a second, uncapped virtual thread so the capped
    // slot can time it out and move on; an overrunning fetch is interrupted and
    // its (daemon) thread abandoned.
    val fetchThreads = DaemonExecutors.virtualThreadExecutor(s"$label-fetch")
    val t0 = clock.nowMillis()
    val timedOut = java.util.concurrent.ConcurrentHashMap.newKeySet[String]()
    try {
      val futures = distinct.map { key =>
        val url = urlOf(key)
        Future(boundedFetch(key, url, batch, fetchThreads, timedOut)(fetch))(using executionContext)
      }
      // Every fetch is bounded by `timeout` from its own start, so the batch
      // settles within ceil(n / maxConcurrent) × timeout — no batch deadline needed.
      val result = Await.result(Future.sequence(futures)(using implicitly, executionContext), Duration.Inf).flatten.toMap
      report(label, result.size, distinct.size, timeout, clock.nowMillis() - t0, timedOut.asScala.toSeq)
      result
    } finally { executionContext.shutdown(); fetchThreads.shutdown() }
  }

  /** One fetch on its own thread, within `timeout` of ITS start (not the batch's); an overrun is cancelled and its
   *  `url` recorded in `timedOut`, its key absent from the answer. */
  private def boundedFetch[K, T](key: K, url: String, batch: Batch, fetchThreads: ExecutorService,
                                 timedOut: java.util.Set[String])(fetch: String => T): Option[(K, T)] = {
    val clock    = batch.clock
    val deadline = clock.nowMillis() + batch.timeout.toMillis
    val attempt  = fetchThreads.submit((() => fetch(url)): Callable[T])
    val answered = clock.await(attempt, deadline).map(key -> _)
    if (answered.isEmpty) { attempt.cancel(true); timedOut.add(url) }
    answered
  }

  private def report(label: String, fetched: Int, asked: Int, timeout: FiniteDuration, elapsedMillis: Long,
                     timedOut: Seq[String]): Unit =
    if (timedOut.isEmpty) logger.debug(s"$label: fetched $fetched detail pages in ${elapsedMillis}ms")
    else logger.warn(s"$label: ${timedOut.size}/$asked detail pages timed out after $timeout (${elapsedMillis}ms total): ${timedOut.mkString(", ")}")
}

/** Where [[ParallelDetailFetch]] reads the time and waits out a fetch's budget.
 *
 *  Not threaded from the wiring: the one in production is a timeout primitive whose reading must be the
 *  real monotonic time the blocking `get` waits on — a stepped stopwatch would desynchronise the two, so
 *  a spec replaces BOTH through [[ParallelDetailFetch.timed]] — and the catalog that reaches every
 *  client calling it is the diagnostic door the identity tools compile into older refs (see
 *  `CinemaEgress.diagnostic`). Monotonic, never the wall clock: an NTP step must not cut a fetch short. */
private[tools] trait FetchClock {
  def nowMillis(): Long
  /** `attempt`'s result, or `None` if it is not done by `deadlineMillis`; a failure of the fetch is rethrown as itself. */
  def await[T](attempt: JavaFuture[T], deadlineMillis: Long): Option[T]
}

private[tools] object FetchClock {
  val System: FetchClock = new FetchClock {
    def nowMillis(): Long = Stopwatch.System.nanoTime() / 1_000_000L
    def await[T](attempt: JavaFuture[T], deadlineMillis: Long): Option[T] =
      settled(attempt.get(math.max(0L, deadlineMillis - nowMillis()), TimeUnit.MILLISECONDS))
  }

  /** What a bounded wait on a fetch means, the one rule every clock shares: a result, no result in time (`None`), or
   *  the fetch's own failure, unwrapped. */
  def settled[T](wait: => T): Option[T] =
    try Some(wait)
    catch {
      case _: TimeoutException   => None
      case e: ExecutionException => throw e.getCause
    }
}
