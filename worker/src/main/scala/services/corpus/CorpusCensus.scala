package services.corpus

import java.time.{Clock, Instant}

import scala.concurrent.duration.*
import scala.util.Try

import io.prometheus.metrics.core.metrics.Counter
import io.prometheus.metrics.model.registry.PrometheusRegistry
import models.{CacheKey, StoredMovieRecord}
import play.api.Logging
import services.movies.MovieCache
import tools.{PeriodicLoop, ThreadPools, TickRecorder, TickRun}
import scala.util.control.NonFatal

/**
 * Every `movies`-census gauge the worker exposes ([[CensusGauges]]) — `WorkerCorpusMetrics`, `WorkerSourceFilmsMetrics`,
 * `WorkerShowtimesMetrics` and `WorkerSlotFanoutMetrics`, with each city's off-season verdict beside them
 * (`WorkerCitySeasonMetrics`) — kept film by film as the worker's cache changes, never
 * by reading the corpus.
 *
 * These were a 15-minute scan of `movies` with its showtimes stitched from `screenings` and its slots from
 * `movie_slots`: on the US a pass read every film, every venue slot and every screenings row four times an hour, and
 * cost 29% of the worker's CPU at its earlier 5-minute cadence (2026-09-30). The cache already holds every film, and
 * hears of every change — a scrape landing, the identity projection's writes, another process's write through the
 * change stream, a rehydrate. So the cache notes each film it changed (`MovieCache.onResident`, a map put under the
 * film's lock), each tick derives the noted films' parts ([[FilmCensus]], held by [[CensusParts]]) — reusing every slot it
 * holds unchanged — and keeps them:
 *   - the time-free counts — the corpus subsets but `unresolved_with_showtimes` — as running sums, moved by each
 *     film's old and new part;
 *   - the rest — films served, upcoming showtimes, unresolved-yet-screening, the widest film — depend on the clock as
 *     much as on the corpus (a showtime stops being upcoming as the evening passes), so each tick counts them afresh
 *     over the parts held in memory: a few binary searches per venue slot, no read.
 *
 * The cache holds a film LEAN: each slot's showtime starts (`SourceData.showtimeStartMinutes`), not its showtimes.
 * Every gauge reads only starts, which is what a stitched film would give, but for one thing: the read model lists
 * each of a venue's showtimes ONCE, and a start cannot tell two equal showtimes from two screens showing the film at
 * the same minute. So a venue that lists one showtime twice — in one slot, or in two slots of one card — counts it
 * twice in `kinowo_worker_showtimes`. The scan this replaced counted it once.
 *
 * Honest about what it does not know, as the scan was: until the cache has read the whole corpus once (`hydrated`)
 * and every film it holds has been counted, a tick publishes NOTHING and counts the miss on
 * `kinowo_worker_corpus_census_incomplete_total` instead. A cache that only holds the films written since boot is not a
 * smaller corpus, and as a gauge value the two are indistinguishable (2026-07-27: a decode bug failed every batch and
 * the censuses published 0 while the corpus sat intact).
 */
final class CorpusCensus(
  cache:           MovieCache,
  // What the cache noted, and each film's part: the specs note a film straight into it.
  private[corpus] val parts: CensusParts[CacheKey, StoredMovieRecord],
  gauges:          CensusGauges,
  clock:           Clock,
  metrics:         CorpusCensusMetrics = CorpusCensusMetrics.noop,
  publishInterval: FiniteDuration    = CorpusCensus.DefaultPublishInterval,
  // Where each completed publish is reported (`ScheduledTickStale`): a dead census leaves its gauges flat.
  ticks:           TickRecorder      = TickRecorder.Unrecorded,
  threadPools:     ThreadPools
) extends tools.Stoppable with Logging {
  private val seeded = new java.util.concurrent.atomic.AtomicBoolean(false)

  gauges.seeded()

  // lazy: the pool is made when the census starts (or stops), never by building it (CLAUDE.md, "No IO at construction")
  private lazy val scheduler = threadPools.scheduler("corpus-census")

  private lazy val loop = PeriodicLoop.repeating("corpus-census", () => publish(), publishInterval, publishInterval, ticks, logger, scheduler)

  /** The census as the films the cache holds now give it, against the clock now. */
  def reading(): CensusReading = parts.drainedReading(clock.instant())._1

  /** Publish [[reading]] (seeding first, when the seed has not yet succeeded) — or, while the cache does not hold the
   *  whole corpus, nothing, counted as a miss. The
   *  off-season verdicts are published either way: they read no corpus. [[TickRun.Incomplete]] for a miss (its gauges
   *  keep old values), or a reading with a film it could not count. */
  def publish(): TickRun = publishAt(clock.instant())

  /** [[publish]] at `now`, the tick's one read of the clock. */
  private def publishAt(now: Instant): TickRun = {
    gauges.seasons(now)
    if !seeded.get then seedLogged()
    if !seeded.get || !cache.hydrated then {
      metrics.recordIncompleteSample()
      logger.warn("corpus-census: the cache does not hold the whole corpus yet — census gauges keep their previous " +
        "values rather than publishing a partial count as if the corpus had shrunk.")
      TickRun.Incomplete
    } else {
      val (reading, whole) = parts.drainedReading(now)
      gauges.published(reading)
      TickRun.completedWhen(whole)
    }
  }

  private def publishQuietly(): Unit = {
    val _ = Try(publish()).map(_ => ()).recover { case NonFatal(e) => logger.warn(s"corpus-census publish failed: ${e.getMessage}") }
    ()
  }

  /** Count every film the cache holds, and follow its changes from now on. */
  def seed(): Unit = {
    cache.onResident(parts.held)
    seeded.set(true)
  }

  // A seed that failed is tried again by the next publish: seeded once at start, it left the census publishing nothing
  // for the life of the process. A second registration only notes the same films again.
  private def seedLogged(): Unit = {
    val _ = Try(seed()).recover { case NonFatal(e) => logger.warn(s"corpus-census could not count the cache: ${e.getMessage}") }
    ()
  }

  /** [[seed]], then publish at once and on every
   *  [[publishInterval]]. The first count — a derivation per film, no read — runs on the census's own thread, never
   *  the boot's. */
  def start(): Unit = {
    scheduler.execute { () =>
      seedLogged()
      publishQuietly()
    }
    loop.start()
  }

  def stop(): Unit = scheduler.shutdown()
}

object CorpusCensus {
  /** Every 5 minutes: a tick reads nothing, and the clock-bound gauges move by the minute (a showtime passing). */
  val DefaultPublishInterval: FiniteDuration = 5.minutes

  val IncompleteMetricName = "kinowo_worker_corpus_census_incomplete_total"

  /** Register the shared counter every country's census increments (leading `country` label). */
  def incompleteCounter(registry: PrometheusRegistry): Counter =
    Counter.builder()
      .name(IncompleteMetricName)
      .help("Corpus census ticks that published nothing because the worker's cache did not hold the whole `movies` " +
        "corpus (no corpus read has completed since boot), by country. The census gauges (kinowo_worker_corpus_movies / " +
        "_showtimes / _movies_served / _film_widest_slots) deliberately publish NOTHING on such a tick — they hold " +
        "their last complete values — so a rising rate here is the only sign those gauges have gone stale.")
      .labelNames("country")
      .register(registry)
}
