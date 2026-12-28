package tools

import java.time.Instant
import java.util.concurrent.ConcurrentHashMap

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import play.api.Logging
import scala.annotation.unused

/**
 * A shared, per-host rate-limit gate wrapping any `HttpFetch`.
 *
 * On an overload response, a per-request retry alone makes things WORSE under
 * concurrency: every in-flight request independently backs off and retries, then
 * re-converges into the same burst (thundering herd) and trips the limit again.
 * This decorator coordinates instead — an overload from a host sets a single
 * shared `pausedUntil` for THAT host, and every request to it parks on that gate
 * before firing, so the whole caller fleet (the ~12 concurrent TMDB callers across
 * the enrichment budget + the worker pool) stands down together and resumes once,
 * honoring the server's `Retry-After`. Per-host, so a TMDB pause never stalls
 * Filmweb / cinema fetches.
 *
 * "Overload" is 429 AND the ways a host says the same thing without it — 502/503/
 * 504 and request timeouts (see `ThrottledHttpFetch.responseTo`, which also spells
 * out what is deliberately excluded). Listening for 429 alone left hosts that never send one
 * completely unpaced.
 *
 * Wire it CLOSEST to the wire (inside the uptime telemetry, `UptimeSampling`) so its waits are
 * invisible to uptime. Only a rate limit (`HttpStatusException.isRateLimit`: a 429,
 * or a 503 carrying `Retry-After`) is RETRIED — every other status/exception
 * propagates immediately (404 is a real "not found" signal for several clients,
 * not something to retry), though the other overloads still set the gate on
 * their way out. The wait between attempts IS the gate: the next attempt parks
 * on the freshly-set `pausedUntil` — `Retry-After` (else `defaultPause`), doubled
 * per further attempt and capped at `maxPause` (see `backoff`), plus jitter.
 * Persistent rate limits past `maxAttempts` propagate the `HttpStatusException`
 * unchanged, so the resolve path still degrades to a transient miss (and the
 * staging give-up budget concludes it); each attempt also reaches the
 * `HostCircuitBreakerHttpFetch` inside, which opens on consecutive 429/5xx.
 * A rate limit must arrive TYPED: a `FallbackHttpFetch` below rethrows it
 * rather than its composite failure.
 *
 * How a caller meets the pause is `hostWait`'s ([[HostWait]], the composition root's choice for the chain): parked for it,
 * or -- past the horizon -- turned back at once with a [[CircuitOpenException]] naming `pausedUntil`, so a queue task
 * defers to that instant instead of holding a pool thread for the pause. The pause holds for every caller either way.
 *
 * The async path delegates directly — every TMDB call is synchronous
 * (`TmdbClient` uses `get`); `getAsync` is the cinema-scrape fan-out, not a
 * rate-limited path. `clock`/`hostWait`/`jitterMillis` are injectable for tests.
 */
class ThrottledHttpFetch(
  fetch:        HttpFetch,
  maxAttempts:  Int            = 4,
  defaultPause: FiniteDuration = DefaultPause,
  // The ceiling on how long a single 429 parks a host. This pause is SHARED per
  // host ("pausing all calls to it"), so it is NOT just the offending request's
  // backoff — it freezes the whole fleet's calls to that host for its duration.
  // A brief raise to 10min (to "honor" Flicks' Retry-After: 300-600s) backfired
  // badly: with the 200ms pace keeping Flicks ~99% clean, a 429 is transient noise,
  // yet each one froze ALL flicks.co.uk scraping for a full 10min, and a fresh 429
  // landed within 1-3min of every resume — so UK scraping stalled on an ~11-14min
  // cadence (ScrapeChunk task-duration pegged the 120s histogram ceiling, throughput
  // collapsed). Since obeying the long ask neither prevents the next 429 nor is
  // worth freezing everything for, cap at 60s: a real backoff that keeps the shared
  // freeze short. TMDB and other small-Retry-After hosts sit well under it, unchanged.
  maxPause:     FiniteDuration = DefaultMaxPause,
  jitterMillis: () => Long     = () => (scala.util.Random.nextDouble() * 250).toLong,
  clock:          java.time.Clock,
  hostWait:     HostWait,
  summaryInterval: FiniteDuration = DefaultSummaryInterval,
  // Where the pace-report goes. Defaults to this class's logger; injected in
  // tests so the summary can be asserted on as data instead of scraped out of
  // captured log output.
  report:       Option[String => Unit] = None,
  // The pace `PacedHttpFetch` holds each host to, quoted in the pace-report
  // (the wiring passes `PacedHttpFetch.configuredInterval(configuration.hostPace)`).
  paceFor:      String => Option[FiniteDuration] = _ => None
) extends PerHostHttpFetch(fetch) with Logging {

  private val pausedUntil = new ConcurrentHashMap[String, Instant]()

  // Per-host {requests, 429s} since that host's last summary. Individual 429s
  // are already logged below, but a raw count has no denominator — 3,000 of them
  // reads as catastrophic or negligible depending on a total the log never
  // carried. Tuning a pace empirically needs the RATE, so accumulate both and
  // emit one summary per host per `summaryInterval`.
  private val stats = new ConcurrentHashMap[String, HostCallStats]()

  /** Count one call (whether it drew a 429/503/timeout, or failed otherwise) and, once per `summaryInterval`,
   *  log that host's clean-rate. Summarising on the request path rather than from
   *  a timer keeps this decorator thread-free; a host that stops being called
   *  simply stops reporting, which is the honest signal anyway. */
  private def record(host: String, tally: ThrottledHttpFetch.CallTally): Unit = {
    val s = stats.computeIfAbsent(host, _ => new HostCallStats(clock.instant().toEpochMilli))
    // Flush the elapsed window BEFORE counting this call, so each summary covers
    // exactly its own interval and the call that trips the boundary opens the
    // next one rather than being double-counted at the edge.
    val nowMs = clock.instant().toEpochMilli
    val since = s.lastSummaryMs.get()
    if nowMs - since >= summaryInterval.toMillis && s.lastSummaryMs.compareAndSet(since, nowMs) then {
      val total = s.requests.getAndSet(0)
      val t429  = s.throttled.getAndSet(0)
      val other = s.failed.getAndSet(0)
      val clean = if total == 0 then 100.0 else 100.0 * (total - t429 - other) / total
      val pace  = paceFor(s"https://$host/")
        .map(d => s"${d.toMillis}ms").getOrElse("unpaced")
      val msg = f"pace-report $host: $total%d requests, $t429%d throttled (429/503/timeout), $other%d failed otherwise, $clean%.1f%% clean, pace=$pace"
      report.fold(logger.info(msg))(_(msg))
    }
    s.requests.incrementAndGet()
    val _ = tally match {
      case ThrottledHttpFetch.CallTally.Throttled => s.throttled.incrementAndGet()
      case ThrottledHttpFetch.CallTally.Failed    => s.failed.incrementAndGet()
      case ThrottledHttpFetch.CallTally.Clean     => 0L
    }
  }

  /** Wait out this host's gate, plus a little jitter so the fleet doesn't resume in lockstep and immediately re-trip
   *  the limit -- or, past `hostWait`'s horizon, come back at `pausedUntil` ([[HostWait]]). */
  private def awaitGate(host: String): Unit = Option(pausedUntil.get(host)).foreach { until =>
    hostWait.await(host, java.time.Duration.between(clock.instant(), until).toMillis + jitterMillis(), "the 429 gate for this host")
  }

  /** The pause after the `n`th rate-limited attempt: the server's `Retry-After` (else
   *  `defaultPause`) the first time, doubling each further attempt, never past `maxPause` —
   *  so a host still refusing after its own ask gets progressively more room, and no single
   *  call ever waits longer than `maxAttempts × maxPause`. The gate adds jitter on top. */
  private def backoff(retryAfter: Option[FiniteDuration], n: Int): FiniteDuration = {
    val base = retryAfter.getOrElse(defaultPause).toMillis
    val grown = base.toDouble * math.pow(2, (n - 1).toDouble)
    FiniteDuration(math.min(grown, maxPause.toMillis.toDouble).toLong, MILLISECONDS)
  }

  /** Stand the whole fleet down on this host for `pause`, and say so once. Never SHORTENS a pause already set: concurrent
   *  calls sit at different attempts, and one call's first 429 cutting back the longer pause another's backoff grew to
   *  would give the host no more room however long it kept refusing. */
  private def gate(host: String, pause: FiniteDuration): Unit = {
    record(host, ThrottledHttpFetch.CallTally.Throttled)
    val until = clock.instant().plusMillis(pause.toMillis)
    val _ = pausedUntil.merge(host, until, (held, asked) => if asked.isAfter(held) then asked else held)
  }

  // the gate is keyed by host alone: the url is only the breaker's to log
  protected def aroundHost[T](host: String, @unused url: String)(call: HttpFetch => T): T = {
    def attempt(n: Int): T = {
      awaitGate(host)
      try {
        val result = call(delegate)
        record(host, ThrottledHttpFetch.CallTally.Clean)
        result
      }
      catch { case NonFatal(e) => afterFailure(host, n, e); attempt(n + 1) }
    }
    attempt(1)
  }

  /** What the `n`th attempt's failure `e` does to `host` ([[ThrottledHttpFetch.responseTo]]): returns only when the
   *  call is to be tried again, after the gate it set; otherwise it rethrows `e`. */
  private def afterFailure(host: String, n: Int, e: Throwable): Unit = ThrottledHttpFetch.responseTo(HttpFailureKinds.of(e)) match {
    case ThrottledHttpFetch.Response.PauseAndRetry(code, retryAfter) =>
      val pause = backoff(retryAfter, n)
      gate(host, pause)
      if n >= maxAttempts then {
        logger.error(s"HTTP $code from $host — exhausted $maxAttempts attempts; propagating.")
        throw e
      }
      logger.warn(s"HTTP $code from $host — pausing all calls to it for ${pause.toMillis}ms " +
        s"(attempt $n/$maxAttempts, Retry-After=${retryAfter.map(d => s"${d.toMillis}ms").getOrElse("absent")}).")

    // Set the gate and PROPAGATE — unlike 429, these are not retried here.
    // A 503/timeout is a failure the caller and the circuit breaker both need
    // to see (the breaker's consecutive-failure count is what fast-fails the
    // host); the gate's only job is to keep the rest of the fleet off the host
    // in the meantime, so the calls that survive the block don't re-converge
    // into a burst the moment the breaker half-opens.
    case ThrottledHttpFetch.Response.GateAndFail =>
      gate(host, defaultPause.min(maxPause))
      logger.warn(s"${e.getMessage} — overload from $host; pausing all calls to it " +
        s"for ${defaultPause.min(maxPause).toMillis}ms.")
      throw e

    // Any other failure (a 500, a reset, a breaker's fast-fail) passes through ungated, but counts against the
    // host; a 404 is the host's answer (an id it does not know), not its failure.
    case ThrottledHttpFetch.Response.Fail =>
      record(host, ThrottledHttpFetch.CallTally.Failed)
      throw e
    case ThrottledHttpFetch.Response.Answered =>
      record(host, ThrottledHttpFetch.CallTally.Clean)
      throw e
  }

  // Async = cinema-scrape fan-out, not a rate-limited TMDB path — bypass the gate.
  override def getAsync(url: String): java.util.concurrent.CompletableFuture[String] = delegate.getAsync(url)
}

/** One host's call tally between summaries. Mutable and thread-safe by design —
 *  every paced request touches it from the worker pool. */
private final class HostCallStats(startedMs: Long) {
  val requests      = new java.util.concurrent.atomic.AtomicLong(0)
  val throttled     = new java.util.concurrent.atomic.AtomicLong(0)
  val failed        = new java.util.concurrent.atomic.AtomicLong(0)
  val lastSummaryMs = new java.util.concurrent.atomic.AtomicLong(startedMs)
}

object ThrottledHttpFetch {
  private val DefaultPause = 5.seconds
  private val DefaultMaxPause = 60.seconds
  private val DefaultSummaryInterval = 5.minutes
  /** How one call counts in its host's tally between pace reports. */
  private enum CallTally {
    case Clean, Throttled, Failed
  }
  /** What the gate does with one failed attempt. */
  enum Response {
    /** A rate limit: stand the host down for its `Retry-After` (else the default pause), then try again. */
    case PauseAndRetry(status: Int, retryAfter: Option[FiniteDuration])
    /** Another overload: stand the host down for the default pause, and fail the call. */
    case GateAndFail
    /** Anything else but the host's answer: fail the call ungated, counted against the host. */
    case Fail
    /** The host's answer (a 404): fail the call ungated, not counted against the host. */
    case Answered
  }

  /** The gate's response to a failure of `kind`. A rate limit is retried; the other overloads -- a 502/503/504 (a
   *  backend at or past capacity) and a timeout (the same message with no reply at all) -- stand the fleet down but
   *  fail. Odeon's Vista backend (2026-07-28) emitted exactly these, 6 timeouts and 3 × 503 in 2.5 minutes and zero
   *  429s, so a gate listening for 429 alone never engaged and the breaker, flapping every 60s, was the only regulator.
   *
   *  Deliberately NOT an overload: a 500, the host failing to serve THIS request (a bug, a bad parameter), where
   *  standing the fleet down would not help; and an open breaker ([[CircuitOpenException]]): this gate sits OUTSIDE
   *  the breaker, so every fast-fail -- a call that never reached the wire -- would set the gate on a host the breaker
   *  is already shielding, and inflate the throttle rate with phantom failures. A 404 is the host's answer (an id or
   *  page it does not know), not its failure; a 410 still counts as one. */
  def responseTo(kind: HttpFailureKind): Response = kind match {
    case HttpFailureKind.RateLimited(code, retryAfter)          => Response.PauseAndRetry(code, retryAfter)
    case HttpFailureKind.Overloaded(_) | HttpFailureKind.TimedOut => Response.GateAndFail
    case HttpFailureKind.NotFound                               => Response.Answered
    case _                                                      => Response.Fail
  }
}
