package tools

import scala.util.control.NonFatal

import play.api.Logging

/**
 * Tries each backend in order, returning the first successful body.
 * A backend that fails is recorded at DEBUG and the chain falls through
 * to the next one; only when every backend has failed does it warn (once per
 * distinct failure of a URL, or of its HOST while a leg finds that host's circuit open —
 * see [[RepeatedFailureLog]] and `hostKey`), and
 * throw a single composite exception naming each failure — unless a leg's
 * failure is one `endsChain` names as the origin's own answer, which is
 * rethrown as-is without trying the rest.
 *
 * Used by the egress compositions (residential proxy → direct, Zyte → direct). None of the backends know about each other — each is
 * just an `HttpFetch`.
 *
 * Single-backend lists are a degenerate case: prefer just using that
 * backend directly. Empty lists are a wiring bug — throws at
 * construction so misconfigured chains don't fail silently in
 * production on the first request.
 */
class FallbackHttpFetch(
  backends:  Seq[(String, HttpFetch)],
  // Times the repeated-failure log's relog window (see RepeatedFailureLog) — the wiring's.
  stopwatch: Stopwatch,
  // Fired per backend attempt with (name, error): None on success, Some(message)
  // on failure. Lets a caller meter which leg served vs fell through — the worker
  // records the "proxy" leg's outcome to the UptimeMonitor so /uptime shows when
  // the residential proxy served vs fell back to direct. Must not throw (guarded).
  onOutcome: (String, Option[String]) => Unit = FallbackHttpFetch.NoOutcome,
  // A leg failure that is the ORIGIN's own answer, which no other leg can improve on,
  // so the chain stops there and rethrows it. Off by default: a chain whose legs are
  // different SOURCES (a recorded-fixture layer in front of a live one) must go on
  // past a leg's "not found". A chain whose legs are different ROUTES to one origin
  // (proxy → direct) passes [[FallbackHttpFetch.OriginAnswered]], or, for the residential
  // proxy, [[FallbackHttpFetch.SameOnEveryRoute]] (its 401 too).
  endsChain: Throwable => Boolean = FallbackHttpFetch.NeverEnds,
  // How the "all backends failed" warning is deduplicated: a URL failing the same way on
  // every ask is warned once (then periodically), not once per ask — see RepeatedFailureLog.
  repeats:   RepeatedFailureLog.Settings = RepeatedFailureLog.Settings()
) extends HttpFetch with Logging {
  require(backends.nonEmpty, "FallbackHttpFetch needs at least one backend")

  private val failureLog = new RepeatedFailureLog(logger, repeats, stopwatch)

  override def get(url: String): String = tryEach("get", url, _.get(url))(identity)

  // The legs' replies carry which leg answered, so a read's verdict on a body ([[noteUnexpectedContent]]) reaches that leg.
  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    answeredBy(tryEachNamed("get", url, _.getReply(url, headers))(_.body))

  override def postReply(url: String, body: String, contentType: String): HttpReply =
    answeredBy(tryEachNamed("post", url, _.postReply(url, body, contentType))(_.body))

  /** The leg that answered `reply` is told, so its own counter records it; a reply no leg is named in is nobody's. */
  override def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit =
    answeredBy match {
      case leg :: rest => backends.collectFirst { case (`leg`, backend) => backend }.foreach(_.noteUnexpectedContent(url, rest))
      case Nil         => ()
    }

  private def answeredBy(answer: (String, HttpReply)): HttpReply =
    answer._2.copy(answeredBy = answer._1 :: answer._2.answeredBy)

  // Headers must ride the chain — must NOT inherit the base default
  // (`get(url, headers) = get(url)`), which silently DROPS them. Odeon
  // authenticates its Vista ocapi with an `Authorization: Bearer`, so inheriting
  // the default sent every proxied Odeon call unauthenticated: the origin answered
  // 401, the JVM's proxy Authenticator (since replaced by preemptive credentials) surfaced that as `IOException:
  // WWW-Authenticate header missing`, the chain rolled to the direct leg, and that
  // leg 403'd on the Cloudflare block the proxy existed to clear (2026-08-29). The
  // gap was invisible until then because every other proxied source authenticates
  // with a cookie or nothing at all.
  override def get(url: String, headers: Map[String, String]): String =
    tryEach("get", url, _.get(url, headers))(identity)

  // Raw bytes through the same fallback chain — must NOT inherit the lossy base
  // default (`get(url).getBytes(UTF_8)`), which would mojibake a legacy
  // single-byte page fetched through this chain.
  override def getBytes(url: String): Array[Byte] = tryEach("getBytes", url, _.getBytes(url))(FallbackHttpFetch.asciiHead)

  override def post(url: String, body: String, contentType: String): String =
    tryEach("post", url, _.post(url, body, contentType))(identity)

  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    tryEach("post", url, _.post(url, body, contentType, headers))(identity)

  /** Each backend in turn. A 2xx whose body is a bot-protection interstitial ([[ChallengePage]])
   *  is that leg FAILING, not answering: a challenged residential exit IP is exactly what the
   *  next route (Zyte) exists to get past, and returning the interstitial skipped it, failed the
   *  read anyway, and booked the proxy leg as having served. `text` is how a body is searched. */
  private def tryEach[T](verb: String, url: String, call: HttpFetch => T)(text: T => String): T =
    tryEachNamed(verb, url, call)(text)._2

  /** [[tryEach]], with the name of the leg that answered. */
  private def tryEachNamed[T](verb: String, url: String, call: HttpFetch => T)(text: T => String): (String, T) = {
    val ask = new Ask(verb, url)
    @scala.annotation.tailrec
    def from(legs: List[(String, HttpFetch)], failed: Vector[FallbackHttpFetch.LegFailure]): (String, T) = legs match {
      case Nil => ask.allFailed(failed)
      case (name, backend) :: rest =>
        ask.leg(name, call(backend), text) match {
          case Right(answer) => ask.answered(); (name, answer)
          case Left(failure) => from(rest, failed :+ failure)
        }
    }
    from(backends.toList, Vector.empty)
  }

  /** One ask of the chain: `verb` of `url`. Every line, key and message it writes names the URL MASKED
   *  (RedactedUrl): a convergence fill asks TMDB with the real key in the query (FillCredentials), and a backend's
   *  own failure message often repeats the URL it was asked. */
  private final class Ask(verb: String, url: String) {
    private val shown = RedactedUrl(url)
    private val key   = FallbackHttpFetch.keyOf(verb, url)

    private def masked(message: String): String = Option(message).fold("null")(_.replace(url, shown))

    /** The key the "all failed" warning is told apart by: the URL's, unless a leg found its host's breaker open
     *  (`hostKey`). */
    private def incidentKey(failed: Seq[FallbackHttpFetch.LegFailure]): String =
      FallbackHttpFetch.incidentKey(verb, url, failed.map(_.failure))

    /** One leg's answer, or its failure -- unless the failure is the origin's own answer (`endsChain`), thrown as
     *  it is, the rest of the chain untried. */
    def leg[T](name: String, answer: => T, text: T => String): Either[FallbackHttpFetch.LegFailure, T] =
      try {
        val body = answer
        ChallengePage.detect(text(body)).foreach[Unit] { vendor =>
          throw new UnexpectedBodyException(url, s"a $vendor challenge page", text(body))
        }
        safeOutcome(name, None)
        Right(body)
      } catch {
        case NonFatal(t) =>
          val message = s"$name: ${t.getClass.getSimpleName}: ${masked(t.getMessage)}"
          safeOutcome(name, Some(message))
          if endsChain(t) then {
            logger.debug(s"FallbackHttpFetch $verb $shown — $message; the origin answered, not trying later backends")
            failureLog.cleared(key)
            throw t
          }
          // DEBUG, not WARN: falling through is what a fallback chain is FOR, and a
          // chain that then answers has nothing wrong with it. At warning volume the
          // convergence legs emitted thousands of nine-line misses per run — every
          // film that never resolves misses the fixture backend by construction, since
          // a 404 leaves no response to record — on runs making no network calls at
          // all. It read as a broken cache, was reported as one, and drowned the
          // warnings that meant something. The detail is kept for whoever is actually
          // diagnosing a fall-through, and every failure is still named in the warning
          // below if the chain runs out of backends.
          logger.debug(s"FallbackHttpFetch $verb $shown — $message; trying next backend")
          Left(FallbackHttpFetch.LegFailure(name, t, message))
      }

    /** A leg answered: any failure remembered for the URL, or for its host, is over. */
    def answered(): Unit = {
      failureLog.cleared(key)
      failureLog.cleared(FallbackHttpFetch.hostKey(verb, url))
    }

    /** Every leg failed (`failed`, in order): throw what the caller must see. */
    def allFailed(failed: Vector[FallbackHttpFetch.LegFailure]): Nothing = {
      val detail = s"All ${backends.size} backends failed for $verb $shown:\n  " + failed.map(_.message).mkString("\n  ")
      // A definitive "not found" from the LAST backend is an ANSWER, and it has to
      // reach the caller as one. Wrapping it in a composite `RuntimeException` hid
      // it: the composite is not an `HttpStatusException`, so `ReadOutcome.classify`
      // (keyed on the typed status) cannot see the 404 and books it as a failed read. That is fatal to a slug-probe ladder — Metacritic and Rotten
      // Tomatoes try ~20 candidates of which at most one exists, so treating the
      // first losing probe as an outage aborts the whole ladder. A convergence leg
      // measured it exactly: Metacritic 17 and RT 73 against production's 308 and
      // 354, while IMDb (keyed by id, no ladder) was untouched.
      //
      // Only the LAST backend's verdict qualifies. An earlier leg missing (no
      // fixture recorded) says nothing about the resource; the leg that actually
      // reached the upstream is the one whose answer this is.
      LegFailures.notFound(failed.map(_.failure)).foreach[Unit] { absent =>
        logger.debug(s"FallbackHttpFetch $verb $shown — every backend failed and the last says NOT FOUND; " +
                     s"propagating that rather than a composite failure")
        failureLog.cleared(key)
        throw absent
      }
      val composite = new AllBackendsFailedException(detail, failed.map(_.name).toList, failed.map(_.failure).toList)
      // NOW it is a warning: nothing answered. Logged as well as thrown because
      // callers routinely catch this to degrade gracefully, and a swallowed
      // exception is how a chain fails silently. Once per distinct failure, though: a
      // repeat of the identical failure is held back (RepeatedFailureLog); the exception
      // still carries the full detail every time.
      failureLog.failed(incidentKey(failed), detail, sameness(detail))
      // A rate limit from ANY leg is the origin telling us to slow down, and the gate outside this
      // chain (ThrottledHttpFetch) can only pause and retry on the typed status — inside the
      // composite it saw a plain RuntimeException, so TMDB's 429s through the recording's
      // direct → proxy route were never paced and ~6,000 a minute went out (record-scrape-fixtures).
      // The leg asking for the longest wait wins; every leg's failure rides along as suppressed.
      LegFailures.longestRateLimit(failed.map(_.failure)).foreach[Unit] { limit =>
        limit.addSuppressed(composite)
        throw limit
      }
      throw composite
    }
  }

  /** What a host-wide failure must share to be the same one: the detail less what changes on every ask (the
   *  URL, and the open circuit's countdown). */
  private def sameness(detail: String): String =
    FallbackHttpFetch.UrlInDetail.split(FallbackHttpFetch.Countdown.split(detail).mkString).mkString

  // A metering callback must never break the fetch it's observing.
  private def safeOutcome(name: String, error: Option[String]): Unit =
    try onOutcome(name, error) catch { case NonFatal(e) => logger.warn(s"the outcome callback for leg $name failed: ${e.getMessage}", e) }
}

/** Every leg of a [[FallbackHttpFetch]] failed. Still the `RuntimeException` callers have always caught; typed so a
 *  caller can ask WHICH legs failed — a scrape whose residential-proxy leg failed while the proxy itself is down is
 *  parked on the proxy's health, not on its own failure count (`services.tasks.ProxyParking`). */
final class AllBackendsFailedException(detail: String, val failedLegs: Seq[String], val legFailures: Seq[Throwable] = Nil)
  extends RuntimeException(detail)

object AllBackendsFailedException {

  /** The host is DOWN on every route, as far as asking again later can tell: no leg was answered (each failed on a
   *  timeout, a lost connection or a server error — [[RetryingHttpFetch.recoverable]]) and at least one found its
   *  host's breaker open. That leg's block is what the caller can wait out — the soonest to half-open — rather
   *  than count the failure against the work: it is the composite form of a bare [[CircuitOpenException]]. */
  def hostDown(error: Throwable): Option[CircuitOpenException] = composite(error).flatMap { all =>
    val open = all.legFailures.collect { case c: CircuitOpenException => c }
    if all.legFailures.forall { case _: CircuitOpenException => true; case f => RetryingHttpFetch.recoverable(f) } then
      open.minByOption(_.openForMs)
    else None
  }

  /** The composite `error` is, or carries as its cause (a client re-raising it with context). */
  private def composite(error: Throwable): Option[AllBackendsFailedException] =
    CauseChain.of(error, 8)
      .collectFirst { case all: AllBackendsFailedException => all }

  /** Did a [[FallbackHttpFetch]] somewhere in `error` — itself, its causes, or what they carry suppressed (a
   *  retrying scraper's earlier attempts, a rate limit's composite) — fail on its leg named `leg`? */
  def legFailed(error: Throwable, leg: String): Boolean = {
    val seen = java.util.Collections.newSetFromMap(new java.util.IdentityHashMap[Throwable, java.lang.Boolean]())
    def visit(t: Throwable): Boolean =
      seen.add(t) && (t match {
        case all: AllBackendsFailedException if all.failedLegs.contains(leg) => true
        case _ => Option(t.getCause).exists(visit) || t.getSuppressed.exists(visit)
      })
    Option(error).exists(visit)
  }
}

object FallbackHttpFetch {
  /** A leg that failed: its name, its failure, and the failure as the composite's detail names it. */
  private final case class LegFailure(name: String, failure: Throwable, message: String)

  val NoOutcome: (String, Option[String]) => Unit = (_, _) => ()

  val NeverEnds: Throwable => Boolean = _ => false

  /** The chain-ending policies a wiring passes as `endsChain`, named where the chain is built
   *  ([[LegFailures]] says what each one ends on). */
  val OriginAnswered: Throwable => Boolean   = LegFailures.OriginAnswered
  val SameOnEveryRoute: Throwable => Boolean = LegFailures.SameOnEveryRoute

  /** The key an ask's failure is remembered under: the verb and the URL masked ([[RedactedUrl]]). */
  private[tools] def keyOf(verb: String, url: String): String = s"$verb ${RedactedUrl(url)}"

  /** The key a failure is remembered under when a leg found the HOST's breaker open: an open circuit is the host
   *  down, not the URL, so every URL asked while it stays open is one incident. Flicks' stalls (2026-10-29..11-12)
   *  warned once per chunk URL instead -- 2,135 nine-line warnings, each naming the same open circuit. A URL without
   *  a host is its own incident. */
  private[tools] def hostKey(verb: String, url: String): String = s"$verb host ${UrlHost.of(url).getOrElse(url)}"

  /** The key the "all failed" warning is told apart by: the URL's, unless a leg found its host's breaker open. */
  private[tools] def incidentKey(verb: String, url: String, failures: Seq[Throwable]): String =
    if LegFailures.hostWide(failures) then hostKey(verb, url) else keyOf(verb, url)

  /** An open circuit's countdown in its message ([[CircuitOpenException]]): different on every fast-fail. */
  private val Countdown   = """ \(\d+ms before half-open\)""".r
  private val UrlInDetail = """https?://\S+""".r

  // The interstitials are small ASCII pages, so the head of a byte body read as single-byte
  // characters is enough to recognise one without decoding a whole listing.
  private val ChallengeSearchBytes = 64 * 1024
  private[tools] def asciiHead(bytes: Array[Byte]): String =
    new String(bytes, 0, math.min(bytes.length, ChallengeSearchBytes), java.nio.charset.StandardCharsets.ISO_8859_1)
}
