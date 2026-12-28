package services

import tools.{HttpFailureKind, HttpFailureKinds, HttpTelemetry, Stopwatch, UrlHost}

/**
 *  Feeds every call's outcome to the `UptimeMonitor` ([[tools.HttpTelemetry]]'s uptime sink), keyed by a service name
 *  derived from the request host (see `classify`), each success with the time it took on `stopwatch`. Wired OUTERMOST, so the paces' and the gate's waits don't skew
 *  uptime, and a breaker's fast-fail still shows as the real unavailability.
 *
 *  `cinemaHosts` is the set of hosts that belong to a cinema scrape. They're
 *  SUPPRESSED here (recorded as `None`) because `UptimeRecordingScraper` already
 *  tracks each cinema's health under its `displayName`; a second per-host row
 *  would be a duplicate cluttering the uptime page's "Other" bucket. It's
 *  passed BY-NAME and memoised: the worker derives it from
 *  `CinemaScraperCatalog.scrapeHosts`, but the catalog itself fetches through
 *  this very sink's decorator, so eager evaluation would be a constructor
 *  cycle. The thunk is forced once, on the first `classify` call — long after
 *  the wiring graph is built. Defaults to empty (the web wiring scrapes no
 *  cinemas, so it has nothing to suppress).
 */
final class UptimeSampling(monitor: UptimeRecorder, stopwatch: Stopwatch, cinemaHosts: => Set[String] = Set.empty)
    extends HttpTelemetry.Sink {

  private val enrichmentNames: Map[String, String] = Map(
    "api.themoviedb.org"        -> "TMDB",
    "caching.graphql.imdb.com"  -> "IMDb",
    "v3.sg.media-imdb.com"      -> "IMDb",
    "www.filmweb.pl"            -> "Filmweb",
    "filmweb.pl"                -> "Filmweb",
    "www.metacritic.com"        -> "Metacritic",
    "metacritic.com"            -> "Metacritic",
    "www.rottentomatoes.com"    -> "Rotten Tomatoes",
    "rottentomatoes.com"        -> "Rotten Tomatoes"
  )

  /** Force the by-name `cinemaHosts` exactly once, then reuse — building the
   *  catalog graph is not free, and `classify` runs per request. */
  private lazy val suppressedHosts: Set[String] = cinemaHosts

  /** The uptime row a call to `url` counts toward; none for a suppressed cinema host or a URL naming no host. */
  def classify(url: String): Option[String] =
    // Enrichment FIRST: a host can be both an enrichment source and a scrape
    // source (filmweb.pl is scraped by FilmwebShowtimesClient and read for
    // ratings), and its enrichment health is what the uptime page wants — so
    // a named enrichment row wins over cinema-host suppression.
    UrlHost.of(url).flatMap(host => enrichmentNames.get(host).orElse(Option.unless(suppressedHosts.contains(host))(host)))

  def watch(url: String): Option[HttpTelemetry.Request] =
    classify(url).map[HttpTelemetry.Request] { service =>
      val started = stopwatch.start()
      failure => record(service, started.millis, failure)
    }

  /** A note about a reply is no call: it passes on to the fetch below. */
  def noteUnexpectedContent(url: String): Boolean = false

  private def record(service: String, millis: Long, failure: Option[Throwable]): Unit =
    UptimeSampling.sampled(millis, failure).foreach(_.fold(monitor.recordFailure(service, _), monitor.recordSuccess(service, _)))
}

object UptimeSampling {
  /** What one finished call says about its service's uptime. */
  enum Sample {
    /** Nothing: its caller abandoned it before the service answered, or it died of a fatal error. */
    case Unsampled
    /** The service failed it. */
    case Down
    /** The service answered (a reply, or a 404 that reached the server). */
    case Up
  }

  /** The sample of a call that ended `millis` after it was sent, with `failure` or a reply: none ([[Sample.Unsampled]]),
   *  a failure's description (Left) when it is down, else its time (Right). */
  def sampled(millis: Long, failure: Option[Throwable]): Option[Either[String, Long]] =
    failure.fold(Sample.Up)(sampleOf) match {
      case Sample.Unsampled => None
      case Sample.Down      => failure.map(e => Left(describe(e)))
      case Sample.Up        => Some(Right(millis))
    }

  /** The uptime sample of a call that failed with `failure`: an `Error` (no exception) is none, else by its kind. */
  def sampleOf(failure: Throwable): Sample = failure match {
    case exception: Exception => sampleOf(HttpFailureKinds.of(exception))
    case _                    => Sample.Unsampled
  }

  /** The uptime sample of a call that failed with `kind`. Down is a transport or connection error (DNS, refused, a
   *  socket or request timeout, an open breaker, a replayed fixture's miss), a 5xx, OR a soft-block / throttle (403,
   *  429). A 404 -- and any other 4xx -- is up: several enrichment callers (Metacritic's slug probe, Rotten Tomatoes'
   *  URL probe) use 404 as a legitimate "this doesn't exist" signal, and the call DID reach the server. Counting
   *  403/429 is what makes a Cloudflare / datacenter-IP soft-block VISIBLE on /uptime instead of silently recording as
   *  a success (which hid the Filmweb-block class of outage). An untyped runtime failure reading `HTTP 5xx|403|429 ...`
   *  counts as its status would. */
  def sampleOf(kind: HttpFailureKind): Sample = kind match {
    case HttpFailureKind.CallerCancelled                                                   => Sample.Unsampled
    case HttpFailureKind.RateLimited(_, _) | HttpFailureKind.Overloaded(_) | HttpFailureKind.ServerError(_) |
         HttpFailureKind.Blocked                                                           => Sample.Down
    case HttpFailureKind.TimedOut | HttpFailureKind.ConnectionFailed | HttpFailureKind.CircuitOpen |
         HttpFailureKind.ReplayMiss                                                        => Sample.Down
    case HttpFailureKind.ProviderRefused(_, statusInMessage)                               => untyped(statusInMessage)
    case HttpFailureKind.Unclassified(statusInMessage)                                     => untyped(statusInMessage)
    case _                                                                                 => Sample.Up
  }

  private def untyped(statusInMessage: Option[Int]): Sample =
    if statusInMessage.exists(code => (code >= 500 && code < 600) || code == 403 || code == 429) then Sample.Down else Sample.Up

  /** A failure as the uptime page shows it: its type and message, bounded. */
  private def describe(e: Throwable): String = {
    val name    = e.getClass.getSimpleName
    val message = Option(e.getMessage).getOrElse("")
    s"$name: $message".take(200)
  }
}
