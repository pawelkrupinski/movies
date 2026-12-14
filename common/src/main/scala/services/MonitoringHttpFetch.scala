package services

import java.util.concurrent.CompletableFuture

import tools.{ForwardingHttpFetch, HttpFailureKind, HttpFailureKinds, HttpFetch, Stopwatch, UrlHost}

/**
 *  Wraps an `HttpFetch` to feed every call's outcome to the `UptimeMonitor`,
 *  keyed by a service name derived from the request host (see `classify`).
 *
 *  `cinemaHosts` is the set of hosts that belong to a cinema scrape. They're
 *  SUPPRESSED here (recorded as `None`) because `UptimeRecordingScraper` already
 *  tracks each cinema's health under its `displayName`; a second per-host row
 *  would be a duplicate cluttering the uptime page's "Other" bucket. It's
 *  passed BY-NAME and memoised: the worker derives it from
 *  `CinemaScraperCatalog.scrapeHosts`, but the catalog itself fetches through
 *  this very `MonitoringHttpFetch`, so eager evaluation would be a constructor
 *  cycle. The thunk is forced once, on the first `classify` call — long after
 *  the wiring graph is built. Defaults to empty (the web wiring scrapes no
 *  cinemas, so it has nothing to suppress).
 */
class MonitoringHttpFetch(
  delegate: HttpFetch,
  monitor: UptimeRecorder,
  cinemaHosts: => Set[String] = Set.empty
) extends ForwardingHttpFetch {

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

  /** True when an exception means the call FAILED for uptime purposes ([[MonitoringHttpFetch.sampleOf]]). */
  def isFailure(e: Throwable): Boolean = MonitoringHttpFetch.sampleOf(HttpFailureKinds.of(e)) == MonitoringHttpFetch.Sample.Down

  private def errorDescription(e: Throwable): String = {
    val name = e.getClass.getSimpleName
    val message  = Option(e.getMessage).getOrElse("")
    s"$name: $message".take(200)
  }

  protected def next(url: String): HttpFetch = delegate
  protected def around[T](url: String)(call: HttpFetch => T): T =
    classify(url).fold(call(delegate)) { service =>
      val started = Stopwatch.start()
      val result  = try Right(call(delegate)) catch { case e: Exception => Left(e) }
      record(service, started.millis, result.left.toOption)
      result.fold(throw _, identity)
    }

  override def getAsync(url: String): CompletableFuture[String] =
    classify(url).fold(delegate.getAsync(url)) { service =>
      val started = Stopwatch.start()
      delegate.getAsync(url).whenComplete((_, exception) => record(service, started.millis, Option(exception).map(unwrap)))
    }

  /** One finished call's sample, `millis` after it started: a call abandoned by its caller before the service
   *  answered is none (neither up nor down); a [[isFailure]] is down; anything else -- a reply, or a 404 that
   *  reached the server -- is up. */
  private def record(service: String, millis: Long, failure: Option[Throwable]): Unit =
    sampleOf(millis, failure).foreach(_.fold(monitor.recordFailure(service, _), monitor.recordSuccess(service, _)))

  /** The sample of a call that finished `millis` after it started: none when its caller abandoned it, a failure's
   *  description (Left) when it is down, else its time (Right). */
  private def sampleOf(millis: Long, failure: Option[Throwable]): Option[Either[String, Long]] =
    failure.fold(MonitoringHttpFetch.Sample.Up)(e => MonitoringHttpFetch.sampleOf(HttpFailureKinds.of(e))) match {
      case MonitoringHttpFetch.Sample.Unsampled => None
      case MonitoringHttpFetch.Sample.Down => failure.map(e => Left(errorDescription(e)))
      case MonitoringHttpFetch.Sample.Up   => Some(Right(millis))
    }

  private def unwrap(exception: Throwable): Throwable = exception match {
    case ce: java.util.concurrent.CompletionException => Option(ce.getCause).getOrElse(ce)
    case other => other
  }
}

object MonitoringHttpFetch {
  /** What one finished call says about its service's uptime. */
  enum Sample {
    /** Nothing: its caller abandoned it before the service answered. */
    case Unsampled
    /** The service failed it. */
    case Down
    /** The service answered (a reply, or a 404 that reached the server). */
    case Up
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
    if (statusInMessage.exists(code => (code >= 500 && code < 600) || code == 403 || code == 429)) Sample.Down else Sample.Up
}
