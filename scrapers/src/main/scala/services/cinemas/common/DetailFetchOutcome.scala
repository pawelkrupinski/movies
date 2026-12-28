package services.cinemas.common

import java.net.URI

import scala.util.{Failure, Success, Try}

import org.jsoup.Jsoup
import org.jsoup.nodes.Document

import tools.{AbsentReason, HttpFetch, HttpRead, ReadOutcome}

/**
 * What a per-film detail fetch actually said, as `EnrichDetailsWork` needs to
 * hear it: not just "did I get a detail" but — when I didn't — "is this worth
 * asking again soon".
 *
 * `Option[FilmDetail]` collapsed those two failures into one, and that collapse
 * was a livelock. A failed detail is deliberately NOT stamped fresh, so the
 * `DueWindow` never applies (`isDue` is unconditionally true with no stamp) and
 * `DetailReaper` re-enqueues the film on EVERY tick — once a minute, forever.
 * That is exactly right for a timeout and exactly wrong for a page the cinema
 * has taken down: the Cinema City chain row ran at ~90% failures on two films
 * whose detail pages had 404'd after their runs ended, drowning the real
 * enrichment failures on /uptime (a bucket keeps only 10 error strings).
 */
sealed trait DetailFetchOutcome derives CanEqual

object DetailFetchOutcome {

  /** The detail came back. */
  final case class Fetched(detail: FilmDetail) extends DetailFetchOutcome

  /** The fetch failed for a reason that describes RIGHT NOW — a timeout, a 5xx,
   *  a rate limit, an unparseable body. Retry on the next reaper tick. */
  case object Failed extends DetailFetchOutcome

  /** The fetch failed for a reason that describes the URL — 404/410. Asking
   *  again buys the same answer, so the caller stamps it and backs off to the
   *  normal refresh window rather than retrying every tick. */
  final case class Gone(code: Int) extends DetailFetchOutcome

  /** Classify the result of a detail fetch. `None` and a thrown transient are
   *  both [[Failed]] — the every-tick retry every client has always had; only a
   *  failure [[ReadOutcome.classify]] calls absent (a typed 404/410) that a client
   *  lets ESCAPE becomes [[Gone]].
   *  So a client that still swallows its status keeps today's behaviour exactly,
   *  and opting in is a one-line change at that client's fetch. */
  def of(attempt: Try[Option[FilmDetail]]): DetailFetchOutcome = attempt match {
    case Success(Some(detail)) => Fetched(detail)
    case Success(None)         => Failed
    case Failure(failure)      => notFoundCode(failure).fold[DetailFetchOutcome](Failed)(Gone(_))
  }

  /** Run a detail-page fetch, swallowing a TRANSIENT failure into `None` — the
   *  "stay stale and retry" every client wants — while letting a DURABLE 404/410
   *  escape so [[of]] can see it. This is how a client opts into `Gone`
   *  classification; it replaces a bare `Try(...).toOption` around the fetch. */
  def transientToNone[A](fetch: => A): Option[A] = Try(fetch) match {
    case Success(value) => Some(value)
    case Failure(failure) if notFoundCode(failure).isDefined => throw failure
    case Failure(_)     => None
  }

  /** A film's detail page read for [[DetailEnricher.fetchFilmDetail]]: `None` on a
   *  transient failure (the task stays stale and retries), a durable 404/410
   *  escaping so the film is stamped instead of retried every tick. A page that
   *  loaded is a detail even when it parses to nothing — stamped, not retried. */
  def page(http: HttpFetch, url: String): Option[String] = transientToNone(HttpRead.page(http, url))

  /** [[page]] as an HTML document whose base is `url` itself, so an `abs:` link on it resolves against the page. */
  def document(http: HttpFetch, url: String): Option[Document] = page(http, url).map(Jsoup.parse(_, url))

  /** A film page of the venue's own site, parsed: a `ref` off `hosts` (the flicks.co.uk link a listing kept from a
   *  retired source) has no detail to give, so it is an empty one rather than a request that cannot say anything.
   *  A transient failure is none (retried), a page gone for good escapes ([[page]]).
   *  `readingHost`, when given, is the one host the page is read at: the sites of a platform that print the same page for
   *  a film whichever venue's host is asked (checked 2026-12-04: Glitterfish's The Light and Parkway sites, Scott
   *  Cinemas' sites, a film the asked venue does not show included) read it there, through a cache their venues share,
   *  so a film's page is fetched once for the platform, not once a venue. */
  def ownSitePage(http: HttpFetch, ref: String, hosts: Set[String], readingHost: Option[String] = None)(parse: String => FilmDetail): Option[FilmDetail] =
    if CinemaScraper.hostsOf(ref) != hosts then Some(FilmDetail()) else page(http, readingHost.fold(ref)(atHost(ref, _))).map(parse)

  /** `url` with its host replaced by `host`: the same path and query. */
  private def atHost(url: String, host: String): String = {
    val uri = new URI(url)
    new URI(uri.getScheme, host, uri.getPath, uri.getQuery, uri.getFragment).toString
  }

  private def notFoundCode(failure: Throwable): Option[Int] = ReadOutcome.classify(failure) match {
    case Left(notFound: AbsentReason.NotFound) => Some(notFound.code)
    case _                                     => None
  }
}
