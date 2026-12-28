package tools

import models.ImdbId
import scala.util.control.NonFatal

/**
 * The enrichment fetch the country convergence specs run on: an [[HttpFetch]]
 * that answers from the country's [[EnrichmentCache]] first and only then reaches
 * the live service, remembering whatever came back — INCLUDING the failure.
 *
 * Why the convergence suite needs one at all. The suite's whole claim is that the
 * pipeline reaches a fixpoint: settle twice, tick twice, and nothing moves. Every
 * enrichment field was excluded from that claim by running the whole replay on a
 * fetch that refused every call, because a live lookup answers on its own schedule and a
 * corpus whose ratings shifted between pass 1 and pass 2 would fail the fixpoint
 * for a reason that has nothing to do with the pipeline. A cache removes exactly
 * that objection: the first pass fills it, every later pass replays it
 * byte-for-byte, and the enrichment fields become as deterministic as the scraped
 * ones — so they can join the equality check instead of sitting it out as `None`.
 *
 * Failures are cached for the same reason successes are, and it matters more. A
 * country corpus is full of titles TMDB will never match and slugs Metacritic
 * doesn't have; if only successes were remembered, every pass would re-ask the
 * live service for every one of those misses — the slowest part of the sweep and
 * the part whose answer is least stable. A remembered 404 is a remembered verdict.
 * The one failure NOT remembered is a [[CircuitOpenException]]: the request was never
 * sent, so there is nothing the host said to hold a later pass to. Nor is a REFUSED KEY (an
 * HTTP 401, however a fallback chain wrapped it): it is the credential's state that day, not the
 * host's verdict on the URL. Main convergence run 2912's gap fill met OMDb's spent daily quota,
 * remembered a 401 for every OMDb gap, and the hermetic suite replayed them: OMDbClient counted
 * five refusals, paused for 30 minutes, every IMDb-id lookup retried into the pause, and Germany's
 * three rows sat out their 30-minute ceilings unconverged. Unremembered, the gap stays a gap — named
 * by the hermetic run, filled by the next fill whose key works — and one remembered before this is
 * read as a miss.
 *
 * A cached failure is REVIVED, not merely reported: an [[HttpStatusException]]
 * comes back as an `HttpStatusException` carrying its original status, because
 * callers branch on the code (a 404 is a permanent miss, a 5xx is worth a retry)
 * and a replay that flattened them into one exception type would make pass 2
 * behave differently from pass 1 — the precise thing this exists to prevent.
 *
 * Keys are [[RedactedUrl]]-masked, so the credential TMDB and OMDb put in the
 * query string never reaches the collection. Masking replaces only the VALUE and
 * preserves the URL's shape, so two genuinely different requests stay two
 * different keys.
 */
class CachingEnrichmentFetch(cache: EnrichmentCache, underlying: HttpFetch,
                             replayedFailure: CachingEnrichmentFetch.Replayed => Unit = _ => ()) extends ForwardingHttpFetch {

  // Every member this does not cache reaches the underlying fetch as asked, whole: a contract member is never dropped.
  protected def next(url: String): HttpFetch = underlying
  protected def around[T](url: String)(call: HttpFetch => T): T = call(underlying)

  override def get(url: String): String =
    cached(CachingEnrichmentFetch.keyOf("GET", url), "GET", url, "GET")(
      CachingEnrichmentFetch.asBody)(CachedResponse.Body(_))(underlying.get(url))

  // Every enrichment client sends a constant header set (a user agent, or the
  // TMDB v4 bearer that is an alternative spelling of the api_key already in the
  // key), so headers don't discriminate between two responses. Same key as the
  // bare form, exactly as `MongoCachingDetailFetch` treats its detail pages.
  override def get(url: String, headers: Map[String, String]): String =
    cached(CachingEnrichmentFetch.keyOf("GET", url), "GET", url, "GET", withHeaders = MissingFixtures.carriesOwnHeaders(url, headers))(
      CachingEnrichmentFetch.asBody)(CachedResponse.Body(_))(underlying.get(url, headers))

  // A reply keeps its content type and final URL. Header-less, it is filed as a recording has always filed it -- under
  // the BYTES key, which is what the recorder's raw-byte read of a page (Metacritic, Rotten Tomatoes) left; with
  // headers, under the GET key `get(url, headers)` uses.
  override def getReply(url: String, headers: Map[String, String]): HttpReply =
    if headers.isEmpty then
      cached(CachingEnrichmentFetch.keyOf("BYTES", url), "GET", url, "BYTES")(
        { case bytes: CachedResponse.Bytes => bytes.reply })(CachedResponse.bytesOfReply)(underlying.getReply(url, headers))
    else
      cached(CachingEnrichmentFetch.keyOf("GET", url), "GET", url, "GET", withHeaders = MissingFixtures.carriesOwnHeaders(url, headers))(
        CachingEnrichmentFetch.asReply)(CachingEnrichmentFetch.bodyOfReply)(underlying.getReply(url, headers))

  // Cached as base64 rather than left to the inherited default, which re-encodes
  // the String form as UTF-8 and mojibakes any legacy single-byte page (see the
  // warning on `HttpFetch.getBytes`). Kept on its own key so a body and its bytes
  // can never be served for one another.
  override def getBytes(url: String): Array[Byte] =
    cached(CachingEnrichmentFetch.keyOf("BYTES", url), "GET", url, "BYTES")(
      { case CachedResponse.Bytes(base64, _, _) => java.util.Base64.getDecoder.decode(base64) })(
      bytes => CachedResponse.Bytes(java.util.Base64.getEncoder.encodeToString(bytes)))(
      underlying.getBytes(url))

  // POST is the IMDb GraphQL rating query, whose whole request lives in the body —
  // so the body is part of the key, or every film would share one cached answer.
  override def post(url: String, body: String, contentType: String): String =
    cached(CachingEnrichmentFetch.keyOf("POST", url, Some(body)), "POST", url, "POST", Some(body -> contentType))(
      CachingEnrichmentFetch.asBody)(CachedResponse.Body(_))(underlying.post(url, body, contentType))

  override def postReply(url: String, body: String, contentType: String): HttpReply =
    cached(CachingEnrichmentFetch.keyOf("POST", url, Some(body)), "POST", url, "POST", Some(body -> contentType))(
      CachingEnrichmentFetch.asReply)(CachingEnrichmentFetch.bodyOfReply)(underlying.postReply(url, body, contentType))

  // A POST sent with headers is a request of its own, filed apart from the header-less one of the same URL and body: the
  // key names the headers (their NAMES: a value may be a credential, and a client's header set is constant). Header-less
  // is the three-argument POST, key and all.
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    if headers.isEmpty then post(url, body, contentType)
    else
      cached(CachingEnrichmentFetch.keyOf("POST", url, Some(body), clients.tools.FixtureTree.headerNames(headers)), "POST", url, "POST",
        Some(body -> contentType), withHeaders = true)(
        CachingEnrichmentFetch.asBody)(CachedResponse.Body(_))(underlying.post(url, body, contentType, headers))

  /**
   * Answer from the cache, or fill it from `fetch` — the one path every verb takes.
   *
   * `decode` says which remembered shape counts as an answer for this verb (a body
   * for `get`/`post`, bytes for `getBytes`), so a key can never be served as the
   * wrong kind; `encode` says how the fetched value is remembered.
   */
  private def cached[A](key: String, method: String, url: String, verb: String, body: Option[(String, String)] = None,
                        withHeaders: Boolean = false)
                       (decode: PartialFunction[CachedResponse, A])
                       (encode: A => CachedResponse)(fetch: => A): A = {
    def hit: Option[A] = replay(key, CachingEnrichmentFetch.Replayed(verb, url, body, _, withHeaders)).collect(decode)

    hit.getOrElse {
      cache.singleFlight(key) {
        // Re-checked under the lock: a concurrent pass may have filled this key
        // while we queued, and taking its answer is the whole point of the lock.
        hit.getOrElse {
          try {
            val fetched = fetch
            cache.remember(key, encode(fetched))
            fetched
          } catch {
            // Our own breaker or fleet pacer refusing to send: no answer, only "come back in
            // `openForMs`", which production's callers do (they defer by it). Remembered, that
            // window lasted the whole run — every deferred retry got the refusal back (run
            // 38251516862: 10,123 IMDb lookups refused in one second, unanswered for an hour).
            case refused: CircuitOpenException => throw refused
            case refused if CachingEnrichmentFetch.refusesKey(refused) => throw refused
            case NonFatal(failure) =>
              cache.remember(key, CachedResponse.failureOf(failure, method))
              throw failure
          }
        }
      }
    }
  }

  /** A remembered FAILURE is thrown from here rather than returned, so the caller
   *  sees pass 2 fail exactly the way pass 1 did. */
  private def replay(key: String, request: CachedResponse.Failed => CachingEnrichmentFetch.Replayed): Option[CachedResponse] =
    cache.lookup(ImdbId(key).value) match {
      // An open circuit's refusal that a recording made before refusals stopped being remembered
      // wrote down: no answer either, so a miss — the fetch below asks again and overwrites it.
      case Some(failed: CachedResponse.Failed) if CachingEnrichmentFetch.isRecordedRefusal(failed) => None
      // A refused key a fill remembered before refusals stopped being remembered: no verdict either, so a miss.
      case Some(failed: CachedResponse.Failed) if CachingEnrichmentFetch.isRememberedKeyRefusal(failed) => None
      case Some(failed: CachedResponse.Failed) =>
        val replayed = request(failed)
        replayedFailure(replayed)
        throw CachingEnrichmentFetch.revive(failed, replayed.url)
      case other                               => other
    }
}

object CachingEnrichmentFetch {

  /** A remembered failure answered in place of a fetch: the request — its verb (`GET`, `BYTES`, `POST`), URL, a
   *  POST's body and content type, and whether it was sent with headers (which the key, and so `verb`, leaves out) —
   *  and what was remembered of it. */
  final case class Replayed(verb: String, url: String, body: Option[(String, String)], failed: CachedResponse.Failed,
                            withHeaders: Boolean = false)

  /** A remembered failure that is our own breaker's refusal, in the shape `CachedResponse.failureOf` wrote it. */
  private[tools] def isRecordedRefusal(failed: CachedResponse.Failed): Boolean =
    failed.status.isEmpty && failed.message.startsWith(s"${classOf[CircuitOpenException].getName}: ")

  /** A service refusing the request's credential -- a 401, bare or inside a fallback chain's "All N backends failed"
   *  (`direct: HttpStatusException: HTTP 401 for GET ...`): what the key is worth today, not an answer about the URL. */
  private[tools] def refusesKey(failure: Throwable): Boolean = failure match {
    case status: HttpStatusException => status.code == 401
    case other                       => Option(other.getMessage).exists(_.contains(KeyRefusalMark))
  }

  /** [[refusesKey]]'s failure, as `CachedResponse.failureOf` wrote it. */
  private[tools] def isRememberedKeyRefusal(failed: CachedResponse.Failed): Boolean =
    failed.status.contains(401) || failed.message.contains(KeyRefusalMark)

  /** How [[HttpStatusException]] words a 401 -- in its own message, and in every chain's message that quotes it. */
  private val KeyRefusalMark = "HTTP 401 for "

  /** The remembered shape a String-returning verb accepts as its answer. */
  private val asBody: PartialFunction[CachedResponse, String] = { case CachedResponse.Body(text, _, _) => text }

  /** The remembered shape a reply accepts as its answer: a body, with the details it kept. */
  private val asReply: PartialFunction[CachedResponse, HttpReply] = { case body: CachedResponse.Body => body.reply }

  private def bodyOfReply(reply: HttpReply): CachedResponse = CachedResponse.Body(reply.body, reply.contentType, reply.finalUrl)

  /** `METHOD <credential-masked url>`, plus a body fingerprint where the body is
   *  what distinguishes two calls — the one canonical request key, shared with the identity
   *  model's lookup gaps (`tools.LookupQuery`). A request sent with headers that tell it apart from the same one without
   *  (a POST: see `post` with headers) ends in `+headers:` and their sorted names; none, the key is the one every
   *  existing request has always had. */
  def keyOf(method: String, url: String, body: Option[String] = None, headerNames: Set[String] = Set.empty): String = {
    val key = tools.LookupQuery.of(method, url, body).key
    if headerNames.isEmpty then key else s"$key +headers:${headerNames.toList.sorted.mkString(",")}"
  }

  /** Reconstruct the exception a cached failure stands for. A status-bearing
   *  failure comes back as the same typed [[HttpStatusException]] with the same
   *  code — `retryAfter` deliberately dropped, since a cached 429's original hint
   *  expired with the run that saw it. */
  def revive(failed: CachedResponse.Failed, url: String): RuntimeException = failed.status match {
    case Some(code) => new RememberedHttpStatusException(code, failed.method, url)
    case None       => new CachedEnrichmentFailure(failed.message)
  }
}

/** A replayed non-HTTP failure — a timeout or connection error the cache saw on an
 *  earlier run. Carries the original's message; the type is deliberately distinct
 *  so a confusing test failure names the cache rather than pretending to be a live
 *  socket error. */
class CachedEnrichmentFailure(message: String) extends RuntimeException(message)

/**
 * A replayed HTTP failure, saying so.
 *
 * Still an [[HttpStatusException]] carrying the original code, because callers branch
 * on it — a 404 is a permanent miss, a 5xx is worth a retry — and pass 2 has to behave
 * exactly as pass 1 did. Only the MESSAGE differs, and that matters more than it
 * sounds: a remembered 404 and a live one were textually identical in the log, so a
 * fully-cached run making no network calls whatsoever was indistinguishable from one
 * hammering Rotten Tomatoes on every film. That ambiguity is what made "is the 404
 * actually cached?" impossible to answer without correlating cache statistics.
 */
class RememberedHttpStatusException(statusCode: Int, requestMethod: String, requestUrl: String)
  extends HttpStatusException(statusCode, requestMethod, requestUrl, retryAfter = None) {
  override def getMessage: String = s"${super.getMessage} (remembered — not re-fetched)"
}
