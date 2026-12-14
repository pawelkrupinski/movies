package tools

import java.util.concurrent.CompletableFuture

import scala.annotation.unused
import scala.jdk.CollectionConverters.*

/**
 * Generic HTTP fetch surface used by every external-API client in the
 * project. Implementations are wired at the composition root (`AppLoader`
 * for production via `RealHttpFetch`, per-spec via fixtures in tests).
 *
 * Both `get` and `post` are part of the contract: any implementation must
 * support both. Test fakes that only ever exercise GET-driven code paths
 * can extend [[GetOnlyHttpFetch]], which makes the "I don't support POST"
 * intent explicit by failing loudly if a caller ever tries.
 */
trait HttpFetch {
  def get(url: String): String

  /** Fetch the raw response bytes, undecoded. The default re-encodes the
   *  UTF-8 string `get` returns, which is lossless only for genuinely UTF-8
   *  upstreams — the vast majority. Callers scraping a legacy single-byte
   *  site that ships NO charset declaration (Kino Charlie serves raw
   *  ISO-8859-2 with `Content-Type: text/html` and no charset) need the true
   *  bytes so they can decode with the right charset: a UTF-8 decode of those
   *  bytes is lossy (~580 `U+FFFD` on Charlie's page), so the String `get`
   *  returns can't be round-tripped back. `RealHttpFetch` overrides this to
   *  return the wire bytes and `FakeHttpFetch` returns the fixture file's
   *  bytes. IMPORTANT: a DELEGATING wrapper must forward this to its
   *  underlying's `getBytes` — inheriting this default round-trips the wire
   *  bytes through a UTF-8 decode and mojibakes a legacy single-byte page
   *  ("ż" → "ďż˝"). Extending [[ForwardingHttpFetch]] does that for every
   *  member; the default is only safe for a leaf String-only fetch (e.g. a
   *  GET-only test fake). */
  def getBytes(url: String): Array[Byte] =
    get(url).getBytes(java.nio.charset.StandardCharsets.UTF_8)

  /** GET with extra request headers. Default delegates to the no-header
   *  form, which lets test fakes (FakeHttpFetch, RecordingHttpFetch) keep
   *  overriding only `get(url)` — they fingerprint by URL and don't care
   *  about headers. Production callers that need per-call auth (e.g.
   *  TMDB v4 Bearer) use this overload; `RealHttpFetch` overrides it to
   *  pass headers through. */
  def get(url: String, @unused headers: Map[String, String]): String = get(url) // default drops headers: fingerprinting fetches key by URL alone

  def getAsync(url: String): CompletableFuture[String] =
    CompletableFuture.supplyAsync(() => get(url))

  def post(url: String, body: String, contentType: String = "application/json"): String

  /** `get` that also tells what the reply said about itself: its `Content-Type`, and (through a [[FallbackHttpFetch]]) which
   *  leg answered. The default has only the body, so a content type is simply unknown ([[HttpReply]]). [[RealHttpFetch]] reads
   *  the header off the wire; [[ForwardingHttpFetch]] forwards it. The JSON reads of [[HttpRead]] ask through this. */
  def getReply(url: String, headers: Map[String, String]): HttpReply =
    HttpReply(if (headers.isEmpty) get(url) else get(url, headers))

  /** [[getReply]] for a POST. */
  def postReply(url: String, body: String, contentType: String): HttpReply = HttpReply(post(url, body, contentType))

  /** A read of `url` expected JSON and the reply it got was not ([[HttpRead]] says so, [[MarkupBody]] decides). `answeredBy` is
   *  the [[HttpReply.answeredBy]] of that reply. Nothing to do by default; [[ForwardingHttpFetch]] passes it down,
   *  [[FallbackHttpFetch]] to the leg that answered, and [[CountingHttpFetch]] records `unexpected_content` for the source. */
  def noteUnexpectedContent(url: String, answeredBy: List[String]): Unit = ()

  /** POST with extra request headers (an API that names its tenant in one, the way `get(url, headers)` carries a GET's).
   *  There is NO silent fallback to the header-less `post`: dropping a header the API needs sends the request to the
   *  wrong tenant or none, so an implementation that cannot send headers says so. [[ForwardingHttpFetch]] and
   *  [[FallbackHttpFetch]] pass them down; [[RealHttpFetch]] puts them on the wire. */
  def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    if (headers.isEmpty) post(url, body, contentType)
    else throw new UnsupportedOperationException(s"${getClass.getSimpleName} does not send POST headers (url=$url)")
}

/** A 2xx body with what the reply said about itself: `contentType` (`None` when unknown, which is fine, never a fault),
 *  `answeredBy`, the names of the [[FallbackHttpFetch]] legs that answered, outermost first, the response `headers`
 *  (names lower-cased; empty from a fetch that has none to report: a fixture, a cache replay) and `finalUrl`, the
 *  address the redirects ended on (`None` where nothing followed any: read it with [[servedFrom]]). */
final case class HttpReply(body: String, contentType: Option[String] = None, answeredBy: List[String] = Nil,
                           headers: Map[String, List[String]] = Map.empty, finalUrl: Option[String] = None) {
  /** The first value of response header `name`, any case. */
  def header(name: String): Option[String] = ResponseHeaders.first(headers, name)

  /** The URL the reply was finally served from: `requested` when no redirect moved it. */
  def servedFrom(requested: String): String = finalUrl.getOrElse(requested)
}

/** A response's headers as a plain map with lower-cased names, and how one is read back. */
object ResponseHeaders {
  def of(headers: java.net.http.HttpHeaders): Map[String, List[String]] =
    headers.map().asScala.map { case (name, values) => name.toLowerCase(java.util.Locale.ROOT) -> values.asScala.toList }.toMap

  def first(headers: Map[String, List[String]], name: String): Option[String] =
    headers.get(name.toLowerCase(java.util.Locale.ROOT)).flatMap(_.headOption)
}

/**
 * Test convenience: extend this when the unit under test never calls
 * `post`. Makes the assumption explicit at the type level and crashes
 * loudly if it ever stops holding — better than the silent surprise of a
 * mistakenly-shared base type whose `post` returns `""` or hangs.
 */
trait GetOnlyHttpFetch extends HttpFetch {
  override def post(url: String, body: String, contentType: String): String =
    throw new UnsupportedOperationException(
      s"GetOnlyHttpFetch does not implement post (url=$url)"
    )
}
