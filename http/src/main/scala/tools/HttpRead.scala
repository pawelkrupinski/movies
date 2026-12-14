package tools

import scala.util.control.NonFatal

import play.api.libs.json.{JsArray, JsError, JsObject, JsValue, Json, Reads}

/**
 * The read every client makes through [[HttpFetch]], returning a [[ReadOutcome]] instead
 * of a bare body.
 *
 * A non-2xx is already typed at the leaf (`RealHttpFetch` throws [[HttpStatusException]])
 * and goes through [[ReadOutcome.classify]]: 404/410 is [[ReadOutcome.Absent]], anything
 * else [[ReadOutcome.Failed]]. What the leaf cannot see is a 2xx that is not the content
 * the endpoint serves — a Cloudflare / DataDome / Incapsula challenge, an HTML error page
 * where JSON was expected, an error document of the wrong shape — and that is what every
 * helper here checks before the caller's parser runs. A body that fails the check is
 * `Failed(UnexpectedBody)`, never `Absent`.
 *
 * The parser returns a [[ReadOutcome]] so it can say "the upstream answered none"
 * ([[ReadOutcome.none]]) — the only other road to `Absent`. A parser that THROWS is an
 * unexpected body too: that replaces the `Try(parse(body)).toOption` that read a changed
 * page format as "no data".
 *
 * How to use — pick the helper by what the caller needs:
 *
 *  - a page that must be there (a listing, a day page): `HttpRead.page(fetch, url)` (or `postPage` /
 *    `pageBytes`) — the body, and a throw for anything else, so the scrape fails loudly;
 *  - a page that may legitimately be gone (a rating page): `pageOrNone(fetch, url)` — `None` only on 404/410;
 *  - a body to parse: `html(fetch, url, PageMarker("…"))`, `json` / `postJson` (the body decoded at once into the
 *    caller's wire class, CLAUDE.md "JSON is decoded into classes"), or `text`, with a parser that answers a [[ReadOutcome]]:
 *    {{{
 *    HttpRead.json(http, url) { (found: SearchWire) =>
 *      if (found.results.isEmpty) ReadOutcome.none("no results")
 *      else ReadOutcome.Answered(toDomain(found))
 *    }.toOptionOrThrow   // the bridge for an Option-returning client: Failed throws
 *    }}}
 *  - a JSON object whose empty body means "none" (Filmweb's 204): `jsonUnlessEmpty`;
 *  - the raw `jsonObject` / `jsonArray`: Spektrix's alone, until its parser decodes into wire classes;
 *  - a venue detail page: `DetailFetchOutcome.page`, not this.
 *
 * Do NOT wrap a read or its parse in `Try(…).toOption` / `.getOrElse(Nil)`: `NoSwallowedFailureSpec`
 * fails the build on that shape.
 */
object HttpRead {

  /** What a 2xx HTML page must contain to be the page the caller asked for. */
  final case class PageMarker(value: String) {
    def foundIn(body: String): Boolean = body.contains(value)
  }

  /** A body with no content check beyond "not a known challenge page". For plain-text
   *  endpoints and pages whose shape the parser itself validates. */
  def text[A](fetch: HttpFetch, url: String, headers: Map[String, String] = Map.empty)
             (parse: String => ReadOutcome[A]): ReadOutcome[A] =
    read(fetch, url, headers) { body =>
      ChallengePage.detect(body) match {
        case Some(challenge) => unexpected(url, s"a $challenge challenge page", body)
        case None            => parse(body)
      }
    }

  /** A page that must be there — a cinema's listing or one of its day pages: its body, and a
   *  throw for anything else, a 404 included (rethrown as the original status, so a gone page
   *  still reads as gone upstream) and a challenge page served with a 200. */
  def page(fetch: HttpFetch, url: String, headers: Map[String, String] = Map.empty): String =
    text(fetch, url, headers)(ReadOutcome.Answered(_)).required

  /** [[page]] for a site whose first read may be refused until a session exists: on any failure `warmup` runs
   *  against the same fetch and the page is read once more ([[WarmedRetry]]: a second failure carries the first read's
   *  and the warm-up's). */
  def pageAfterWarmup(fetch: HttpFetch, url: String)(warmup: HttpFetch => Any): String =
    WarmedRetry(page(fetch, url))(_ => warmup(fetch))

  /** [[page]] for a page served in reply to a POST (a WordPress admin-ajax day, a GraphQL
   *  listing query): its body, and a throw for anything else, a challenge page included. */
  def postPage(fetch: HttpFetch, url: String, body: String, contentType: String = "application/json",
               headers: Map[String, String] = Map.empty): String =
    ReadOutcome.of(fetch.post(url, body, contentType, headers)).flatMap { answer =>
      ChallengePage.detect(answer).fold[ReadOutcome[String]](ReadOutcome.Answered(answer))(vendor =>
        unexpected(url, s"a $vendor challenge page", answer))
    }.required

  /** [[page]]'s undecoded bytes, for a legacy single-byte site that ships no charset. The
   *  interstitials are ASCII, so they are recognised in any single-byte reading. */
  def pageBytes(fetch: HttpFetch, url: String): Array[Byte] =
    ReadOutcome.of(fetch.getBytes(url)).flatMap { bytes =>
      val ascii = new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1)
      ChallengePage.detect(ascii).fold[ReadOutcome[Array[Byte]]](ReadOutcome.Answered(bytes))(vendor =>
        unexpected(url, s"a $vendor challenge page", ascii))
    }.required

  /** A page's body, `None` when the upstream answers that it has none (404/410), and a
   *  throw for any other failure, a challenge page included — the shape a rating client
   *  that parses a page it may legitimately not find wants. */
  def pageOrNone(fetch: HttpFetch, url: String): Option[String] =
    text(fetch, url)(ReadOutcome.Answered(_)).toOptionOrThrow

  /** An HTML page that must carry `marker` — something only the real page has (its
   *  listing container, a `__NEXT_DATA__` script, a JSON-LD block) — and must not be a
   *  challenge page. */
  def html[A](fetch: HttpFetch, url: String, marker: PageMarker, headers: Map[String, String] = Map.empty)
             (parse: String => ReadOutcome[A]): ReadOutcome[A] =
    text(fetch, url, headers) { body =>
      if (marker.foundIn(body)) parse(body)
      else unexpected(url, s"no '${marker.value}' in the page", body)
    }

  /** A JSON endpoint whose root is an object, decoded at once into the caller's wire class `W` (CLAUDE.md, "JSON is
   *  decoded into classes"), then handed to `parse`. The transport checks are [[jsonObject]]'s: a challenge page, a body
   *  that is not JSON (told to the fetch chain as unexpected content when it is markup), a root that is not an object --
   *  checked here, since a `W` of lenient fields would read an array as all-unknown -- and an object that does not
   *  decode as a `W` are an unexpected body, and so is a `parse` that throws. */
  def json[W: Reads, A](fetch: HttpFetch, url: String, headers: Map[String, String] = Map.empty)
                       (parse: W => ReadOutcome[A]): ReadOutcome[A] =
    readReply(fetch, url, headers)(decodedReply(fetch, url, _)(parse))

  /** [[json]] for an endpoint queried by POST (GraphQL). */
  def postJson[W: Reads, A](fetch: HttpFetch, url: String, body: String, contentType: String = "application/json")
                           (parse: W => ReadOutcome[A]): ReadOutcome[A] =
    ReadOutcome.of(fetch.postReply(url, body, contentType)).flatMap(checked(url, _)(decodedReply(fetch, url, _)(parse)))

  /** [[json]] for an endpoint that answers an EMPTY body when it has nothing (Filmweb: 204 for an unknown film): that is
   *  [[ReadOutcome.none]] with `whenEmpty`, never an unexpected body. */
  def jsonUnlessEmpty[W: Reads, A](fetch: HttpFetch, url: String, whenEmpty: String)
                                  (parse: W => ReadOutcome[A]): ReadOutcome[A] =
    readReply(fetch, url, Map.empty) { reply =>
      if (reply.body.isEmpty) ReadOutcome.none(whenEmpty) else decodedReply(fetch, url, reply)(parse)
    }

  private def decodedReply[W: Reads, A](fetch: HttpFetch, url: String, reply: HttpReply)(parse: W => ReadOutcome[A]): ReadOutcome[A] = {
    noteMarkup(fetch, url, reply)
    ChallengePage.detect(reply.body) match {
      case Some(challenge) => unexpected(url, s"a $challenge challenge page where JSON was expected", reply.body)
      case None            => decoded[W](reply.body).fold(why => unexpected(url, why, reply.body), parse)
    }
  }

  /** `body`'s object decoded as a `W`, or why it is not one: not JSON, a root that is not an object, or an object of
   *  another shape (the paths that did not read). */
  private def decoded[W: Reads](body: String): Either[String, W] =
    (try Right(Json.parse(body).validate[W](using objectRoot[W])) catch { case NonFatal(e) => Left(s"not JSON (${e.getClass.getSimpleName})") })
      .flatMap(_.asEither.left.map(errors => s"JSON not of the expected shape (${JsError.toJson(errors).toString.take(200)})"))

  /** A `W` read from a JSON object only: any other root fails as "JSON root is not an object". */
  private def objectRoot[W: Reads]: Reads[W] =
    Reads(js => Reads.JsObjectReads.reads(js).fold(_ => JsError("JSON root is not an object"), summon[Reads[W]].reads))

  private def noteMarkup(fetch: HttpFetch, url: String, reply: HttpReply): Unit =
    MarkupBody.unexpectedForJson(reply) match {
      case true  => fetch.noteUnexpectedContent(url, reply.answeredBy)
      case false => ()
    }

  /** A JSON endpoint whose root is an object. */
  def jsonObject[A](fetch: HttpFetch, url: String, headers: Map[String, String] = Map.empty)
                   (parse: JsObject => ReadOutcome[A]): ReadOutcome[A] =
    rooted[JsObject, A](fetch, url, headers, "an object") { case o: JsObject => o } (parse)

  /** A JSON endpoint whose root is an array. An empty array is NOT absent by itself —
   *  only the caller knows whether `[]` means "none" ([[ReadOutcome.none]]) for its API. */
  def jsonArray[A](fetch: HttpFetch, url: String, headers: Map[String, String] = Map.empty)
                  (parse: JsArray => ReadOutcome[A]): ReadOutcome[A] =
    rooted[JsArray, A](fetch, url, headers, "an array") { case a: JsArray => a } (parse)

  private def rooted[R <: JsValue, A](fetch: HttpFetch, url: String, headers: Map[String, String], rootName: String)
                                   (root: PartialFunction[JsValue, R])(parse: R => ReadOutcome[A]): ReadOutcome[A] =
    readReply(fetch, url, headers)(jsonOf(fetch, url, _, rootName)(root)(parse))

  /** A reply that is not JSON by its content type or its leading markup is told to the fetch chain
   *  ([[HttpFetch.noteUnexpectedContent]]), which counts it as the source's `unexpected_content`; the read itself then
   *  fails as before. */
  private def jsonOf[R <: JsValue, A](fetch: HttpFetch, url: String, reply: HttpReply, rootName: String)
                                     (root: PartialFunction[JsValue, R])(parse: R => ReadOutcome[A]): ReadOutcome[A] = {
    noteMarkup(fetch, url, reply)
    asJson(url, reply.body, rootName)(root)(parse)
  }

  private def asJson[R <: JsValue, A](url: String, body: String, rootName: String)
                                     (root: PartialFunction[JsValue, R])(parse: R => ReadOutcome[A]): ReadOutcome[A] =
    ChallengePage.detect(body) match {
      case Some(challenge) => unexpected(url, s"a $challenge challenge page where JSON was expected", body)
      case None =>
        val parsed = try Right(Json.parse(body)) catch { case NonFatal(e) => Left(e) }
        parsed match {
          case Left(e)                           => unexpected(url, s"not JSON (${e.getClass.getSimpleName})", body)
          case Right(value) if root.isDefinedAt(value) => parse(root(value))
          case Right(value)                      => unexpected(url, s"JSON root is not $rootName", value.toString)
        }
    }

  /** Fetch, then run `check` on the body; a parser that throws is an unexpected body. */
  private def read[A](fetch: HttpFetch, url: String, headers: Map[String, String])
                     (check: String => ReadOutcome[A]): ReadOutcome[A] =
    readReply(fetch, url, headers)(reply => check(reply.body))

  /** [[read]] for a check that also reads what the reply said about itself. */
  private def readReply[A](fetch: HttpFetch, url: String, headers: Map[String, String])
                          (check: HttpReply => ReadOutcome[A]): ReadOutcome[A] =
    ReadOutcome.of(fetch.getReply(url, headers)).flatMap(checked(url, _)(check))

  private def checked[A](url: String, reply: HttpReply)(check: HttpReply => ReadOutcome[A]): ReadOutcome[A] =
    guarded(url, reply.body)(_ => check(reply))

  private def guarded[A](url: String, body: String)(check: String => ReadOutcome[A]): ReadOutcome[A] =
    try check(body)
    catch {
      case e: UnexpectedBodyException => ReadOutcome.Failed(ReadFailure.UnexpectedBody(e))
      // A parser that itself fetched (a follow-up page) failed on the wire, not on this body.
      case e @ (_: HttpStatusException | _: java.io.IOException) => ReadOutcome.fromFailure(e)
      case NonFatal(e) => unexpected(url, s"the parser threw ${e.getClass.getSimpleName}: ${e.getMessage}", body)
    }

  private def unexpected(url: String, why: String, body: String): ReadOutcome[Nothing] =
    ReadOutcome.unexpectedBody(url, why, body)
}

/**
 * The bot-protection interstitials a CDN serves with a 2xx (or that a proxy relays as
 * one) in place of the page. Matched on markers only the interstitial carries: a normal
 * page behind Cloudflare also loads `/cdn-cgi/challenge-platform/` as a beacon, so that
 * path alone is NOT a challenge (several real fixtures carry it).
 *
 * Imperva Incapsula is the same trap in another shape: it injects
 * `<script src="/_Incapsula_Resource?SWJIYLWA=…">` into EVERY page it protects, so that
 * resource alone is not a challenge either — matched on the block page's incident text or
 * its `CWUDNSAI` iframe, and the `SWJIYLWA` script only on a body too small to be a page
 * (the JS challenge is a bare head with that script and nothing else). Since the fallback
 * chain fails a leg on a match, a false positive here fails a healthy proxied read.
 *
 * LiteSpeed's reCAPTCHA gate ("Bot Verification", posting to `/.lsrecap/recaptcha`) is matched
 * on its form action, which only the gate page carries.
 */
object ChallengePage {
  /** Bodies under this many characters are a bare interstitial, never a real listing. */
  private val InterstitialMaxLength = 4096

  private val Signatures: Seq[(String => Boolean, String)] = Seq(
    contains("window._cf_chl_opt")                  -> "Cloudflare",
    contains("<title>Just a moment...</title>")     -> "Cloudflare",
    contains("Attention Required! | Cloudflare")    -> "Cloudflare",
    contains("cf-browser-verification")             -> "Cloudflare",
    contains("captcha-delivery.com")                -> "DataDome",
    contains("Incapsula incident ID")               -> "Incapsula",
    contains("_Incapsula_Resource?CWUDNSAI")        -> "Incapsula",
    ((body: String) => body.length < InterstitialMaxLength && body.contains("_Incapsula_Resource?SWJIYLWA")) -> "Incapsula",
    contains("px-captcha")                          -> "PerimeterX",
    contains("/.lsrecap/recaptcha")                 -> "LiteSpeed"
  )

  private def contains(marker: String): String => Boolean = body => body.indexOf(marker, 0, math.min(body.length, SearchedChars)) >= 0

  /** How far into a body the markers are searched. Every vendor's interstitial is a page of a few KB with its marks
   *  near the top, so this holds a challenge page whole; past it is a real page's own content — a Flicks film page is
   *  ~350 KB, and searching all of it for every marker was 17% of a US detail drain's CPU (JFR, 2026-10-07). */
  val SearchedChars: Int = 64 * 1024

  /** The vendor whose challenge this body is, if it is one — a JSON body included: DataDome and PerimeterX answer an
   *  API-style request with a JSON block. Each search reads at most [[SearchedChars]], so a body read twice (by
   *  `FallbackHttpFetch` choosing its route, then by the `HttpRead` helper parsing it) costs little. */
  def detect(body: String): Option[String] = Signatures.collectFirst { case (matches, v) if matches(body) => v }
}

/** The pure decision behind [[HttpFetch.noteUnexpectedContent]]: is a reply markup, by its content type or by its body leading with `<` (after blanks and a BOM)? */
object MarkupBody {
  def leads(body: String): Boolean = body.dropWhile(c => c.isWhitespace || c == '\uFEFF').startsWith("<")

  private val MarkupTypes = Set("text/html", "application/xhtml+xml", "text/xml", "application/xml")

  /** A markup content type (`text/html; charset=utf-8` included). Any other, `text/plain` and `application/octet-stream`
   *  too, is how many JSON APIs answer, so it is not held against the body; a missing one is fine. */
  def markupType(contentType: Option[String]): Boolean =
    contentType.exists(t => MarkupTypes.contains(t.takeWhile(_ != ';').trim.toLowerCase(java.util.Locale.ROOT)))

  /** Is this reply NOT what a JSON read asked for: it says it is markup, or its body leads with markup? */
  def unexpectedForJson(reply: HttpReply): Boolean = markupType(reply.contentType) || leads(reply.body)
}
