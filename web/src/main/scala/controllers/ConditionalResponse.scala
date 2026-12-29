package controllers

import tools.LibraryEquality.given

import java.time.Instant

import models.City
import org.apache.pekko.util.ByteString
import play.api.mvc.Results.{NotModified, Ok}
import play.api.mvc.{RequestHeader, Result}

/** Whether a response's gzipped body is kept in the shared response cache ([[Shared]]) or gzipped as it is written ([[Bypassed]]). */
enum BodyCache derives CanEqual {
  case Shared, Bypassed
}

/** Conditional-GET + compressed-response cache for a response that is
 *  byte-identical for every client at the current read-model version — the
 *  bare city listing, its `?filter=` variants, and the mobile JSON payloads.
 *
 *  A client whose `If-None-Match` offers this response's validator, or whose
 *  `If-Modified-Since` is still current, gets a bodiless 304 — so a browser
 *  refresh revalidates cheaply and reuses its cached copy instead of
 *  re-downloading the body.
 *
 *  Otherwise the body is served gzipped ([[AcceptEncoding.acceptsGzip]]) from
 *  the versioned [[EncodedResponseCache]] — possibly the copy from BEFORE the
 *  latest change while its re-render runs, in which case every validator names
 *  that copy's version, not the current one. Naming the `Content-Encoding`
 *  ourselves is also what keeps Play's `GzipFilter` off the response: it skips
 *  anything that already declares one. A [[BodyCache.Bypassed]] caller gets its
 *  body gzipped straight from the walk that writes it; only a client that
 *  refuses gzip gets it uncompressed.
 *
 *  `modelStamp` is when the read model a payload draws on last moved — per
 *  city, or model-wide for a payload that really is (see `validatorFor` for why the
 *  distinction matters). `now` is the clock the city's calendar day is read
 *  from — the wired clock, never a default, so a spec can walk a validator
 *  across midnight.
 */
class ConditionalResponse(responseCache: EncodedResponseCache,
                          modelStamp: Option[City] => Instant,
                          now: () => Instant,
                          // The build serving the response — part of every ETag (see `etagAt`).
                          build: settings.CommitSha) {

  /** Every response here varies by exactly this, on the 200s and the 304 alike:
   *  the class itself decides between the gzip and the identity representation. */
  private val Vary = "Accept-Encoding"

  private val buildTag = Integer.toHexString(build.value.hashCode)

  /** Does this client take gzip — the ONE compressed form the origin offers.
   *
   *  ⚠️ NOT BROTLI, THOUGH IT WOULD BE A THIRD SMALLER. It was built here
   *  (eb90279cd) and taken off the wire (cedfaa4f6, 6ef854b81), then deleted:
   *  Cloudflare caches one variant per URL and does not forward the client's
   *  real `Accept-Encoding` even on a `BYPASS` response. It asked the origin with
   *  its own header, got br, and — barred by `no-transform` from re-compressing —
   *  DECOMPRESSED for gzip-only clients: 3,789,572 B on `/uk/manchester/` where
   *  297,089 was right, and 1,470,154 on `/api/repertoire`, the Android app's own
   *  fetch. Offering a second coding needs an edge that keys its cache on the
   *  encoding, which this zone cannot express. */
  private def acceptsGzip(request: RequestHeader): Boolean =
    AcceptEncoding.acceptsGzip(request.headers.get("Accept-Encoding"))

  /** The conditional response for `request`: a 304 when the client already holds
   *  the current version, otherwise `body` — gzipped from the cache when
   *  the body is [[BodyCache.Shared]] and the client takes gzip, gzipped as it is written when only
   *  the client does, uncompressed otherwise.
   *
   *  `cacheKey` carries every input beyond host + path that changes the body (a
   *  normalised `?days=` window, or a filter variant's whole query string).
   *  `city` scopes the validator to one city's stamp and calendar day; `None` is
   *  a payload that really is model-wide.
   *
   *  `policy` decides what a cache may do with the result — see [[CachePolicy]] for
   *  the two, and for why every one of them carries `no-transform`. */
  def serve(request: RequestHeader, contentType: String, policy: CachePolicy,
            cacheKey: String = "", city: Option[City] = None,
            bodyCache: BodyCache = BodyCache.Shared)(body: => ResponseBody): Result = {
    val instant    = now()
    val lastMod    = validatorFor(city, instant)
    val validators = ResponseValidators(bodyKeyFor(request, cacheKey), cacheControlFor(policy))
    if validators.clientHolds(request, lastMod) then
      // ⚠️ `Vary` ON THE 304 TOO, not just on the 200s below. RFC 9110 §15.4.5 makes
      // it a MUST, not a nicety -- a 304 "MUST generate any of the following header
      // fields that would have been sent in a 200 to the same request:
      // Content-Location, Date, ETag, and Vary". And this response needs it more
      // than most: ONE weak validator covers BOTH representations of the page --
      // gzip and identity -- which is legitimate precisely because it is weak, but
      // it means a cache that stores this 304's headers without being told the
      // response varies by `Accept-Encoding` can hand a gzip body to a client
      // that refused it.
      //
      // Measured on the live origin before this line existed: a 304 came back
      // `vary: Origin`, while the 200 beside it said `vary: Accept-Encoding,Origin`.
      // Cloudflare adds the missing token on the way out, so the edge looked
      // correct and the origin was not -- and nothing else in front of us would.
      validators.notModified(lastMod)
    else if bodyCache == BodyCache.Shared && acceptsGzip(request) then serveCachedGzip(request, contentType, staleFloor(city, instant), lastMod, validators)(body)
    else if acceptsGzip(request) then
      // An uncached response (a filter variant mints no blob) to a client that takes
      // gzip: gzipped straight from the walk that writes it. Sent plain, the GzipFilter
      // compressed it in a second full pass over the page — ~40 MB a render on New
      // York; an encoded response is one the filter leaves alone.
      gzipped(body.gzipped, contentType, validators.at(lastMod))
    else
      Ok(body.plain).as(contentType).withHeaders((("Vary" -> Vary) +: validators.at(lastMod))*)
  }

  // THE VALIDATOR IS PER CITY, not model-wide. `readModel.lastModified` moves
  // when anything anywhere changes, so validating London's payload with it
  // meant a Warsaw showtime expired London's ETag: every city looked like it
  // changed every couple of minutes, and the client 304s and the edge cache
  // both lost most of their value. `lastModifiedFor` moves only when the bytes
  // THIS city renders can have changed -- including the corpus-wide film-address
  // reshuffles that genuinely do reach every city. `None` means a payload that
  // really is model-wide.
  //
  // AND THE CITY'S CALENDAR DAY FLOORS IT. Every city-scoped payload here is
  // anchored on the city's own day (`VenueClock.todayIn`): the listing renders that day's
  // `data-next-day` (the midnight the document retires itself at) and the
  // expiry stamps the client prunes forward from, and `/api/repertoire` cuts
  // its window from the same date. The read-model stamp knows nothing about
  // that -- so a quiet night would answer a request made AFTER midnight with a
  // 304 for a body rendered before it, handing back a document that has
  // already told itself to reload and reloads into the same 304. Flooring at
  // the day's start retires every held copy at the boundary the payload
  // itself names, and stays monotonic because both inputs only ever advance.
  //
  // FULL PRECISION, not truncated to the HTTP-date's second: a film's projection lands as a
  // burst well inside one second, and a page rendered mid-burst would otherwise share its
  // version with the finished one — kept by the cache and 304'd to every client holding it
  // until the city next changed in another second. Only `Last-Modified` is second-grained,
  // which is why `If-None-Match`, when sent, decides alone (`ConditionalResponse.clientHolds`).
  private def validatorFor(city: Option[City], instant: Instant): Instant =
    ConditionalResponse.dayFlooredValidator(modelStamp(city), city.map(_.zoneId), instant)

  // `no-transform` IS WHAT LETS THE ETAG BELOW REACH ANYONE. Cloudflare deletes
  // the ETag from every `text/html` response these two zones serve -- measured
  // 2026-09-06 on an UNCACHED (`cf-cache-status: BYPASS`) page, so it is not a
  // stale stored copy, and on BOTH domains; a weak tag was stripped exactly as a
  // strong one was, while the JSON built by this same method came through
  // untouched. The transform it is reserving the right to make is visible in the
  // response: the origin sends `content-encoding: gzip` and the edge hands the
  // client `content-encoding: br`, having recompressed the body. Bytes it rewrites
  // are bytes no validator of ours can describe, so it drops ours rather than
  // forward a lie. `no-transform` withdraws the permission (it also covers Email
  // Obfuscation, Rocket Loader and Mirage -- none of which have anything to do
  // here: the listing carries no email address and the edge body contains no
  // `cdn-cgi` marker).
  //
  // WHAT IT COST. Giving up the edge's brotli was worth it on its own: Cloudflare
  // answers a conditional ONLY from an ETag, so with none to send, a refreshing
  // browser was handed the entire body under a 200, and a revalidation went from
  // 287,531 bytes to a bodiless 304. But the full fetch did grow, 228,940 ->
  // 287,531, +26% -- and building the brotli here instead could not get it back;
  // see `acceptsGzip`.
  private def cacheControlFor(policy: CachePolicy): Seq[(String, String)] = policy match {
    case CachePolicy.BrowserOnly         => Seq("Cache-Control" -> "private, no-cache, no-transform")
    case CachePolicy.RevalidatedAnywhere => Seq("Cache-Control" -> "public, max-age=0, must-revalidate, no-transform")
  }

  // ⚠️ THE KEY MUST CARRY EVERY INPUT THAT CHANGES THE BODY, and `request.path`
  // does not.
  //
  // It drops the query string: `?days=7` and the full payload are the same
  // path, so keying on it alone would serve one client's window to another --
  // silently, with a 200 and a plausible body. `cacheKey` is the normalised,
  // parsed parameter rather than the raw query wherever a blob is kept, so a
  // crawler appending `?foo=1` cannot mint unbounded entries.
  //
  // It also drops the HOST, and one deployment serves two of them -- a
  // country's own domain and the shared brand apex (`Country.servesApex`).
  // `og:url`, `<link rel=canonical>` and the JSON-LD are all built from
  // `PageMeta.origin`, so a blob rendered for the first host was handed to
  // the second advertising the wrong canonical URL for the page. A SHARED
  // cache keys on host itself and never saw this; it was ours getting it
  // wrong.
  private def bodyKeyFor(request: RequestHeader, cacheKey: String): String =
    PageMeta.host(request) + request.path + cacheKey

  // Gzipped HERE, and stamped `Content-Encoding` HERE, which is also what
  // keeps Play's GzipFilter off it: the filter skips any response that already
  // names an encoding — as `serve`'s uncached gzip branch does too.
  //
  // Served stale across a content change until the re-render lands, but never
  // across the city's midnight: a copy rendered before it names the old
  // midnight as its reload time, and would reload straight back into itself.
  private def staleFloor(city: Option[City], instant: Instant): Instant =
    city.fold(Instant.MIN)(c => ConditionalResponse.dayStart(c.zoneId, instant))

  private def serveCachedGzip(request: RequestHeader, contentType: String, staleFloor: Instant,
                              lastMod: Instant, validators: ResponseValidators)(body: => ResponseBody): Result = {
    val served = responseCache.gzippedBody(validators.bodyKey, lastMod, staleFloor)(body)
    // A client revalidating the very copy being served stale holds it already.
    if served.version != lastMod && validators.clientHolds(request, served.version) then validators.notModified(served.version)
    else gzipped(served.bytes, contentType, validators.at(served.version))
  }

  private def gzipped(bytes: ByteString, contentType: String, validators: Seq[(String, String)]): Result =
    Ok(bytes).as(contentType).withHeaders((Seq("Content-Encoding" -> "gzip", "Vary" -> Vary) ++ validators)*)

  /** The validators one response key carries at a version, and the conditional checks against them. */
  private case class ResponseValidators(bodyKey: String, cacheControl: Seq[(String, String)]) {
    // AN ETAG AS WELL AS Last-Modified, BECAUSE A SHARED CACHE NEEDS ONE.
    //
    // Measured against the live edge on 2026-09-05: once Cloudflare holds a copy,
    // an `If-Modified-Since` against it comes back 200 WITH THE WHOLE BODY --
    // Cloudflare answers a conditional from cache off the ETag, and these
    // responses had none. So letting the edge hold them traded the mobile apps'
    // 0-byte 304s for ~750 KB payloads: better for the origin, worse for the
    // phone. (The TTL that first exposed this is gone; the ETag it forced is
    // what makes revalidation work at all.)
    // `/api/catalog` never had the problem precisely because it carries one.
    //
    // Derived from the read-model version and `bodyKey` rather than hashing the
    // body: the body is the expensive thing here (it is why the gzip cache
    // exists) and the version already changes exactly when the body does. ONE
    // key answers both "which body is this" questions -- which blob to reuse,
    // and which validator to stamp -- so the two cannot disagree about what
    // counts as a different page. They used to: the blob learned about the host
    // (below) and the ETag did not, leaving both hosts' pages sharing a
    // validator that named only the path.
    //
    // ⚠️ WEAK (`W/`), AND IT HAS TO BE — Cloudflare strips a STRONG ETag off
    // anything it serves as HTML. Measured 2026-09-06 on the same URL with the
    // same `Accept-Encoding: gzip`: straight at the k3s node with Cloudflare
    // bypassed, `/uk/manchester/` carried `etag: "7ea9812c-6a9cfc88"`; through
    // the edge it carried none, while `/uk/manchester/api/repertoire` — this
    // same line — kept its ETag both ways. The two bodies were byte-identical
    // (3826089 bytes), so nothing had in fact been rewritten: the zone simply
    // has an HTML-transforming feature on, and a strong validator is a promise
    // about BYTES that Cloudflare will not forward when it reserves the right
    // to change them. That is the whole reason fa7f5dd5a's ETag was not
    // reaching the edge it was added for.
    //
    // `W/` is not a concession made to get past that — it is what this
    // validator always was. It is `bodyKey.hashCode` + the read-model stamp, a
    // CONTENT VERSION rather than a hash of the body, and since b84004f84 the
    // filtered branch keeps no blob, so two responses sharing one validator can
    // legitimately differ in which showtimes have already started. The same tag
    // also goes on BOTH representations below -- gzip and identity -- which a
    // strong validator is flatly not permitted to do, since a strong tag promises
    // byte-equality and the two share no bytes at all. Weak says all of that out
    // loud.
    //
    // A FUNCTION OF THE VERSION, because the version served is not always the
    // current one: while a superseded copy is served during its background
    // re-render (see `EncodedResponseCache.gzippedBody`), the validators must name
    // THAT copy. Stamping the new version on the old body would let a client
    // revalidate the old bytes into a 304 for the new ones and keep them.
    //
    // AND OF THE BUILD. During a rolling deploy two builds serve the same URL, each stamping its own
    // read-model version; the same data rendered by two templates is two bodies, and a validator
    // naming only the data let the new pod 304 the old build's page — keeping markup and asset URLs
    // the new build no longer serves. (`If-Modified-Since` cannot carry a build; a browser sends the
    // ETag alongside it, and with `If-None-Match` present the date is not consulted.)
    def etag(version: Instant): String =
      "W/\"" + Integer.toHexString(bodyKey.hashCode) + "-" + buildTag + "-" + version.getEpochSecond.toHexString +
        (if version.getNano == 0 then "" else "." + version.getNano.toHexString) + "\""

    // `Last-Modified` is second-grained by its format; the ETag carries the full version.
    def at(version: Instant): Seq[(String, String)] =
      ("Last-Modified" -> ConditionalResponse.httpDate(version)) +: ("ETag" -> etag(version)) +: cacheControl

    def clientHolds(request: RequestHeader, version: Instant): Boolean =
      ConditionalResponse.clientHolds(request, etag(version), version)

    def notModified(version: Instant): Result =
      NotModified.withHeaders((("Vary" -> Vary) +: at(version))*)
  }
}

object ConditionalResponse {

  private val OfferedEntityTag = """(?:[Ww]/)?("[^"]*")""".r

  /** The opaque part of an entity tag — the quoted string, with any `W/` weakness
   *  marker dropped. `W/"abc"` and `"abc"` both reduce to `"abc"`. */
  private def opaqueTag(entityTag: String): String =
    entityTag.trim.stripPrefix("W/").stripPrefix("w/")

  /** Does the client's `If-None-Match` offer `etag`?
   *
   *  WEAK comparison, which is the one RFC 9110 §13.1.2 mandates for
   *  `If-None-Match` — two tags match when their opaque parts are equal, whether
   *  or not either carries the `W/` marker. Exact string equality was survivable
   *  only while we emitted one spelling of one tag and nothing in the path
   *  touched it; now that the validator IS weak, a cache is free to hand it back
   *  bare, and answering that with a 200 would re-send the whole ~750 KB listing
   *  to a client that already holds it.
   *
   *  The header is a LIST — a browser holding two variants of a URL offers both,
   *  comma-separated — so every tag in it is considered, not just a header that
   *  equals ours outright. Tags are matched by pattern rather than split on `,`
   *  because a comma is a legal character inside the quoted part; a tag we fail
   *  to parse simply does not match, which costs a body, never a wrong 304.
   *
   *  `*` matches any current representation, per the same section. */
  def offersValidator(ifNoneMatch: Option[String], etag: String): Boolean =
    ifNoneMatch.exists { header =>
      header.trim == "*" ||
        OfferedEntityTag.findAllMatchIn(header).exists(m => Option(m.group(1)).contains(opaqueTag(etag)))
    }

  /** Does `request` already hold the representation `etag` names, last modified at `version`?
   *  Its `If-None-Match` decides when it sends one ([[offersValidator]]). Only without one is
   *  `If-Modified-Since` consulted (RFC 9110 §13.1.3), at the second an HTTP-date carries, as
   *  `Last-Modified` was written: it cannot tell two versions inside one second apart, which
   *  the ETag can. */
  def clientHolds(request: RequestHeader, etag: String, version: Instant): Boolean =
    request.headers.get("If-None-Match") match {
      case Some(ifNoneMatch) => offersValidator(Some(ifNoneMatch), etag)
      case None              =>
        request.headers.get("If-Modified-Since").flatMap(parseHttpDate)
          .exists(!version.truncatedTo(java.time.temporal.ChronoUnit.SECONDS).isAfter(_))
    }

  /** `instant` as an RFC 9110 HTTP-date, for the `Last-Modified` header. */
  def httpDate(instant: Instant): String =
    java.time.format.DateTimeFormatter.RFC_1123_DATE_TIME.format(instant.atOffset(java.time.ZoneOffset.UTC))

  /** The inverse of [[httpDate]], for `If-Modified-Since`. `None` on anything
   *  malformed — an unparseable validator is simply not "still current". */
  private def parseHttpDate(value: String): Option[Instant] =
    scala.util.Try(java.time.format.DateTimeFormatter.RFC_1123_DATE_TIME.parse(value)).map(Instant.from).toOption

  /** The validator instant for a payload, floored at the start of the day it was
   *  rendered for.
   *
   *  `modelStamp` is when the read model this payload draws on last moved. That
   *  is the whole story for a payload that says the same thing at any hour, and
   *  none of it for the ones here, which are cut against `LocalDate.now(zone)`:
   *  the listing carries that day's retire-at-midnight stamp, and the repertoire
   *  API cuts its window from that date. On a quiet night the model stamp can
   *  sit still across midnight, and a client revalidating at 00:05 would then be
   *  told 304 for a body belonging to the day before -- a document that has
   *  already scheduled its own reload, and that reloads straight back into the
   *  same 304.
   *
   *  So a zoned payload's validator is the LATER of the two. Both inputs only
   *  advance, so the result is monotonic, which is what a validator has to be:
   *  a repeated value must mean unchanged bytes. `None` is a payload with no
   *  day in it, which keeps the model stamp alone.
   */
  def dayFlooredValidator(modelStamp: Instant,
                          zone: Option[java.time.ZoneId],
                          now: Instant): Instant =
    zone.map(dayStart(_, now)) match {
      case Some(midnight) if midnight.isAfter(modelStamp) => midnight
      case _                                              => modelStamp
    }

  /** The start of `now`'s calendar day in `zone`. */
  def dayStart(zone: java.time.ZoneId, now: Instant): Instant =
    now.atZone(zone).toLocalDate.atStartOfDay(zone).toInstant
}
