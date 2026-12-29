package services.cinemas.uk

import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration
import java.util.Base64

import scala.concurrent.duration.*
import scala.util.control.NonFatal
import scala.util.matching.Regex

import play.api.Logging
import play.api.libs.json.Json
import services.cinemas.uk.VistaAuthWire.given
import services.cinemas.common.ZyteClient
import tools.{EgressProviderException, JsonText, HttpOutcome, HttpOutcomeRecorder}

/**
 * Supplies [[VistaClient]] with a short-lived Vista Bearer JWT, one harvester (and one token) a [[VistaChain]].
 *
 * Odeon's (and Curzon's) www site is Cloudflare-gated but embeds the token in its page HTML as
 * `window.initialData.api.authToken`; the Vista `ocapi` backend it authorises
 * (`vwc.odeon.co.uk`) needs no browser — only the bearer (it is Cloudflare-gated on
 * egress-IP reputation, which the residential proxy clears; see [[VistaClient]]).
 * So we harvest the token by loading ONE page of the chain through Zyte's `browserHtml`
 * mode (the only Zyte mode that clears the challenge and runs the page's JS), read
 * the JWT, and hand it to the client — the client then pulls all showtimes over
 * plain HTTP. The token is global to the
 * estate (one page covers all 102 venues) and lasts ~12h.
 *
 * Lazy TTL cache: `token()`
 * serves the cached JWT until it is within `refreshMargin` of its own `exp`, then
 * re-harvests once under the lock. So one background scrape ~every 10h pays the
 * ~20s browser fetch; the rest read the cache. A harvest failure is not tried again for
 * `FailureCooldown`, serves the cached token while it is unexpired, and otherwise yields `None`, and
 * `VistaClient` then throws → the venue rides its flicks fallback rather than
 * showing a false "nothing on". `fetchPage` is injected so the token logic is
 * tested without live Zyte (the fake just returns a captured page).
 *
 * A token ocapi refuses (401) before its `exp` is dropped ([[refused]]), so the next `token()` harvests
 * once more instead of serving the revoked token until it expires while every venue rides flicks. Bounded: a
 * refusal of a token already replaced changes nothing, the failure cooldown still holds, and a harvest that
 * reads the refused token again counts as failed.
 *
 * Cheap by construction: ~2 browser fetches/day/machine — single-digit dollars/mo —
 * versus fetching the ocapi DATA through a browser (~150k calls/mo), which is
 * pointless since ocapi needs only the Bearer, not a browser.
 */
class VistaAuthHarvester(
  chain:         VistaChain,
  fetchPage:     () => Option[String],
  now:           () => Long,
  refreshMargin: FiniteDuration = DefaultRefreshMargin
) extends VistaBearer with Logging {
  import VistaAuthHarvester.*

  // The harvested (token, exp epoch millis): one caller harvests at a time, the rest are answered from it -- no lock is held across the paid fetch.
  private val cached = new tools.concurrent.ExpiringSnapshot[(String, Long)]
  // Until when a failed harvest is not tried again (epoch millis): every harvest is a paid Zyte call.
  private val failedUntil = new java.util.concurrent.atomic.AtomicLong(Long.MinValue)
  // The token ocapi last refused: the page may still carry it, and serving it again would only be refused again.
  private val refusedToken = new java.util.concurrent.atomic.AtomicReference[Option[String]](None)

  /** The current Bearer, harvesting a fresh one when the cache is empty or within
   *  `refreshMargin` of expiry. A failed harvest is not retried for [[FailureCooldown]]; meanwhile a token
   *  still short of its `exp` is served, and without one the answer is `None` — the client treats that as a
   *  scrape failure and falls back to flicks. */
  def token(): Option[String] = {
    val at = now()
    val dueForHarvest = (held: Option[(String, Long)]) =>
      !held.exists { case (_, exp) => at < exp - refreshMargin.toMillis } && at >= failedUntil.get()
    cached.get(dueForHarvest)(harvest(at)).filter { case (_, exp) => at < exp }.map(_._1)
  }

  def refused(token: String): Unit =
    if cached.peek.exists(_._1 == token) then {
      cached.clearIf(_._1 == token); refusedToken.set(Some(token))
      logger.warn(s"${chain.name} refused the cached JWT before its expiry; the next token harvests a fresh one.")
    }

  private def harvest(at: Long): Option[(String, Long)] = {
    val fresh = for
      html  <- fetchPage()
      token <- extractToken(html) if !refusedToken.get().contains(token)
      exp   <- jwtExpiryMillis(token)
    yield (token, exp)
    fresh match {
      case Some((_, exp)) =>
        failedUntil.set(Long.MinValue); refusedToken.set(None)
        logger.info(s"${chain.name} JWT harvested; it expires at ${java.time.Instant.ofEpochMilli(exp)}.")
      case None =>
        failedUntil.set(at + FailureCooldown.toMillis)
        logger.warn(s"${chain.name} JWT harvest failed; venues ride the flicks fallback (or the unexpired token) " +
          s"until the next try in ${FailureCooldown.toMinutes} min.")
    }
    fresh
  }
}

object VistaAuthHarvester {
  private val DefaultRefreshMargin = 2.hours
  private val ConnectTimeout = Duration.ofSeconds(30)
  private val RequestTimeout = Duration.ofSeconds(120)
  /** How long a failed harvest waits before the next: each try is a paid Zyte browser fetch, and the failure on
   *  2026-11-04 was retried by every Odeon chunk that asked for a token — 131 tries in 16 minutes. */
  val FailureCooldown: FiniteDuration = 10.minutes

  private val TokenRegex: Regex = """"authToken"\s*:\s*"([^"]+)"""".r

  /** Pull `window.initialData.api.authToken` out of the rendered page HTML. */
  def extractToken(html: String): Option[String] =
    TokenRegex.findFirstMatchIn(html).map(_.group(1).nn).filter(_.nonEmpty) // `.nn`: the group is mandatory

  /** The JWT's `exp` claim (seconds) → epoch millis. Base64URL-decodes the payload
   *  segment and reads `exp`; no signature check (we only need the lifetime). */
  def jwtExpiryMillis(jwt: String): Option[Long] =
    jwt.split('.') match {
      case Array(_, payload, _*) =>
        val decoded = try Some(Base64.getUrlDecoder.decode(payload)) catch { case _: IllegalArgumentException => None }
        decoded.flatMap(JsonText.decoded[VistaAuthWire.Claims](_)).flatMap(_.exp).map(_ * 1000L)
      case _ => None
    }

  /** Production `fetchPage`: one Zyte `browserHtml` POST. Unlike `httpResponseBody`
   *  (which [[ZyteClient]] uses and base64-encodes), `browserHtml` comes back as a
   *  plain UTF-8 string. `None` when no key is set or the call fails. Each call is a
   *  paid Zyte request, so its outcome goes to `meter` — the paid-egress counter. */
  def zyteFetchPage(apiKey: Option[settings.ZyteApiKey], chain: VistaChain,
                    meter: HttpOutcomeRecorder): Option[String] =
    apiKey.flatMap { key =>
      meteredBrowserHtml(meter) {
        val client = HttpClient.newBuilder().connectTimeout(ConnectTimeout).build()
        val body   = Json.obj("url" -> chain.tokenPageUrl, "browserHtml" -> true).toString
        val request = HttpRequest.newBuilder()
          .uri(URI.create(ZyteEndpoint))
          .header("Authorization", ZyteClient.basicAuth(key))
          .header("Content-Type", "application/json")
          .timeout(RequestTimeout)
          .POST(HttpRequest.BodyPublishers.ofString(body, UTF_8))
          .build()
        val response = client.send(request, HttpResponse.BodyHandlers.ofString(UTF_8))
        (response.statusCode(), response.body())
      }
    }

  /** Run one Zyte `browserHtml` `call` (status, body), record its outcome on
   *  `meter` — a non-200 classed by its status, a throw by its type — and answer
   *  the page, or `None`. Split out so the metering is testable offline. */
  def meteredBrowserHtml(meter: HttpOutcomeRecorder)(call: => (Int, String)): Option[String] =
    try {
      val (status, body) = call
      if status == 200 then {
        meter.record(HttpOutcome.Success)
        Json.parse(body).as[VistaAuthWire.BrowserHtml].browserHtml
      } else {
        meter.record(HttpOutcome.classify(new EgressProviderException(status, s"Zyte http=$status for $ZyteEndpoint")))
        None
      }
    } catch {
      case NonFatal(e) =>
        meter.record(HttpOutcome.classify(e))
        None
    }

  private val ZyteEndpoint = "https://api.zyte.com/v1/extract"
}
