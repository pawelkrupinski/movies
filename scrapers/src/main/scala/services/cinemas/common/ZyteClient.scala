package services.cinemas.common

import java.nio.charset.StandardCharsets
import java.util.Base64

import play.api.Logging
import play.api.libs.json.Json
import tools.{EgressProviderException, HttpFetch, HttpStatusException}

/**
 * Wrapper around Zyte API's `/v1/extract` endpoint, used as a proxy backend
 * for a cinema site whose firewall blocks both our datacenter IP and the Decodo
 * proxy — Zyte's residential ASNs get through. One stateless extract call per
 * fetch ([[get]]).
 *
 * Mode is `httpResponseBody: true` (raw HTTP, no headless browser) — the
 * cheapest tier (~1 credit/request).
 *
 * Errors bubble as `RuntimeException`. Callers (`ZyteFetch` →
 * `FallbackHttpFetch`) catch and fall through to the next backend.
 */
open class ZyteClient(zyteApi: HttpFetch, apiKey: settings.ZyteApiKey) extends Logging {
  import ZyteClient.*

  /** GET `targetUrl` via Zyte in a single extract call. One credit.
   *  Throws on non-2xx upstream status or a missing body.
   */
  def get(targetUrl: String): String = get(targetUrl, Map.empty)

  /** [[get]] carrying request `headers` to the upstream (Zyte's
   *  `customHttpRequestHeaders`). */
  def get(targetUrl: String, headers: Map[String, String]): String =
    new String(getBytes(targetUrl, headers), StandardCharsets.UTF_8)

  /** [[get]]'s raw upstream bytes, undecoded — for a legacy single-byte page
   *  whose parser picks its own charset. */
  def getBytes(targetUrl: String, headers: Map[String, String] = Map.empty): Array[Byte] =
    bodyBytesOrThrow(post(targetUrl, headers), targetUrl)

  /** The chain page rendered in Zyte's headless browser (`browserHtml`), as Zyte's raw JSON answer: the mode that clears a
   *  Cloudflare challenge and runs the page's JS, for the ~20 s harvest of a Vista token. Unlike `httpResponseBody` the
   *  page comes back as a plain UTF-8 string, which the caller decodes. Throws as [[get]] does. */
  def browserHtmlBody(targetUrl: String): String = send(targetUrl, browserHtmlRequestBody(targetUrl))

  /** Single POST to Zyte's /extract through the injected [[HttpFetch]]. Returns the raw JSON body or throws
   *  if Zyte itself failed (network error, 4xx/5xx from Zyte: the fetch's status failure becomes Zyte's own
   *  [[ZyteApiException]], whose status the paid-egress meter and the retry classification read).
   */
  private def post(targetUrl: String, headers: Map[String, String]): String = send(targetUrl, requestBody(targetUrl, headers))

  private def send(targetUrl: String, body: String): String =
    try zyteApi.post(Endpoint, body, "application/json", apiHeaders(apiKey))
    catch { case failure: HttpStatusException => throw apiFailure(failure.code, targetUrl) }
}

object ZyteClient {
  private val Endpoint = "https://api.zyte.com/v1/extract"

  /** The extract endpoint's URL. Its request budget is `HostPolicies`' row for the host (Zyte retries a hard upstream
   *  inside the call, so a slow answer is normal, but an API that accepted the connection and never answered must not
   *  park the scrape thread forever). */
  private[services] def endpoint: String = Endpoint

  /** The headers one extract POST carries beside its `Content-Type`: Basic auth with the key, and the JSON the answer is. */
  def apiHeaders(apiKey: settings.ZyteApiKey): Map[String, String] =
    Map("Authorization" -> basicAuth(apiKey), "Accept" -> "application/json")

  /** Zyte's own refusal of an extract call (401 a bad key, 429 its throttle, 520 a ban), as [[apiBodyOrThrow]] throws it. */
  private def apiFailure(zyteStatus: Int, targetUrl: String): ZyteApiException =
    new ZyteApiException(zyteStatus, s"Zyte http=$zyteStatus for $targetUrl")

  /** The Zyte `/extract` request body. Never carries a `session`: Zyte's
   *  sticky-session IP is ban-prone on some hosts — bilety.ck105.koszalin.pl
   *  answers `520 /download/website-ban` WITH a session but `200` (full
   *  programme) WITHOUT, so a stray session id was exactly what left Kino
   *  Kryterium a permanent white /uptime bar.
   *
   *  `headers` ride as `customHttpRequestHeaders`, and only when there are any. */
  def requestBody(targetUrl: String, headers: Map[String, String] = Map.empty): String = {
    val base = Json.obj("url" -> targetUrl, "httpResponseBody" -> true)
    if headers.isEmpty then base.toString
    else (base + ("customHttpRequestHeaders" ->
      Json.toJson(headers.toSeq.map { case (name, value) => Json.obj("name" -> name, "value" -> value) }))).toString
  }

  /** The `/extract` body asking for the page rendered in a browser. */
  def browserHtmlRequestBody(targetUrl: String): String = Json.obj("url" -> targetUrl, "browserHtml" -> true).toString

  /** Zyte's own answer to an `/extract` POST: its JSON body on 200, or a throw
   *  naming Zyte's status (401 a bad key, 429 its throttle, 520 a ban). */
  def apiBodyOrThrow(zyteStatus: Int, zyteBody: String, targetUrl: String): String =
    if zyteStatus == 200 then zyteBody
    else throw new ZyteApiException(zyteStatus, s"Zyte http=$zyteStatus for $targetUrl: ${zyteBody.take(200)}")

  /** Pull the upstream HTTP status code from a Zyte extract response.
   *  Defaults to -1 when absent (treated by callers as an error).
   */
  def extractStatus(zyteJson: String): Int = statusOf(decoded(zyteJson))

  private def decoded(zyteJson: String): ZyteWire.Extract = Json.parse(zyteJson).as[ZyteWire.Extract]

  private def statusOf(extract: ZyteWire.Extract): Int = extract.statusCode.getOrElse(-1)

  private def bytesOf(extract: ZyteWire.Extract): Option[Array[Byte]] = extract.httpResponseBody.map(Base64.getDecoder.decode)

  /** Decode the base64 `httpResponseBody` from a Zyte extract response,
   *  returning the upstream payload as UTF-8. `None` when the field is
   *  absent (e.g. Zyte returned only metadata, or the call asked for
   *  `browserHtml` instead).
   */
  def extractBody(zyteJson: String): Option[String] =
    extractBodyBytes(zyteJson).map(new String(_, StandardCharsets.UTF_8))

  /** The base64 `httpResponseBody` decoded to the upstream's exact bytes. */
  def extractBodyBytes(zyteJson: String): Option[Array[Byte]] = bytesOf(decoded(zyteJson))

  /** Decode the upstream body from one Zyte extract response, or throw with
   *  diagnostics: a non-2xx upstream status, or a response that carried no
   *  `httpResponseBody`. */
  def bodyOrThrow(zyteJson: String, targetUrl: String): String =
    new String(bodyBytesOrThrow(zyteJson, targetUrl), StandardCharsets.UTF_8)

  /** [[bodyOrThrow]] without the UTF-8 decode — the upstream's exact bytes. */
  def bodyBytesOrThrow(zyteJson: String, targetUrl: String): Array[Byte] = {
    val extract = decoded(zyteJson)
    val status  = statusOf(extract)
    // The origin's own status, relayed: the origin's verdict, so an HttpStatusException.
    // No status at all (-1) is Zyte failing to say, which is Zyte's failure.
    if status < 0 then
      throw new ZyteApiException(status, s"Zyte API call returned upstream status=$status for $targetUrl")
    if status < 200 || status >= 300 then
      throw new ZyteOriginStatusException(status, targetUrl, s"Zyte API call returned upstream status=$status for $targetUrl")
    bytesOf(extract).getOrElse(
      throw new RuntimeException(s"Zyte response missing httpResponseBody for $targetUrl")
    )
  }

  /** Zyte authenticates with Basic auth where the API key is the username
   *  and the password is empty — see documents.zyte.com/zyte-api/usage.
   */
  def basicAuth(apiKey: settings.ZyteApiKey): String =
    "Basic " + Base64.getEncoder.encodeToString(s"${apiKey.value}:".getBytes(StandardCharsets.UTF_8))
}

/** The ORIGIN's non-2xx status, relayed by Zyte — the origin's verdict, so an
 *  [[HttpStatusException]] every status-aware caller may act on (a 404/410 is as
 *  durable through Zyte as fetched directly). The message is the one these
 *  failures always had: it is what /uptime shows and what people search for. */
class ZyteOriginStatusException(statusCode: Int, targetUrl: String, message: String)
    extends HttpStatusException(statusCode, "GET", targetUrl, None) {
  override def getMessage: String = message
}

/** Zyte ITSELF failing — its API answering non-200 (401 a bad key, 429 its
 *  throttle, 520 a ban), or naming no origin status. Zyte's status, never the
 *  origin's: see [[tools.EgressProviderException]]. */
class ZyteApiException(zyteStatus: Int, message: String) extends EgressProviderException(zyteStatus, message)
