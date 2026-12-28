package services.facebook

import java.net.URI
import java.net.URLEncoder
import java.net.http.HttpRequest
import java.nio.charset.StandardCharsets



/** Asks Facebook to fetch a page again, so a preview it cached (image included) is replaced. */
trait FacebookGraph {
  def scrape(url: String): FacebookReply
}

/** What Facebook said to one re-scrape request, and how much of the app's hourly allowance it
 *  says is spent — when it says. */
final case class FacebookReply(outcome: FacebookScrape, usage: Option[AppUsage] = None)

/** What Facebook said to one re-scrape request. */
sealed trait FacebookScrape
object FacebookScrape {
  case object Accepted extends FacebookScrape
  /** The app's rate limit: every request from the fleet shares it, so the whole fleet waits. */
  final case class RateLimited(why: String) extends FacebookScrape
  /** Facebook could not be reached, or answered a server error: no verdict on this page, so it
   *  spends none of its attempts — an outage longer than the attempts' back-off dropped every
   *  page queued behind it. */
  final case class Unavailable(why: String) extends FacebookScrape
  /** Anything else — this page's request failed. */
  final case class Refused(why: String) extends FacebookScrape

  /** Graph API error codes that mean "too many calls", not "this call is wrong": 4 (application
   *  request limit), 17 (user request limit), 32 (page request limit), 613 (calls within a period). */
  val RateLimitCodes: Set[Int] = Set(4, 17, 32, 613)

  /** A request that threw: Facebook unavailable when the connection failed (refused, reset, timed out), else this page's request refused. */
  def ofFailure(failure: Exception): FacebookScrape = failure match {
    case _: java.io.IOException => Unavailable(failure.getClass.getSimpleName)
    case _                      => Refused(failure.getClass.getSimpleName)
  }

  /** The Graph API's error code and message in `body`, each when it names one. */
  private[services] def errorOf(body: String): (Option[Int], Option[String]) = {
    val error = tools.JsonText.read[GraphErrorWire.Body](body).map(tools.JsonText.orThrow).flatMap(_.error)
    (error.flatMap(_.code), error.flatMap(_.message))
  }

  /** Read a response: 2xx is accepted; a 429, or an error body naming a rate-limit code, is the
   *  rate limit; another 5xx is Facebook unavailable; anything else is refused — each with the
   *  Graph API's own code and message kept. */
  def of(status: Int, body: String): FacebookScrape =
    if status / 100 == 2 then Accepted
    else {
      val (code, message) = errorOf(body)
      val why     = (Seq(s"HTTP $status") ++ code.map(c => s"code $c") ++ message).mkString(" ")
      if status == 429 || code.exists(RateLimitCodes) then RateLimited(why)
      else if status >= 500 then Unavailable(why)
      else Refused(why)
    }
}

/** The Graph API's re-scrape (`POST /?id=<url>&scrape=true`) with an app access token. The token
 *  travels in the form body, not the query string, so no URL that reaches a log carries it. */
class HttpFacebookGraph(appId: settings.FacebookAppId, appSecret: settings.FacebookAppSecret, tls: javax.net.ssl.SSLContext,
                        endpoint: URI = HttpFacebookGraph.Endpoint) extends FacebookGraph {
  private val graph = new FacebookGraphClient(tls)

  def scrape(url: String): FacebookReply = {
    def enc(s: String) = URLEncoder.encode(s, StandardCharsets.UTF_8)
    val body = s"id=${enc(url)}&scrape=true&access_token=${enc(s"${appId.value}|${appSecret.value}")}"
    try {
      val response = graph.send(HttpRequest.newBuilder(endpoint)
        .header("Content-Type", "application/x-www-form-urlencoded").POST(HttpRequest.BodyPublishers.ofString(body)))
      FacebookReply(FacebookScrape.of(response.status, response.body), response.usage)
    } catch { case e: Exception => FacebookReply(FacebookScrape.ofFailure(e)) }
  }
}

object HttpFacebookGraph {
  val Endpoint: URI = URI.create("https://graph.facebook.com/")
}

object FacebookGraph {
  /** The Graph client when the worker has the app's credentials (`FACEBOOK_APP_ID` +
   *  `FACEBOOK_APP_SECRET`, the web's login names), else None — re-scraping is then off. */
  def fromConfiguration(configuration: settings.ProcessConfiguration, tls: javax.net.ssl.SSLContext): Option[FacebookGraph] =
    for  id <- configuration.facebookAppId; secret <- configuration.facebookAppSecret  yield new HttpFacebookGraph(id, secret, tls)
}
