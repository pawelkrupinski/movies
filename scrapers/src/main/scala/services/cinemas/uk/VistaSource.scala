package services.cinemas.uk

import tools.{HttpFetch, HttpRead, HttpStatusException}

/**
 * Where a [[VistaClient]] gets its raw ocapi JSON: the venue's days (`film-screening-dates`) and one day's showtimes
 * (`showtimes/by-business-date`). An answer may cover other venues too (the estate-wide Curzon fetch,
 * [[CurzonSharedOcapi]]); [[VistaParser]] keeps the asked venue's rows.
 */
trait VistaSource {
  def screeningDates(siteId: VistaSiteId): String
  def showtimes(siteId: VistaSiteId, dateKey: String): String
}

object VistaSource {
  private def sites(siteIds: Seq[VistaSiteId]): String = siteIds.map(id => s"siteIds=$id").mkString("&")

  /** `film-screening-dates` for these venues (`siteIds` repeated: a comma list, or none, is a 400). */
  def datesUrl(chain: VistaChain, siteIds: Seq[VistaSiteId]): String =
    s"${chain.apiBase}/ocapi/v1/film-screening-dates?${sites(siteIds)}"

  /** One business date's `showtimes/by-business-date` for these venues. */
  def showtimesUrl(chain: VistaChain, dateKey: String, siteIds: Seq[VistaSiteId]): String =
    s"${chain.apiBase}/ocapi/v1/showtimes/by-business-date/$dateKey?${sites(siteIds)}"
}

/**
 * The chain's ocapi over plain HTTP under the harvested bearer ([[VistaBearer]]): each venue asks for its own days and
 * showtimes (Odeon), and [[CurzonSharedOcapi]] asks it for the estate's. A 401 says the token was revoked before its
 * expiry: the call tells the bearer ([[VistaBearer.refused]]) and asks ONCE more with the fresh token it then hands
 * out, if it hands out another.
 */
final class VistaOcapi(chain: VistaChain, http: HttpFetch, bearer: VistaBearer) extends VistaSource {

  def screeningDates(siteId: VistaSiteId): String = authorisedPage(VistaSource.datesUrl(chain, Seq(siteId)))

  def showtimes(siteId: VistaSiteId, dateKey: String): String = authorisedPage(VistaSource.showtimesUrl(chain, dateKey, Seq(siteId)))

  /** The page under the current bearer; on a 401, once more under the fresh one the refusal makes the bearer hand
   *  out — never more, and not at all when it hands out the refused token again (the 401 then stands). */
  def authorisedPage(url: String): String = {
    val token = currentToken()
    try page(url, token)
    catch { case refusal: HttpStatusException => retryUnderFresh(url, token, refusal) }
  }

  /** The bearer the ocapi calls carry. When no token has been harvested yet, THROW rather than fetch — an
   *  un-authenticated ocapi call would 401, and swallowing that to return empty would look like "this venue has
   *  nothing on" (silently dropping the whole listing). Throwing makes it a normal scrape FAILURE instead, so
   *  `MovieCache.recordCinemaScrape` keeps the last-known listing and /uptime shows a red row (a real problem) rather
   *  than a white "empty" one (a lie). */
  private def currentToken(): String =
    bearer.token().filter(_.nonEmpty).getOrElse(throw new IllegalStateException(
      s"${chain.name} bearer token not available (harvest not yet run)"))

  private def page(url: String, token: String): String =
    HttpRead.page(http, url, Map("Authorization" -> s"Bearer $token", "Accept" -> "application/json"))

  private def retryUnderFresh(url: String, refused: String, refusal: HttpStatusException): String =
    if !VistaClient.bearerRefused(refusal) then throw refusal
    else {
      bearer.refused(refused)
      VistaClient.replacement(refused, currentToken()).fold(throw refusal)(page(url, _))
    }
}
