package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import play.api.libs.json.Json
import services.cinemas.common.CinemaScraper
import tools.{HttpFetch, HttpRead}

/**
 * One cinema of the Indy Systems booking platform (Indy Cinema Group: the venues' own sites are its Quasar app), read
 * off the platform's GraphQL API (`data/uk/roster.json` primary `indy`: the venue's site id and its site's origin). The
 * API names the venue in a `site-id` header (with `client-type: consumer`, as the app sends it): a request with no
 * header, or an id it does not know, answers "Site not found".
 *
 * Two requests are a venue's whole scrape, whatever its horizon: `datesWithShowing` lists every day with a published
 * screening (event cinema sells months ahead: Market Pavilion to 2027-12-12, 2026-12-03), and ONE query asks `showingsForDate`
 * for each of those days at once ([[IndyShowingsParser.showingsQuery]]). The list is the whole calendar: days of the
 * venue's gaps and the year past its last were asked and were empty (2026-12-03, Grosvenor, Market Pavilion, Chiswick).
 * The plain `movies` list answers ten films by default, newest id first, past ones too, so it is no programme.
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The API answered a direct
 * fetch (2026-12-03), so the client rides the shared direct route; a failure throws, the scrape fails and the venue
 * keeps its last listing.
 */
class IndyClient(
  source:   HttpFetch,
  siteId:   IndySiteId,
  origin:   String,
  venue:    Cinema,
  clock:    () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  override def scrapeHosts: Set[String] = super.scrapeHosts ++ CinemaScraper.hostsOf(IndyClient.Api)

  protected def films(today: LocalDate): Seq[CinemaMovie] = {
    val days = IndyShowingsParser.days(ask(IndyShowingsParser.DaysQuery))
    IndyShowingsParser.films(ask(IndyShowingsParser.showingsQuery(days)), base, cinema, today)
  }

  /** One GraphQL query of the venue's site. */
  private def ask(query: String): String =
    HttpRead.postPage(http, IndyClient.Api, Json.obj("query" -> query).toString, headers = IndyClient.headers(siteId))
}

object IndyClient {
  /** The platform's UK API, shared by every venue. */
  val Api: String = "https://api-uk.indy.systems/graphql"

  /** What names the venue and the client on a request. */
  def headers(siteId: IndySiteId): Map[String, String] = Map("site-id" -> siteId.value, "client-type" -> "consumer")
}
