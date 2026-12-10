package services.cinemas.pl

import models.{Cinema, CinemaMovie, Multikino}
import services.cinemas.common.{ChainVenueId, CinemaScraper, ListingFeed, ListingLedger}
import services.titles.TitleNormalizer
import tools.{HttpFetch, HttpRead}

/**
 * Multikino fetches `microservice/showings/cinemas/0011/films` and hands the
 * JSON to [[MultikinoParser]]. The HTTP path is wired at the composition
 * root (`EgressWiring.multikinoFetch`) as a fallback chain:
 *
 *   residential proxy → `direct`
 *
 * The proxy leg falls through to `direct` on any exception. In production the
 * proxy is REQUIRED, not an optimisation: Multikino sits behind Cloudflare and 403s our Fly datacenter IP
 * on the homepage itself — proven 2026-06-15, the `direct` leg never even
 * reaches the API, so it's a last-resort that only succeeds from a
 * residential/dev IP. (See the `reference_multikino_fly_ip_cloudflare_block`
 * memory.)
 *
 * Session-handling retry stays in the client: optimistic API call, homepage
 * warm-up on failure, retry. That recovers the 401-without-session-cookie the
 * API returns on a cold connection — which is the second wall, *behind* the IP
 * block. The proxy leg warms each pool IP's session on the homepage
 * (`SessionWarmingHttpFetch`) and reuses it, so the retry rarely fires.
 */
class MultikinoClient(
  http:              HttpFetch,
  cinemaId:          MultikinoCinemaId = MultikinoClient.PoznanStaryBrowarId,
  override val cinema: Cinema = Multikino,
  // The country's title rules. An ordinary dependency, not a context param:
  // every scraper is built by `CinemaScraperCatalog`, which has exactly one.
  // Last so the venue-identifying args a caller actually varies stay leading.
  titles:            TitleNormalizer,
) extends CinemaScraper {
  import MultikinoClient._

  private val apiUrl = MultikinoClient.apiUrl(cinemaId)

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(BaseUrl)
  override def sourceKey: Option[String] = Some(s"${CinemaScraper.urlKey(BaseUrl)}/cinemas/$cinemaId")
  override def listingFeed: ListingFeed = ListingFeed.Chain
  override def chainVenueId: Option[ChainVenueId] = Some(ChainVenueId(cinemaId.value))

  def fetch()(using ListingLedger): Seq[CinemaMovie] = MultikinoParser.parse(getApiWithRetry(), cinema, titles)

  private def getApiWithRetry(): String =
    HttpRead.pageAfterWarmup(http, apiUrl)(HttpRead.page(_, HomeUrl))
}

object MultikinoClient {

  val BaseUrl = "https://www.multikino.pl"

  /** Multikino's microservice cinema ids are 4-digit zero-padded numbers.
   *  Poznań Stary Browar is `0011`; the other cities pass their own id. */
  val PoznanStaryBrowarId: MultikinoCinemaId = MultikinoCinemaId("0011")

  def apiUrl(cinemaId: MultikinoCinemaId): String =
    s"$BaseUrl/api/microservice/showings/cinemas/$cinemaId/films?minEmbargoLevel=2&includesSession=true&includeSessionAttributes=true"

  /** Poznań's API URL — kept as a named constant because the session-handling
   *  spec drives `fetch()` against it directly. */
  val ApiUrl  = apiUrl(PoznanStaryBrowarId)
  val HomeUrl = s"$BaseUrl/"
}
