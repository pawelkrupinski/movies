package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import scala.concurrent.duration.*

import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail, ListingFeed}
import tools.HttpFetch

/**
 * One Picturehouse cinema (picturehouses.com), read off the chain's own schedule — the public JSON endpoint behind its
 * site's film lists, which answers for every Picturehouse cinema at once ([[PicturehouseSchedule]] shares the one
 * fetch). `cinemaId` is Vista's zero-padded id for the cinema (`docs/venue-maps/PICTUREHOUSE-VENUE-MAP.tsv`).
 *
 * flicks.co.uk, the venues' only source until now, is retired (it answers every route 403). The site's
 * own endpoint answered a direct fetch (checked 2026-12-03), so the client rides the shared direct route; a failure
 * (a challenge on our egress included) throws, the scrape fails and the venue keeps its last listing.
 */
class PicturehouseClient(
  schedule:            PicturehouseSchedule,
  val cinemaId:        String,
  override val cinema: Cinema,
  now:                 () => Instant,
  // The film pages' fetch: the catalogue's shared detail cache, so a film's page is fetched once per TTL for the whole chain.
  detailHttp:          HttpFetch
) extends CinemaScraper with DetailEnricher {

  override def listingFeed: ListingFeed = ListingFeed.Chain

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(PicturehouseClient.Domain)

  // The schedule's cinema ids have no public page of ours to link to; the key is the chain's own venue id.
  override def sourceKey: Option[String] = Some(s"${CinemaScraper.urlKey(PicturehouseClient.Domain)}/cinemas/$cinemaId")

  /** The scrape's one reading of the clock: the schedule's age and the day its sessions are cut from are both its. */
  def fetch(): Seq[CinemaMovie] = {
    val at = now()
    PicturehouseParser.moviesAt(schedule.films(at), cinemaId, cinema, LocalDate.ofInstant(at, TimeZones.UnitedKingdom))
  }

  // ── deferred detail: the film page's synopsis, director, cast and certificate, which the schedule does not carry ──

  /** One group for the chain: a film page is the same page at every cinema (see [[PicturehouseFilmPage]]). */
  override val detailGroup: String = PicturehouseClient.DetailGroup
  override def pagesSharedAcrossVenues: Boolean = true
  override def sharesPage(ref: String): Boolean = ref.startsWith(s"${PicturehouseClient.Domain}/movie-details/")
  /** One /uptime row for the chain's film pages, not one per venue. */
  override def enrichmentServiceOverride: Option[String] = Some("Picturehouse Enrichment")

  /** `ref` is the listing's `filmUrl`, the film page itself; a page the site no longer has is a 404, let escape as gone.
   *  A ref off the chain's own site (the flicks.co.uk link a listing kept from the retired source) has no detail: an
   *  empty one, not a request that cannot say anything. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    DetailFetchOutcome.ownSitePage(detailHttp, ref, scrapeHosts)(PicturehouseFilmPage.parse)
}

object PicturehouseClient {
  val Domain = "https://www.picturehouses.com"

  val DetailGroup = "picturehouse"

  /** How long the shared detail cache keeps a film page: inside the `DetailEnrich` refresh window, like every chain's
   *  (`CinemaScraperCatalogSpec`). */
  val DetailTtl: FiniteDuration = 2.hours

  /** The film's page, one URL for every cinema: the site answers the same page whatever cinema and slug the path
   *  names (checked live 2026-12-04, cinema "999" and a slug of "film" included), so the listing names one cinema
   *  and the page is read once per film for the chain. */
  def filmUrl(filmId: String): String = s"$Domain/movie-details/001/$filmId/film"
}
