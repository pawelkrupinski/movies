package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import services.cinemas.common.{CinemaScraper, DetailEnricher, DetailFetchOutcome, FilmDetail, ListingLedger}
import tools.{HttpFetch, HttpRead}

/**
 * One cinema on the Admit One booking platform, read off its own site: Arc Cinemas, Merlin Cinemas and Movie House
 * venues (`data/uk/roster.json` primaries `admitOnePanels` / `admitOneSchedule` / `admitOneAdvance`). The venue's page
 * carries every day it has published (to 2027-06 on Arc Rotherham, 2026-12-03), so one request is the venue's whole
 * scrape; the platform has no feed to ask instead. Reel's sites print a window only, so their layout reads the pages
 * that carry the rest too ([[AdmitOneLayout.WithAdvance]]).
 *
 * flicks.co.uk, these venues' only source until now, is retired (it answers every route 403). The sites answered a
 * direct fetch (2026-12-03), so the client rides the shared direct route; a failure throws, the scrape fails and
 * the venue keeps its last listing.
 */
class AdmitOneClient(
  http:                HttpFetch,
  val url:             String,
  layout:              AdmitOneLayout,
  override val cinema: Cinema,
  now:                 () => Instant
) extends CinemaScraper with DetailEnricher {

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(url)

  override def sourceUrl: Option[String] = Some(url)

  /** The scrape's one reading of the clock: the day its sessions are cut from. */
  def fetch()(using ListingLedger): Seq[CinemaMovie] =
    layout.moviesOf(page, url, cinema, LocalDate.ofInstant(now(), TimeZones.UnitedKingdom))

  // ── deferred detail: the event page's synopsis, genres, director and cast, which the programme page does not carry ──

  /** One group a venue: an event page is the venue's own. */
  override val detailGroup: String = s"admit-one|${cinema.displayName}"

  /** `ref` is the listing's `filmUrl`, the event page. A layout with no such pages (Merlin's, the Mallard's), or a ref off
   *  the venue's own site (the flicks.co.uk page a listing kept from before that source was retired), has no detail:
   *  an empty one, stamped fetched, not a request that cannot say anything. A page gone for good escapes as a 404. */
  override def fetchFilmDetail(ref: String): Option[FilmDetail] =
    eventPage(ref).fold(Option(FilmDetail()))(url => DetailFetchOutcome.transientToNone(page(url)).map(AdmitOneEventPage.parse))

  /** The ref as a page this venue can read: one of its own site's, on a layout that has event pages. */
  private def eventPage(ref: String): Option[String] =
    Some(ref).filter(_ => layout.eventPages && CinemaScraper.hostsOf(ref) == scrapeHosts)

  /** A page of the venue's site, decoded in the layout's charset. */
  private def page(url: String): String = new String(HttpRead.pageBytes(http, url), layout.charset)
}
