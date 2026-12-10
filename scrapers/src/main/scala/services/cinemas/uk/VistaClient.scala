package services.cinemas.uk

import java.time.LocalDate

import models.*
import services.cinemas.common.{ChunkedCinemaScraper, CinemaScraper, ListingFeed, ListingLedger, ScrapeHorizon}
import tools.HttpStatusException

/**
 * A Vista chain's own booking backend, `<apiBase>/ocapi/v1` — ODEON (odeon.co.uk, the UK's largest chain, 100+ venues,
 * `vwc.odeon.co.uk/WSVistaWebClient`) and CURZON (`digital-api.curzon.com`) share it: [[OdeonClient]] and
 * [[CurzonClient]] differ only in their [[VistaChain]] and parser.
 *
 * HYBRID auth by design. The chain's www site sits behind Cloudflare (a plain fetch
 * 403s) and needs a real browser; the ocapi DATA backend needs only a bearer JWT.
 * That JWT is global (one token covers every venue), lives in the Cloudflare-served
 * page HTML as `window.initialData.api.authToken`, and expires in ~12h. So the
 * token is harvested OUT OF BAND (production: a Zyte `browserHtml` fetch of a
 * www page, ~2×/day) and injected here as its `bearer` — this client never
 * touches the www page or Zyte, keeping the harvest seam wired separately
 * (see the composition root). The raw JSON comes from its [[VistaSource]]: plain HTTP under the bearer
 * ([[VistaOcapi]], one venue's own call for Odeon) or the estate-wide answer Curzon's venues share ([[CurzonSharedOcapi]]).
 *
 * The bearer is not sufficient on its own: ocapi is ALSO behind Cloudflare, which
 * gates on egress-IP reputation. Odeon's answered our Fly datacenter IP, but 403s the
 * Hetzner one the worker moved to on 2026-08-29, so production injects a
 * residential-proxy fetch under the source rather than the shared direct `http`.
 *
 * chain=true: a Vista chain is a large, reliably-fed network whose own API is the
 * source of truth, so it's excluded from the Filmweb-style fallback.
 *
 * One instance serves one venue (its ocapi `siteId` + the [[Cinema]] it feeds).
 * Per-day chunked, mirroring the Vista/quickbook shape: the horizon comes from
 * `film-screening-dates` (the exact business dates the venue has on), and each
 * date is one `showtimes/by-business-date/<date>` call — one chunk, one queued
 * `ScrapeChunk` task, so the days spread across the task queue instead of
 * bursting from a single task.
 */
abstract class VistaClient(
  parser:              VistaParser,
  source:              VistaSource,
  // Exposed so a venue-map spec can hold the wired ids against the checked-in
  // roster of the chain's ocapi `sites` — a site the chain retires from
  // its estate then fails the build rather than 400ing in production unnoticed.
  val siteId:          VistaSiteId,
  override val cinema: Cinema,
  today:               => LocalDate
) extends ChunkedCinemaScraper {

  private val chain   = parser.chain
  private val ApiBase = chain.apiBase

  override def listingFeed: ListingFeed = ListingFeed.Chain

  def scrapeHosts: Set[String] = CinemaScraper.hostsOf(ApiBase)

  // The ocapi `sites` roster carries no public slug, and the www venue page is
  // Cloudflare-protected anyway, so there's no stable public URL to derive here.
  override def sourceUrl: Option[String] = None
  override def sourceKey: Option[String] = Some(s"${CinemaScraper.urlKey(ApiBase)}/sites/$siteId")

  /** The venue's business dates, bounded to `[today, today + ScrapeHorizon.MaxDays]`. One
   *  `film-screening-dates` answer names exactly the days the venue has on (the chain advertises
   *  event/advance dates months out), so we fetch only those — no request per empty day. A fetch failure (or a
   *  missing token) THROWS, failing the whole scrape as a normal recorded outcome, which keeps
   *  the venue's last-known listing rather than narrowing it to a guess. */
  def planChunks()(using ListingLedger): Seq[String] =
    parser.parseScreeningDates(source.screeningDates(siteId), siteId)
      .filter(ScrapeHorizon.includes(today))
      .map(_.toString)

  /** Fetch + parse ONE business date's showtimes into that day's films. Throws
   *  on failure so only this date's chunk task reschedules (the per-day retry). */
  def fetchChunk(dateKey: String)(using ListingLedger): Seq[CinemaMovie] =
    parser.parseShowtimes(source.showtimes(siteId, dateKey), cinema, siteId)
}

object VistaClient {

  /** ocapi's answer to a bearer it does not accept. Only this status, not a 403: through the proxy a 403 is
   *  Cloudflare refusing the egress IP (see `odeonFetch`), which a fresh token cannot cure but a paid harvest
   *  would be spent on. */
  private val Unauthorised = 401

  def bearerRefused(refusal: HttpStatusException): Boolean = refusal.code == Unauthorised

  /** The token to ask again under: the fresh one, unless the bearer handed the refused token out again. */
  def replacement(refused: String, fresh: String): Option[String] = Option.when(fresh != refused)(fresh)
}
